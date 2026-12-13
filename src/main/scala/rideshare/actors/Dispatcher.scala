package rideshare.actors

import akka.actor.typed.{ActorRef, Behavior}
import akka.actor.typed.scaladsl.{ActorContext, Behaviors}
import akka.util.Timeout
import scala.concurrent.duration.*
import scala.util.{Failure, Success}
import rideshare.domain.*

enum Status:
  case Available, Reserved, Busy

case class EachDriver(
    ref: ActorRef[DriverProtocol.RideOffer],
    location: Location,
    status: Status = Status.Available
)

object DispatcherProtocol:
  sealed trait Command
  final case class RequestRide(
      rideId: RideID,
      passengerId: PassengerID,
      pickup: Location,
      dropoff: Location,
      replyTo: ActorRef[PassengerProtocol.Command]
  ) extends Command

  final case class PreCheckComplete(rideId: RideID, eligible: Boolean, fare: BigDecimal) extends Command
  final case class PreCheckFail(rideId: RideID, reason: String) extends Command
  final case class OfferOut(rideId: RideID, driverId: DriverID, accepted: Boolean) extends Command

private object PreCheckAggregator:
  case object TimedOut
  type Msg = BlacklistProtocol.EligibleResp | PricingProtocol.FarePrice | TimedOut.type

  def apply(
      dispatcher: ActorRef[DispatcherProtocol.Command],
      rideId: RideID,
      passengerId: PassengerID,
      eligible: ActorRef[BlacklistProtocol.Command],
      fare: ActorRef[PricingProtocol.CalcFare],
      pickup: Location,
      dropoff: Location
  ): Behavior[Msg] =
    Behaviors.setup { context =>
      context.setReceiveTimeout(2.seconds, TimedOut)
      eligible ! BlacklistProtocol.EligibleCheck(passengerId, context.self)
      fare ! PricingProtocol.CalcFare(pickup, dropoff, context.self)
      collecting(dispatcher, rideId, isEligible = None, fare = None)
    }

  private def collecting(
      dispatcher: ActorRef[DispatcherProtocol.Command],
      rideId: RideID,
      isEligible: Option[Boolean],
      fare: Option[BigDecimal]
  ): Behavior[Msg] =
    Behaviors.receive { (context, msg) =>
      msg match
        case BlacklistProtocol.EligibleResp(_, allowed) =>
          fare match
            case Some(amount) =>
              dispatcher ! DispatcherProtocol.PreCheckComplete(rideId, allowed, amount)
              Behaviors.stopped
            case None =>
              collecting(dispatcher, rideId, Some(allowed), None)

        case PricingProtocol.FarePrice(amount) =>
          isEligible match
            case Some(allowed) =>
              dispatcher ! DispatcherProtocol.PreCheckComplete(rideId, allowed, amount)
              Behaviors.stopped
            case None =>
              collecting(dispatcher, rideId, None, Some(amount))

        case TimedOut =>
          dispatcher ! DispatcherProtocol.PreCheckFail(rideId, "Pre-check timed out")
          Behaviors.stopped
    }

object Dispatcher:
  private given Timeout = Timeout(2.seconds)

  private final case class PendingRide(
      passengerRef: ActorRef[PassengerProtocol.Command],
      pickup: Location,
      dropoff: Location,
      fare: BigDecimal = BigDecimal(0),
      rejectedBy: Set[DriverID] = Set.empty
  )

  def apply(
      blacklist: ActorRef[BlacklistProtocol.Command],
      pricing: ActorRef[PricingProtocol.CalcFare],
      initialDrivers: Map[DriverID, EachDriver]
  ): Behavior[DispatcherProtocol.Command] =
    active(blacklist, pricing, initialDrivers, Map.empty)

  private def active(
      blacklist: ActorRef[BlacklistProtocol.Command],
      pricing: ActorRef[PricingProtocol.CalcFare],
      drivers: Map[DriverID, EachDriver],
      rides: Map[RideID, PendingRide]
  ): Behavior[DispatcherProtocol.Command] =
    Behaviors.receive { (context, msg) =>
      msg match
        case DispatcherProtocol.RequestRide(rideId, passengerId, pickup, dropoff, replyTo) =>
          context.spawnAnonymous(
            PreCheckAggregator(context.self, rideId, passengerId, blacklist, pricing, pickup, dropoff)
          )
          val nextRides = rides + (rideId -> PendingRide(replyTo, pickup, dropoff))
          active(blacklist, pricing, drivers, nextRides)

        case DispatcherProtocol.PreCheckComplete(rideId, allowed, fare) =>
          rides.get(rideId) match
            case Some(dr) if !allowed =>
              dr.passengerRef ! PassengerProtocol.RideDeclined(rideId, "Passenger blacklisted")
              active(blacklist, pricing, drivers, rides - rideId)

            case Some(dr) =>
              val withFare = dr.copy(fare = fare)
              offerNextDriver(context, blacklist, pricing, drivers, rides + (rideId -> withFare), rideId, withFare)

            case None =>
              Behaviors.same

        case DispatcherProtocol.PreCheckFail(rideId, reason) =>
          rides.get(rideId).foreach(_.passengerRef ! PassengerProtocol.RideDeclined(rideId, reason))
          active(blacklist, pricing, drivers, rides - rideId)

        case DispatcherProtocol.OfferOut(rideId, driverId, accepted) =>
          (rides.get(rideId), drivers.get(driverId)) match
            case (Some(ride), Some(entry)) if accepted =>
              val busyDrivers = drivers.updated(driverId, entry.copy(status = Status.Busy))
              ride.passengerRef ! PassengerProtocol.RideAssigned(rideId, driverId, ride.fare)
              active(blacklist, pricing, busyDrivers, rides - rideId)

            case (Some(ride), Some(entry)) =>
              val availableDrivers = drivers.updated(driverId, entry.copy(status = Status.Available))
              val updatedRide = ride.copy(rejectedBy = ride.rejectedBy + driverId)
              offerNextDriver(
                context,
                blacklist,
                pricing,
                availableDrivers,
                rides + (rideId -> updatedRide),
                rideId,
                updatedRide
              )

            case _ =>
              Behaviors.same
    }

  private def offerNextDriver(
      context: ActorContext[DispatcherProtocol.Command],
      blacklist: ActorRef[BlacklistProtocol.Command],
      pricing: ActorRef[PricingProtocol.CalcFare],
      drivers: Map[DriverID, EachDriver],
      rides: Map[RideID, PendingRide],
      rideId: RideID,
      ride: PendingRide
  ): Behavior[DispatcherProtocol.Command] =
    val proposing = drivers
      .filter { case (id, entry) => entry.status == Status.Available && !ride.rejectedBy.contains(id) }
      .toSeq
      .sortBy { case (id, entry) => (entry.location.distanceTo(ride.pickup), id.value) }
      .headOption

    proposing match
      case None =>
        ride.passengerRef ! PassengerProtocol.RideDeclined(rideId, "No driver available")
        active(blacklist, pricing, drivers, rides - rideId)

      case Some((driverId, entry)) =>
        val reservedDrivers = drivers.updated(driverId, entry.copy(status = Status.Reserved))
        context.ask(entry.ref, replyTo => DriverProtocol.RideOffer(rideId, ride.pickup, ride.dropoff, ride.fare, replyTo)) {
          case Success(DriverProtocol.OfferAccepted(_, id)) => DispatcherProtocol.OfferOut(rideId, id, accepted = true)
          case Success(DriverProtocol.OfferRejected(_, id)) => DispatcherProtocol.OfferOut(rideId, id, accepted = false)
          case Failure(_)                                   => DispatcherProtocol.OfferOut(rideId, driverId, accepted = false)
        }
        active(blacklist, pricing, reservedDrivers, rides)
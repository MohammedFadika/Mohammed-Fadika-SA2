package rideshare.actors

import akka.actor.typed.{Behavior, ActorRef}
import akka.actor.typed.scaladsl.Behaviors
import rideshare.domain.* 

object DriverProtocol:

    sealed trait OfferResponse
    final case class OfferAccepted(rideId: RideID, driverId: DriverID) extends OfferResponse
    final case class OfferRejected(rideId: RideID, driverId: DriverID) extends OfferResponse

    final case class RideOffer(rideId: RideID, pickup: Location, dropoff: Location, fare: BigDecimal, replyTo: ActorRef[OfferResponse])

object Driver:
    def apply(driverId: DriverID, location: Location, acceptState: RideID => Boolean = _ => true, 
            silentOn: Set[RideID] = Set.empty):
                Behavior[DriverProtocol.RideOffer] =
            
            Behaviors.receive{(context, msg) => 
                if silentOn.contains(msg.rideId) then 
                    context.log.info("Driver {} ignoring offer {}", driverId, msg.rideId) //timeout simulation
                    Behaviors.same
                else if acceptState(msg.rideId) then
                    context.log.info("Driver {} accepted ride {}", driverId, msg.rideId)
                    msg.replyTo ! DriverProtocol.OfferAccepted(msg.rideId, driverId)
                    Behaviors.same
                else
                    context.log.info("Driver {} rejected ride {}", driverId, msg.rideId)
                    msg.replyTo ! DriverProtocol.OfferRejected(msg.rideId, driverId)
                    Behaviors.same
                }

                
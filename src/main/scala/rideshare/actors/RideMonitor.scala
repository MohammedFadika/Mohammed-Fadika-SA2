package rideshare.actors

import akka.actor.typed.{Behavior, ActorRef}
import akka.actor.typed.scaladsl.Behaviors
import rideshare.domain.* 

object RideMonitorProtocol:
    final case class RideStats(totalComplRides: Int, totalFares: BigDecimal)

    sealed trait Command
    final case class RecordRide(rideId: RideID, fare: BigDecimal, paymentSuccess: Boolean) extends Command
    final case class GetStats(replyTo: ActorRef[RideStats]) extends Command

object RideMonitor:
    def apply(ledger: RideLedger = RideLedger()) : Behavior[RideMonitorProtocol.Command] = 
        Behaviors.receive { (context, msg) =>
            msg match
                case RideMonitorProtocol.RecordRide(rideId, fare, paymentSuccess) => 
                    val updated = ledger.RecordRide(rideId, fare, paymentSuccess)
                    context.log.info("Updating Ledger: {}", updated)
                    apply(updated)

                case RideMonitorProtocol.GetStats(replyTo) =>
                    replyTo ! RideMonitorProtocol.RideStats(ledger.totalComplRides, ledger.totalFares)
                    Behaviors.same

        }
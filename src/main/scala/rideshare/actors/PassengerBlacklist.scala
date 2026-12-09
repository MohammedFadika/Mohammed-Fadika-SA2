package rideshare.actors

import akka.actor.typed.{ActorRef, Behavior}
import akka.actor.typed.scaladsl.Behaviors
import rideshare.domain.* 

object BlacklistProtocol:
    final case class EligibleResp(passengerId: PassengerID, isClear: Boolean)

    sealed trait Command
    final case class EligibleCheck(passengerId: PassengerID, replyTo: ActorRef[EligibleResp]) extends Command
    final case class BanPassenger(passengerId: PassengerID) extends Command // Adding banned Passengers


object PassengerBlacklist:
    def apply(bannedIds: Set[PassengerID] = Set.empty): Behavior[BlacklistProtocol.Command] = 
        Behaviors.receive {(context, msg) =>
            msg match
                case BlacklistProtocol.EligibleCheck(id, replyTo) =>
                    val canRequest = !bannedIds.contains(id)
                    context.log.info("Eligibility check for {}: allowed: {}", id, canRequest)
                    replyTo ! BlacklistProtocol.EligibleResp(id, canRequest)
                    Behaviors.same 

                case BlacklistProtocol.BanPassenger(id) =>
                    context.log.info("Banning user {}", id)
                    apply(bannedIds + id)
        }

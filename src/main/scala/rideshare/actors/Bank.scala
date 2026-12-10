package rideshare.actors

import akka.actor.typed.{ActorRef, Behavior}
import akka.actor.typed.scaladsl.Behaviors
import rideshare.domain.*

object BankProtocol:
    final case class BalanceReply(accountId: String, balance: Option[BigDecimal])

    sealed trait Command
    final case class ProcessPayment(rideId: RideID, 
                        passengerId: PassengerID, driverId: DriverID, 
                        fare: BigDecimal, replyTo: ActorRef[PayementResult]) extends Command
                        
    final case class GetPassengerBalance(passengerId: PassengerID, replyTo : ActorRef[BalanceReply]) extends Command
    final case class GetDriverBalance(driverId: DriverID, replyTo : ActorRef[BalanceReply]) extends Command

object Bank:
    def apply(ledger: BankLedger): Behavior[BankProtocol.Command] = 
        Behaviors.receive{(context, msg) =>
            msg match 
                case BankProtocol.ProcessPayment(rideId, pId, dId, fare, replyTo) =>
                    val (updatedledger, result) = ledger.transfer(rideId, pId, dId, fare)
                    context.log.info("Ride {} outcome : {}", rideId, result)
                    replyTo ! result
                    apply(updatedledger)

                case BankProtocol.GetPassengerBalance(pId, replyTo) => 
                    val pBal = ledger.passengerBalance(pId)
                    replyTo ! BankProtocol.BalanceReply(pId.toString, pBal)
                    Behaviors.same

                case BankProtocol.GetDriverBalance(dId, replyTo) => 
                    val dBal = ledger.driverBalance(dId)
                    replyTo ! BankProtocol.BalanceReply(dId.toString, dBal)
                    Behaviors.same
        }
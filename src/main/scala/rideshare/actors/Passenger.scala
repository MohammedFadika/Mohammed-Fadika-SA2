package rideshare.actors

import akka.actor.typed.{Behavior, ActorRef}
import akka.actor.typed.scaladsl.Behaviors
import rideshare.domain.* 

object PassengerProtocol:

    sealed trait Command
    final case class StartRideRequest(rideId: RideID, pickup: Location, dropoff: Location, notifyTo: ActorRef[Command])
            extends Command

    final case class RideAssigned(rideId: RideID, driverId: DriverID, fare: BigDecimal) extends Command
    final case class RideDeclined(rideId: RideID, reason: String) extends Command
    final case class RideCompleted(rideId: RideID) extends Command

object Passenger:
    def apply(passengerId: PassengerID, dispatcher: ActorRef[DispatcherProtocol.Command]) : 
        Behavior[PassengerProtocol.Command] = 
            idle(passengerId, dispatcher)
        
    private def idle(passengerId: PassengerID, dispatcher: ActorRef[DispatcherProtocol.Command]): 
        Behavior[PassengerProtocol.Command] = Behaviors.receive { (context, msg) =>
            msg match 
                case arrived @ PassengerProtocol.StartRideRequest(rideId, pickup, dropoff, notifyTo) => 
                    dispatcher ! DispatcherProtocol.RequestRide(rideId, passengerId, pickup, dropoff, context.self)
                    active(passengerId, dispatcher, Some(notifyTo))
                    
                case _ =>
                        Behaviors.same
            }

    private def active(passengerId: PassengerID, dispatcher: ActorRef[DispatcherProtocol.Command], 
                    notifyTo: Option[ActorRef[PassengerProtocol.Command]]) : 
                    Behavior[PassengerProtocol.Command] = Behaviors.receive { (context, msg) =>
                        msg match
                            case PassengerProtocol.StartRideRequest(newRideId, _,_, newNotifyTo) =>
                                newNotifyTo ! PassengerProtocol.RideDeclined(newRideId, "Passenger in a pending or active ride")
                                Behaviors.same 
                            
                            case confirmed @ PassengerProtocol.RideAssigned(rideId, driverId, fare) =>
                                notifyTo.foreach(_ ! confirmed) 
                                Behaviors.same

                            case done @ (PassengerProtocol.RideDeclined(_,_) | PassengerProtocol.RideCompleted(_)) =>
                                notifyTo.foreach(_ ! done) 
                                idle(passengerId, dispatcher) // going back to initial state 
                    }


                            

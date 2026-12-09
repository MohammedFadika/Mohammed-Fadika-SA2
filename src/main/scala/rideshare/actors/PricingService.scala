package rideshare.actors

import akka.actor.typed.{ActorRef, Behavior }
import akka.actor.typed.scaladsl.Behaviors
import rideshare.domain.* 

// The message protocol for the pricing service

object PricingProtocol:
    final case class FarePrice(fare: BigDecimal)  // the response 
    final case class CalcFare(pickup: Location, dropoff: Location, replyTo : ActorRef[FarePrice]) //the request (msg)

// responder 

object PricingService:
    def apply(calculator: FareCalculator): Behavior[PricingProtocol.CalcFare] = 
        Behaviors.receive {(context, msg) =>
            val fare = calculator.calculateFare(msg.pickup, msg.dropoff)
            context.log.info("Calculated Fare: {} from {} to {}", fare, msg.pickup, msg.dropoff)
            msg.replyTo ! PricingProtocol.FarePrice(fare)
            Behaviors.same
        }



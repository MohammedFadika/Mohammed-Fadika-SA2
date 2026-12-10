package rideshare
import rideshare.actors.*
import rideshare.domain.*

import akka.actor.typed.{ActorRef, ActorSystem, Behavior}
import akka.actor.typed.scaladsl.Behaviors
import scala.concurrent.Await
import scala.concurrent.duration.* 

type SimReply =
  PricingProtocol.FarePrice |
  BlacklistProtocol.EligibleResp |
  RideMonitorProtocol.RideStats |
  BankProtocol.BalanceReply |
  PayementResult

object Bootstrap:
    def apply(): Behavior[SimReply] = 
        Behaviors.setup { context =>
        val ps = context.spawn(
            PricingService(FareCalculator(BigDecimal(3.0), BigDecimal(2.0))), "Pricing-Service"
            )  
        val blacklist = context.spawn(
        PassengerBlacklist(Set(PassengerID("p-banned"))),
        "passenger-blacklist"
      )
        val monitor = context.spawn(RideMonitor(), "Monitor")

        val initialLedger = BankLedger(passengers = Map(PassengerID("P-100") -> BigDecimal(100)),
                                       drivers    = Map(DriverID("D-100") -> BigDecimal(0))
                                       )
        val bank = context.spawn(Bank(initialLedger), "Bank") 
    
        ps ! PricingProtocol.CalcFare(Location(0, 0), Location(3, 4), context.self)
        blacklist ! BlacklistProtocol.EligibleCheck(PassengerID("p-banned"), context.self)
        monitor ! RideMonitorProtocol.RecordRide(RideID("R-1"), BigDecimal(25), true)
        monitor ! RideMonitorProtocol.RecordRide(RideID("R-2"), BigDecimal(35), false)
        monitor ! RideMonitorProtocol.GetStats(context.self)
        
        bank ! BankProtocol.ProcessPayment(RideID("R-100"), PassengerID("P-100"), DriverID("D-100"), BigDecimal(30), context.self) 
        bank ! BankProtocol.ProcessPayment(RideID("R-100"), PassengerID("P-100"), DriverID("D-100"), BigDecimal(30), context.self)
        bank ! BankProtocol.GetPassengerBalance(PassengerID("P-100"), context.self)
        
        waiting(remaining = 6) //cmd with replyTo

        }

    private def waiting(remaining: Int): Behavior[SimReply] =
    Behaviors.receive { (context, msg) =>
      context.log.info("Received reply: {}", msg)
      if remaining - 1 <= 0 then Behaviors.stopped
      else waiting(remaining - 1)
    }
       

@main def runSimulation(): Unit =
  val system = ActorSystem(Bootstrap(), "RideShareSystem")
  Await.ready(system.whenTerminated, 5.seconds)

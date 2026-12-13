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
  PayementResult |
  PassengerProtocol.Command

object Bootstrap:
  def apply(): Behavior[SimReply] =
    Behaviors.setup { context =>
      val ps = context.spawn(
        PricingService(FareCalculator(BigDecimal(3.0), BigDecimal(2.0))),
        "Pricing-Service"
      )
      val blacklist = context.spawn(
        PassengerBlacklist(Set(PassengerID("p-banned"))),
        "passenger-blacklist"
      )
      val monitor = context.spawn(RideMonitor(), "Monitor")

      val initialLedger = BankLedger(
        passengers = Map(PassengerID("P-100") -> BigDecimal(100)),
        drivers = Map(DriverID("D-100") -> BigDecimal(0))
      )
      val bank = context.spawn(Bank(initialLedger), "Bank")

      // Phase 3: Spawn Drivers, Dispatcher, and Passengers
      val d1 = context.spawn(
        Driver(DriverID("D-1"), Location(1, 1), acceptState = _ != RideID("R-101")),
        "Driver-1"
      )
      val d2 = context.spawn(
        Driver(DriverID("D-2"), Location(2, 2)),
        "Driver-2"
      )

      val initialDrivers = Map(
        DriverID("D-1") -> EachDriver(d1, Location(1, 1)),
        DriverID("D-2") -> EachDriver(d2, Location(2, 2))
      )

      val dispatcher = context.spawn(Dispatcher(blacklist, ps, initialDrivers), "Dispatcher")
      val p1 = context.spawn(Passenger(PassengerID("P-100"), dispatcher), "Passenger-100")
      val pBanned = context.spawn(Passenger(PassengerID("p-banned"), dispatcher), "Passenger-banned")

      // Phase 1 & 2 checks (6 replies)
      ps ! PricingProtocol.CalcFare(Location(0, 0), Location(3, 4), context.self)
      blacklist ! BlacklistProtocol.EligibleCheck(PassengerID("p-banned"), context.self)
      monitor ! RideMonitorProtocol.RecordRide(RideID("R-1"), BigDecimal(25), true)
      monitor ! RideMonitorProtocol.RecordRide(RideID("R-2"), BigDecimal(35), false)
      monitor ! RideMonitorProtocol.GetStats(context.self)

      bank ! BankProtocol.ProcessPayment(RideID("R-100"), PassengerID("P-100"), DriverID("D-100"), BigDecimal(30), context.self)
      bank ! BankProtocol.ProcessPayment(RideID("R-100"), PassengerID("P-100"), DriverID("D-100"), BigDecimal(30), context.self)
      bank ! BankProtocol.GetPassengerBalance(PassengerID("P-100"), context.self)

      // Phase 3 checks (3 replies)
      // 1. Closest driver D-1 rejects R-101 -> falls back to D-2 -> RideAssigned(R-101, D-2, 17.0)
      p1 ! PassengerProtocol.StartRideRequest(RideID("R-101"), Location(0, 0), Location(3, 4), context.self)
      // 2. Concurrent request for P-100 while active -> immediately declined by Passenger
      p1 ! PassengerProtocol.StartRideRequest(RideID("R-102"), Location(0, 0), Location(1, 1), context.self)
      // 3. Blacklisted passenger -> rejected after PreCheckAggregator
      pBanned ! PassengerProtocol.StartRideRequest(RideID("R-103"), Location(0, 0), Location(2, 2), context.self)

      waiting(remaining = 9)
    }

  private def waiting(remaining: Int): Behavior[SimReply] =
    Behaviors.receive { (context, msg) =>
      context.log.info("Received reply: {}", msg)
      if remaining - 1 <= 0 then Behaviors.stopped
      else waiting(remaining - 1)
    }

@main def runSimulation(): Unit =
  val system = ActorSystem(Bootstrap(), "RideShareSystem")
  Await.ready(system.whenTerminated, 10.seconds)
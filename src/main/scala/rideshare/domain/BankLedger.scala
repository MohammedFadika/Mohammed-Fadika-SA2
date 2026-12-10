package rideshare.domain

sealed trait PayemntResult
final case class PaymentValid(rideId: RideID) extends PayemntResult
final case class PaymentInvalid(rideId: RideID, reason: String) extends PayemntResult

final case class BankLedger(passengers: Map[PassengerID, BigDecimal], 
            drivers: Map[DriverID, BigDecimal], 
            processed: Map[RideID, PayemntResult] = Map.empty):
    
    require(passengers.values.forall(_ >= 0), s"Passengers cannot be negative")
    require(drivers.values.forall(_ >= 0), s"Drivers cannpot be negative")

    def transfer(rideId: RideID, from: PassengerID, to: DriverID, amount: BigDecimal) : (BankLedger, PayemntResult) =
        require(amount >= 0, s"Fare ($amount) has to be a valid number")
        processed.get(rideId) match
            case Some(cachedVal) => (this, cachedVal)
            
        (passengers.get(from), processed.get(to)) match
            case (Some(pBal), Some(dBal)) if pBal >= amount =>
                val pBalUpdate = passengers.updated(from, pBal - amount)
                val dBalUpdate = drivers.updated(to, dBal + amount)
                val status = PaymentValid(rideId)
                copy(UpdatedLedger(passengers = pBalUpdate, drivers = dBalUpdate, processed = processed + (rideId -> status), status))

            case (Some(_), Some(_)) => 
                val invalidP = PaymentInvalid(rideId, "Insufficient Funds")
                copy(processed = processed + (rideId -> invalidP), invalidP)

            case _ => 
                val fail = PaymentInvalid(rideId, s"Invalid Account ($rideId)")
                copy(processed = processed + (rideId -> fail), fail)

    def passengerBalance(id: PassengerID): Option[BigDecimal] = passengers.get(id)

    def driverBalance(id: DriverID): Option[BigDecimal] = drivers.get(id)

                                                            

        
        






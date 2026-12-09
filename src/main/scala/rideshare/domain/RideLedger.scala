package rideshare.domain


final case class CompletedRide(rideId: RideID, fare: BigDecimal, PaymentSuccess: Boolean)

final case class RideLedger(rides: Vector[CompletedRide] = Vector.empty):
    def RecordRide(rideId: RideID, fare: BigDecimal, PaymentSuccess: Boolean) : RideLedger =
        require(fare >= 0, "Fare amount invalid")
        copy(rides = rides :+ CompletedRide(rideId, fare, PaymentSuccess))

    def totalComplRides : Int = rides.size

    def totalFares : BigDecimal = rides.filter(_.PaymentSuccess).map(_.fare).sum



    

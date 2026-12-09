package rideshare.domain

/* Fare Calculation Logic */

class FareCalculator(baseFare: BigDecimal, ratePerUnit: BigDecimal):
    require(baseFare >= 0 && ratePerUnit >= 0, s"Base Fare ($baseFare) or Rate Per Unit ($ratePerUnit) Invalid") 

    def distance(pickup: Location, dropoff: Location): BigDecimal = 
        BigDecimal.valueOf(Math.abs(dropoff.x - pickup.x) + Math.abs(dropoff.y - pickup.y))  /* Distance Formula (Manhatan)*/

    def calculateFare(pickup: Location, dropoff: Location): BigDecimal =
        (distance(pickup, dropoff) * ratePerUnit) + baseFare



package rideshare.domain 

case class PassengerID(value: String) extends AnyVal
case class RideID(value: String) extends AnyVal
case class DriverID(value: String) extends AnyVal

case class Location(x: Double, y: Double) : 
    def distanceTo(other: Location): Double = Math.abs(other.x - x) + Math.abs(other.y - y)

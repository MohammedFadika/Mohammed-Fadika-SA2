package rideshare.domain 

case class PassengerID(value: String) extends AnyVal
case class RideID(value: String) extends AnyVal
case class DriverID(value: String) extends AnyVal

case class Location(x: Double, y: Double)

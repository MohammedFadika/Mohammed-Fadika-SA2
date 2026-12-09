package rideshare.domain

import akka.actor.typed.{ActorRef, ActorSystem, Behavior}
import akka.actor.typed.scaladsl.Behaviors
import scala.concurrent.Await
import scala.concurrent.duration.* 


// 1.the request-response protocol

object Protocol:
    case class Pong(reply: String)
    case class Ping(message: String, replyTo: ActorRef[Pong]) // the request 

// 2. Responder Actor

object Responder:
    def apply(): Behavior[Protocol.Ping] =
        Behaviors.receive { (context, msg) =>
            context.log.info("the received message: {}", msg.message)
            msg.replyTo ! Protocol.Pong(s"the reply : ${msg.message}")
            Behaviors.same 
        }

object Bootstrap:
    def apply(): Behavior[Protocol.Pong] = 
        Behaviors.setup { context =>
        val responder = context.spawn(Responder(), "responder")
        responder ! Protocol.Ping("Hello Akka Typed!", context.self)

        Behaviors.receiveMessage { pong =>
            context.log.info("Bootstrap received reply: {}", pong.reply)
            Behaviors.stopped 
        }
        }

@main def runSimulation(): Unit =
  val system = ActorSystem(Bootstrap(), "RideShareSystem")
  Await.ready(system.whenTerminated, 5.seconds)

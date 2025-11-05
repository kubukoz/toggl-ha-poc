//> using scala 3.7.3
//> using dep org.http4s::http4s-ember-server:0.23.33
//> using dep org.http4s::http4s-ember-client:0.23.33
//> using dep org.http4s::http4s-circe:0.23.33
//> using dep org.http4s::http4s-dsl:0.23.33
//> using dep io.circe::circe-literal:0.14.15
//> using dep io.circe::circe-parser:0.14.15
//> using option -Wunused:all
import cats.effect.IO
import cats.effect.IOApp
import cats.effect.std.Env
import cats.syntax.all.*
import io.circe.Decoder
import io.circe.Json
import io.circe.literal.*
import org.http4s.AuthScheme
import org.http4s.Credentials
import org.http4s.HttpApp
import org.http4s.Uri
import org.http4s.circe.*
import org.http4s.circe.CirceEntityCodec.*
import org.http4s.client.Client
import org.http4s.client.dsl.io.*
import org.http4s.client.middleware.Logger
import org.http4s.client.oauth1.HmacSha256
import org.http4s.dsl.io.*
import org.http4s.ember.client.EmberClientBuilder
import org.http4s.ember.server.EmberServerBuilder
import org.http4s.headers.Authorization
import org.http4s.implicits.*
import org.typelevel.ci.CIString

import java.util.Base64
import scala.concurrent.duration.Duration

import util.chaining.*

object App extends IOApp.Simple {

  def run: IO[Unit] = {
    for {
      haToken <- Env[IO]
        .get("HA_TOKEN")
        .flatMap(_.liftTo[IO](new Exception("HA_TOKEN not set")))
        .toResource

      togglSecret <- Env[IO]
        .get("TOGGL_SECRET")
        .flatMap(_.liftTo[IO](new Exception("TOGGL_SECRET not set")))
        .toResource

      client <- EmberClientBuilder
        .default[IO]
        .build
        .map(Logger(logHeaders = true, logBody = true, logAction = Some(IO.println)))

      haClient = HomeAssistant.instance(client, haToken)

      server <- EmberServerBuilder
        .default[IO]
        .withHttpApp(
          HttpApp[IO] { req =>
            req.as[Event].flatMap(handle(_, client, haClient)) *> Ok()
          }
            .pipe(checkSignature(togglSecret))
            .pipe(org.http4s.server.middleware.Logger.httpApp(logHeaders = true, logBody = true, logAction = Some(IO.println)))
        )
        .withErrorHandler { case e =>
          IO.consoleForIO.printStackTrace(e) *> InternalServerError()
        }
        .withShutdownTimeout(Duration.Zero)
        .build
    } yield server
  }.useForever

  private def checkSignature(secret: String): HttpApp[IO] => HttpApp[IO] = routes => {
    HttpApp { req =>
      for {
        req <- req.toStrict(maxBytes = Some(1024 * 1024))
        message <- req.bodyText.compile.string
        sig <- req.headers.get(CIString("x-webhook-signature-256")).liftTo[IO](new Exception("Missing signature header")).map(_.head.value)
        valid <- hmacIsValid(message, sig, secret)
        result <- if valid then routes(req) else Forbidden()
      } yield result
    }
  }

  private def hmacIsValid(message: String, signature: String, secret: String): IO[Boolean] =
    hmacGenerate(message, secret).map(_ === signature)

  private def hmacGenerate(message: String, secret: String): IO[String] =
    for {
      base64Digest <- HmacSha256.generate[IO](input = message, secretKey = secret)
      rawBytes = Base64.getDecoder.decode(base64Digest)
      hex = rawBytes.map("%02x".format(_)).mkString
    } yield s"sha256=$hex"

  def handle(e: Event, client: Client[IO], haClient: HomeAssistantClient): IO[Unit] = e match {
    case Event.ValidationEvent(validationCode, validationCodeUrl) =>
      IO.println(s"Received validation event with code: $validationCode, url: $validationCodeUrl") *>
        client.run(GET(validationCodeUrl)).use { resp =>
          IO.println(
            s"Completed validation with response status: ${resp.status}"
          )
        }

    case Event.TimeEntryCreatedOrUpdated(hasStop) =>
      val color = if hasStop then Color.Blue else Color.Violet

      IO.println(s"Received time entry event, hasStop=$hasStop") *>
        haClient.setColor(color) *>
        IO.println(s"Set Home Assistant light to color: $color")

    case Event.Other(json) => IO.println(s"Received other: ${json}")
  }
}

trait HomeAssistantClient {
  def setColor(color: Color): IO[Unit]
}

object HomeAssistant {
  def instance(client: Client[IO], token: String): HomeAssistantClient = new {
    def setColor(color: Color): IO[Unit] =
      client
        .successful(
          POST(
            uri = uri"http://homeassistant:8123/api/services/light/turn_on",
            body = json"""{
          "entity_id": "light.0x7cc6b6fffebad2f6",
          "rgb_color": ${color.toList}
        }"""
          )
            .withHeaders(Authorization(Credentials.Token(AuthScheme.Bearer, token)))
        )
        .ensure(new Exception("Failed to set color in Home Assistant"))(identity)
        .void
  }

}

enum Color(r: Int, g: Int, b: Int) {
  case Violet extends Color(215, 151, 255)
  case Blue extends Color(0, 204, 255)

  def toList: List[Int] = List(r, g, b)
}

enum Event {
  case ValidationEvent(
      validationCode: String,
      validationCodeUrl: Uri
  )
  case TimeEntryCreatedOrUpdated(hasStop: Boolean)
  case Other(content: Json)
}

object Event {
  given Decoder[Event] = {
    val ve = Decoder.forProduct2("validation_code", "validation_code_url")(
      Event.ValidationEvent.apply
    )

    val teCreatedOrUpdated = Decoder[Json]
      .at("stop")
      .map(!_.isNull)
      .at("payload")
      .map(Event.TimeEntryCreatedOrUpdated.apply)

    val other = Decoder[Json].map(Event.Other(_))

    ve.or(teCreatedOrUpdated).or(other)
  }
}

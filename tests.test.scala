//> using dep org.typelevel::weaver-cats:0.10.1

import weaver.*
import org.http4s.implicits.*
import io.circe.literal.*
import cats.effect.IO
import org.http4s.client.Client
import org.http4s.HttpApp

object Tests extends SimpleIOSuite {
  pureTest("validation event decodes") {
    val in = json"""{
      "event_id": 0,
      "created_at": "2025-11-05T01:05:29.195419595Z",
      "creator_id": 8888888,
      "metadata": { "request_type": "POST", "event_user_id": 8888888 },
      "payload": "ping",
      "subscription_id": 77777777,
      "timestamp": "2025-11-05T01:05:29.195419595Z",
      "url_callback": "https://example.com/",
      "validation_code": "1234",
      "validation_code_url": "https://track.toggl.com/webhooks/api/v1/validate/4444444/77777777/1234"
    }"""

    val decoded = in.as[Event]

    expect.same(
      Right(
        Event.ValidationEvent(
          validationCode = "1234",
          validationCodeUrl = uri"https://track.toggl.com/webhooks/api/v1/validate/4444444/77777777/1234"
        )
      ),
      decoded
    )
  }

  pureTest("created time entry with null stop") {
    val in = json"""{
      "event_id" : 1160620844009167806,
      "created_at" : "2025-11-05T01:12:56.468023505Z",
      "creator_id" : 8888888,
      "metadata" : {
        "action" : "created",
        "event_user_id" : "8888888",
        "entity_id" : "1111111",
        "model" : "time_entry",
        "workspace_id" : "4444444"
      },
      "payload" : {
        "at" : "2025-11-05T01:12:56.409374Z",
        "billable" : false,
        "description" : "",
        "duration" : -1762305175,
        "duronly" : true,
        "id" : 1111111,
        "project_id" : null,
        "start" : "2025-11-05T01:12:55Z",
        "stop" : null,
        "tag_ids" : [
        ],
        "tags" : null,
        "task_id" : null,
        "user_id" : 8888888,
        "workspace_id" : 4444444
      },
      "subscription_id" : 77777777,
      "timestamp" : "2025-11-05T01:12:57.004762219Z",
      "url_callback" : "https://example.com/"
    }"""

    val decoded = in.as[Event]

    expect.same(
      Right(
        Event.TimeEntryCreatedOrUpdated(hasStop = false)
      ),
      decoded
    )
  }
  pureTest("created time entry with non-null stop") {
    val in = json"""{
      "event_id" : 1160620844009167806,
      "created_at" : "2025-11-05T01:12:56.468023505Z",
      "creator_id" : 8888888,
      "metadata" : {
        "action" : "created",
        "event_user_id" : "8888888",
        "entity_id" : "1111111",
        "model" : "time_entry",
        "workspace_id" : "4444444"
      },
      "payload" : {
        "at" : "2025-11-05T01:12:56.409374Z",
        "billable" : false,
        "description" : "",
        "duration" : -1762305175,
        "duronly" : true,
        "id" : 1111111,
        "project_id" : null,
        "start" : "2025-11-05T01:12:55Z",
        "stop" : {},
        "tag_ids" : [
        ],
        "tags" : null,
        "task_id" : null,
        "user_id" : 8888888,
        "workspace_id" : 4444444
      },
      "subscription_id" : 77777777,
      "timestamp" : "2025-11-05T01:12:57.004762219Z",
      "url_callback" : "https://example.com/"
    }"""

    val decoded = in.as[Event]

    expect.same(
      Right(
        Event.TimeEntryCreatedOrUpdated(hasStop = true)
      ),
      decoded
    )
  }

  test("HA client is invoked with blue when there's a stop event") {
    val e = Event.TimeEntryCreatedOrUpdated(hasStop = true)

    val haClient: HomeAssistantClient = {
      case Color.Blue => IO.unit
      case _          => IO.raiseError(new Exception("Expected Blue color"))
    }

    val c = Client.fromHttpApp(HttpApp.notFound[IO])

    App.handle(e, c, haClient).as(success)
  }

  test("HA client is invoked with violet when there's no stop event") {
    val e = Event.TimeEntryCreatedOrUpdated(hasStop = false)

    val haClient: HomeAssistantClient = {
      case Color.Violet => IO.unit
      case _            => IO.raiseError(new Exception("Expected Violet color"))
    }

    val c = Client.fromHttpApp(HttpApp.notFound[IO])

    App.handle(e, c, haClient).as(success)
  }

}

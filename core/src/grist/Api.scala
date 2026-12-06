package grist

import cats.implicits.toShow
import io.circe.syntax.EncoderOps
import io.circe.*
import zio.http.*
import zio.{Task, ZIO}

abstract class Api(protected val baseClient: Client) {
  private val printer = Printer.noSpaces.copy(dropNullValues = true)

  protected def parse[R: Decoder](client: ZClient[?, ?, ?, ?, ?])(response: Response): Task[R] =
    response.body.asString.flatMap { str =>
      ZIO.fromEither(
        jawn
          .decodeAccumulating(str)
          .leftMap { error =>
            new Exception(s"""${error.map(_.show).toList.mkString("\n")}
                 |URL: ${client.url.encode}
                 |Response: $str""".stripMargin)
          }
          .toEither
      )
    }

  protected def get[R: Decoder](queryParams: QueryParams = QueryParams.empty): Task[R] = ZIO.scoped {
    val client = baseClient.addQueryParams(queryParams)
    client.get("").flatMap(parse[R](client))
  }

  private def sendJson[P: Encoder, R: Decoder](method: Method, body: P, queryParams: QueryParams): Task[R] = {
    val client = baseClient.addQueryParams(queryParams)
    client
      .batched(Request(method = method, body = Body.fromString(printer.print(body.asJson))))
      .flatMap(parse[R](client))
  }

  protected def postJson[P: Encoder, R: Decoder](body: P, queryParams: QueryParams = QueryParams.empty): Task[R] =
    sendJson[P, R](Method.POST, body, queryParams)

  protected def putJson[P: Encoder, R: Decoder](body: P, queryParams: QueryParams = QueryParams.empty): Task[R] =
    sendJson[P, R](Method.PUT, body, queryParams)

  protected def patchJson[P: Encoder, R: Decoder](body: P, queryParams: QueryParams = QueryParams.empty): Task[R] =
    sendJson[P, R](Method.PATCH, body, queryParams)

  abstract class WithPath(suffix: String) extends Api(baseClient.addPath(suffix))
}

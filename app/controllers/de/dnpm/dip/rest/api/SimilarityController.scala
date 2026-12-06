package de.dnpm.dip.rest.api


import scala.concurrent.{
  ExecutionContext,
  Future
}
import scala.util.Try
import scala.util.control.NonFatal
import cats.data.NonEmptyList
import play.api.Logger
import play.api.libs.json.{
  JsValue,
  Json,
  Writes
}
import play.api.mvc.{
  Action,
  AnyContent,
  BaseController,
  BodyParser,
  Result
}
import play.api.routing.Router.Routes
import play.api.routing.sird._
import de.dnpm.dip.auth.api.{
  Authorization,
  AuthorizationOps,
  UserAuthenticationService,
  UserPermissions
}
import de.dnpm.dip.rest.util.{
  JsonOps,
  Outcome
}
import de.dnpm.dip.similarity.core.{
  SimilarityError,
  SimilarityFeature,
  SimilarityService,
  Validation
}

abstract class SimilarityController(
  val useCasePrefix: UseCasePrefix.Value,
  service: => Try[SimilarityService[Future]],
  protected val SimilaritySearch: Authorization[UserPermissions]
)(
  implicit ec: ExecutionContext
)
extends BaseController
with JsonOps
with AuthorizationOps[UserPermissions]
{
  protected lazy val similarityService: Try[SimilarityService[Future]] =
    service
  protected implicit lazy val authService: UserAuthenticationService =
    UserAuthenticationService
      .getInstance
      .get

  private val logger = Logger(getClass)

  def enabled(): Boolean =
    SimilarityFeature.enabled

  // Build the index at startup in background: searches return 503 until ready; failed lookup needs restart.
  if (enabled())
    similarityService.failed.foreach(error => logger.error("Similarity service unavailable",error))

  // The route guard is authoritative: disabled routes return 404 before authentication.
  def routes: Routes = {
    case GET(p"/similarity/config") if enabled() => config
    case GET(p"/similarity/patients/$patientId") if enabled() => indexPatient(patientId)
    case POST(p"/similarity/searches") if enabled() => search
    case POST(p"/similarity/explanations") if enabled() => explain
  }

  def config: Action[AnyContent] =
    AuthorizedAction(SimilaritySearch).async { _ =>
      withService(service => Future.successful(Right(service.config)))
    }

  def indexPatient(patientId: String): Action[AnyContent] =
    AuthorizedAction(SimilaritySearch).async { request =>
      withService(_.indexPatient(patientId,request.getQueryString("metric"),request.agent.id))
    }

  // Parse the body as JSON only; request validation runs once, after authorization.
  private def searchBody: BodyParser[JsValue] =
    BodyParser("similarity JSON") { request =>
      val normalizeError: Result => Result = result =>
      {
        if (result.header.status == BAD_REQUEST) BadRequest(Json.toJson(Outcome("Malformed JSON")))
        else result
      }

      parse.tolerantJson(request)
        .map(_.left.map(normalizeError))
    }

  def search: Action[JsValue] =
    AuthorizedAction(searchBody)(SimilaritySearch).async { req =>
      Validation.readRequest(req.body) match {
        case Left(error) => Future.successful(errorResult(error))
        case Right(request) => withService(_.search(request,req.agent.id))
      }
    }

  def explain: Action[JsValue] =
    AuthorizedAction(searchBody)(SimilaritySearch).async { req =>
      Validation.readExplanationRequest(req.body) match {
        case Left(error) => Future.successful(errorResult(error))
        case Right(request) => withService(_.explain(request,req.agent.id))
      }
    }

  protected val similarityErrorOutcome: SimilarityError => (Int,Outcome) = {
    case SimilarityError.NotFound(message) => NOT_FOUND -> Outcome(message)
    case SimilarityError.Invalid(messages) =>
      BAD_REQUEST -> NonEmptyList.fromList(messages).fold(Outcome("Invalid request"))(Outcome(_))
    case SimilarityError.Incompatible(supported) =>
      CONFLICT -> Outcome(s"Unsupported contract, supported: ${supported.mkString(",")}")
    case SimilarityError.NotReady => SERVICE_UNAVAILABLE -> Outcome("Similarity index not ready")
  }

  private def errorResult(error: SimilarityError): Result = {
    val (status,outcome) = similarityErrorOutcome(error)
    Status(status)(Json.toJson(outcome))
  }

  private def withService[T: Writes](
    call: SimilarityService[Future] => Future[Either[SimilarityError,T]]
  ): Future[Result] =
    similarityService.fold(
      _ => Future.successful(ServiceUnavailable(Json.toJson(Outcome("Similarity service not available")))),
      service => Future.delegate(call(service))
        .map(JsonResult(_)(similarityErrorOutcome))
        .recover {
          case NonFatal(error) =>
            logger.error("Similarity service call failed",error)
            InternalServerError(Json.toJson(Outcome("Server error: similarity service failed")))
        }
    )
}

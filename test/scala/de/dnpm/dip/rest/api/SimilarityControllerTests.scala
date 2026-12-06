package de.dnpm.dip.rest.api


import scala.concurrent.{
  ExecutionContext,
  Future
}
import scala.collection.immutable.SeqMap
import scala.util.{
  Failure,
  Success,
  Try
}
import org.apache.pekko.actor.ActorSystem
import org.apache.pekko.stream.{
  Materializer,
  SystemMaterializer
}
import org.scalatest.BeforeAndAfterAll
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.must.Matchers
import play.api.inject.guice.GuiceApplicationBuilder
import play.api.routing.SimpleRouter
import play.api.routing.Router.Routes
import play.api.libs.json.{
  JsObject,
  JsValue,
  Json
}
import play.api.mvc.{
  ControllerComponents,
  EssentialAction,
  Result
}
import play.api.test.FakeRequest
import play.api.test.Helpers._
import de.dnpm.dip.rest.util.AuthorizationConversions._
import de.dnpm.dip.auth.api.UserAuthenticationService
import de.dnpm.dip.similarity.core.{
  Counts,
  EffectiveProfile,
  ExplanationRequest,
  ExplanationResult,
  IndexPatientView,
  Limits,
  Row,
  SearchRequest,
  SearchResult,
  SimilarityConfig,
  SimilarityError,
  SimilarityService,
  UseCase,
  Validation
}

class SimilarityControllerTests extends AnyFlatSpec
with Matchers
with BeforeAndAfterAll
{
  private implicit val system: ActorSystem = ActorSystem("similarity-routes-test")
  private implicit val mat: Materializer = SystemMaterializer(system).materializer
  private implicit val ec: ExecutionContext = system.dispatcher

  private val contractVersion = Validation.Contract
  private val searchRequest = Json.obj(
    "contract" -> contractVersion,"useCase" -> "MTB","indexPatientId" -> "p","parameters" -> Json.obj()
  )
  private val explanationRequest = searchRequest ++ Json.obj("rerank" -> Json.obj(),"patientId" -> "q")
  private val profile = EffectiveProfile("test","default",SeqMap.empty,SeqMap.empty,"LOW",1)

  private class StubService extends SimilarityService[Future]
  {
    var fail: Option[Throwable] = None
    var throwSynchronously = false
    override def config: SimilarityConfig = {
      fail.foreach(t => throw t)
      SimilarityConfig(contractVersion,UseCase.MTB,"test",Vector.empty,Vector.empty,Vector.empty,Limits())
    }
    private def answer[T](value: T): Future[T] = fail match {
      case Some(t) if throwSynchronously => throw t
      case Some(t) => Future.failed(t)
      case None => Future.successful(value)
    }
    var indexAnswer: Either[SimilarityError,IndexPatientView] = Right(IndexPatientView(
      contractVersion,UseCase.MTB,"p","test",SeqMap.empty,"default",profile,
      SeqMap.empty,Vector.empty,SeqMap.empty,None,Vector.empty,Json.obj()))
    var searchAnswer: Either[SimilarityError,SearchResult] = Right(SearchResult(
      contractVersion,UseCase.MTB,"p","test",SeqMap.empty,profile,Vector.empty,SeqMap.empty,
      None,Counts(0,None,0,None),None,None,Vector.empty,Vector.empty))
    var explanationAnswer: Either[SimilarityError,ExplanationResult] = Right(ExplanationResult(
      contractVersion,UseCase.MTB,"p","test",profile,
      Row("q",1,"LOW",0.0,None,None,Vector.empty,Json.obj())))
    var indexCalls = Vector.empty[(String,Option[String],String)]
    var searchCalls = Vector.empty[(SearchRequest,String)]
    var explanationCalls = Vector.empty[(ExplanationRequest,String)]
    override def indexPatient(
      id: String,
      metric: Option[String],
      user: String
    ): Future[Either[SimilarityError,IndexPatientView]] = {
      indexCalls :+= ((id,metric,user))
      answer(indexAnswer)
    }
    override def search(
      request: SearchRequest,
      user: String
    ): Future[Either[SimilarityError,SearchResult]] = {
      searchCalls :+= ((request,user))
      answer(searchAnswer)
    }
    override def explain(
      request: ExplanationRequest,
      user: String
    ): Future[Either[SimilarityError,ExplanationResult]] = {
      explanationCalls :+= ((request,user))
      answer(explanationAnswer)
    }
  }

  private class Controller(
    service: Try[SimilarityService[Future]],
    var flag: Boolean = false
  )
  extends SimilarityController(UseCasePrefix.MTB,service,TestSimilarityPermissions.Search)
  {
    override val controllerComponents: ControllerComponents =
      stubControllerComponents(playBodyParsers = stubPlayBodyParsers(mat))
    override protected implicit lazy val authService: UserAuthenticationService = StubAuthService
    flag = true
    var lookups = 0
    override def enabled(): Boolean = flag
    override protected lazy val similarityService: Try[SimilarityService[Future]] = {
      lookups += 1
      service
    }
  }

  private val postPaths = Seq("/similarity/searches","/similarity/explanations")
  private val paths = Seq(GET -> "/similarity/config",GET -> "/similarity/patients/p") ++ postPaths.map(POST -> _)

  private def requestBody(path: String): JsValue =
    if (path == "/similarity/explanations") explanationRequest else searchRequest

  private def send(
    controller: Controller,
    method: String,
    path: String,
    body: String = "",
    header: Option[String] = Some("Bearer all")
  ): Future[Result] = {
    val request = FakeRequest(method,path)
      .withHeaders(
        (Seq(CONTENT_TYPE -> "application/json") ++ header.map(AUTHORIZATION -> _)): _*
      )
      .withBody(if (body.isEmpty) requestBody(path).toString else body)
    call(controller.routes(request).asInstanceOf[EssentialAction],request)
  }

  private def issues(messages: String*): JsValue =
    Json.obj("issues" -> messages.map(m => Json.obj("severity" -> "error","details" -> m)))

  "Similarity routes" must "load the service at startup only when enabled and guard every route before authentication or body parsing" in {
    for (flag <- Seq(false,true)) {
      var lookups = 0
      val controller = new SimilarityController(UseCasePrefix.MTB,{
        lookups += 1
        Success(new StubService)
      },TestSimilarityPermissions.Search)
      {
        override val controllerComponents: ControllerComponents =
          stubControllerComponents(playBodyParsers = stubPlayBodyParsers(mat))
        override def enabled(): Boolean = flag
      }
      for ((method,path) <- paths; body <- Seq("{",searchRequest.toString)) {
        val req = FakeRequest(method,path).withBody(body)
        controller.routes.isDefinedAt(req) mustBe flag
      }
      lookups mustBe (if (flag) 1 else 0)
    }
  }

  "Similarity routes" must "return HTTP 404 before parsing malformed bodies or authenticating when disabled" in {
    val controller = new Controller(Failure(new IllegalStateException("must not load")))
    controller.flag = false
    val router = new SimpleRouter
    {
      override def routes: Routes = controller.routes
    }
    val app = new GuiceApplicationBuilder()
      .configure("play.http.errorHandler" -> classOf[ErrorHandler].getName)
      .router(router.withPrefix("/mtb"))
      .build()
    running(app) {
      for ((method,path) <- paths) {
        val req = FakeRequest(method,s"/mtb$path")
          .withHeaders(CONTENT_TYPE -> "application/json")
          .withBody("{")
        val response = route(app,req).get
        status(response) mustBe NOT_FOUND
        (contentAsJson(response) \ "issues").as[Seq[JsValue]] must not be empty
      }
    }
    controller.lookups mustBe 0
  }

  "Similarity routes" must "require authentication and permission on every route" in {
    val service = new StubService
    val controller = new Controller(Success(service))
    for ((method,path) <- paths) {
      status(send(controller,method,path,header = None)) mustBe UNAUTHORIZED
      status(send(controller,method,path,header = Some("Bearer invalid"))) mustBe UNAUTHORIZED
      status(send(controller,method,path,header = Some("Bearer all-but:test_similarity_search"))) mustBe FORBIDDEN
    }
    controller.lookups mustBe 0
    service.indexCalls mustBe empty
    service.searchCalls mustBe empty
    service.explanationCalls mustBe empty
    val config = send(controller,GET,"/similarity/config")
    status(config) mustBe OK
    (contentAsJson(config) \ "defaultMetric").as[String] mustBe "test"
  }

  "Similarity routes" must "forward the authenticated user id on search" in {
    val service = new StubService
    val controller = new Controller(Success(service))
    val request = searchRequest.as[SearchRequest]
    for (id <- Seq("search-user","search-other-user")) {
      status(send(controller,POST,"/similarity/searches",header = Some(s"Bearer all as:$id"))) mustBe OK
    }
    service.searchCalls mustBe Vector((request,"search-user"),(request,"search-other-user"))
  }

  "Similarity routes" must "forward the authenticated user id on index patient" in {
    val service = new StubService
    val controller = new Controller(Success(service))
    for (id <- Seq("index-user","index-other-user")) {
      status(send(controller,GET,"/similarity/patients/p",header = Some(s"Bearer all as:$id"))) mustBe OK
    }
    service.indexCalls mustBe Vector(("p",None,"index-user"),("p",None,"index-other-user"))
  }

  "Similarity routes" must "forward the authenticated user id on explanation" in {
    val service = new StubService
    val controller = new Controller(Success(service))
    val request = explanationRequest.as[ExplanationRequest]
    for (id <- Seq("explanation-user","explanation-other-user")) {
      status(send(controller,POST,"/similarity/explanations",header = Some(s"Bearer all as:$id"))) mustBe OK
    }
    service.explanationCalls mustBe Vector((request,"explanation-user"),(request,"explanation-other-user"))
  }

  "Similarity routes" must "forward absent, named, empty and repeated metric query parameters and the authenticated user" in {
    val service = new StubService
    val controller = new Controller(Success(service))
    val metricQueries = Seq(
      "" -> None,
      "?metric=x" -> Some("x"),
      "?metric=" -> Some(""),
      "?metric=x&metric=y" -> Some("x")
    )
    for ((query,metric) <- metricQueries) {
      status(send(controller,GET,s"/similarity/patients/p$query")) mustBe OK
      service.indexCalls.last mustBe (("p",metric,"it-user"))
    }
  }

  "Similarity routes" must "map every service error to the gateway error body on index, search and explanation" in {
    val service = new StubService
    val controller = new Controller(Success(service))
    val errors = Seq(
      (SimilarityError.NotFound("Patient nicht gefunden: p1"),NOT_FOUND,issues("Patient nicht gefunden: p1")),
      (SimilarityError.Invalid(List("Fehler eins","Fehler zwei")),BAD_REQUEST,issues("Fehler eins","Fehler zwei")),
      (SimilarityError.Invalid(Nil),BAD_REQUEST,issues("Invalid request")),
      (
        SimilarityError.Incompatible(List(contractVersion)),
        CONFLICT,
        issues(s"Unsupported contract, supported: $contractVersion")
      ),
      (SimilarityError.NotReady,SERVICE_UNAVAILABLE,issues("Similarity index not ready"))
    )
    for ((error,code,body) <- errors) {
      service.indexAnswer = Left(error)
      service.searchAnswer = Left(error)
      service.explanationAnswer = Left(error)
      for ((method,path) <- paths.tail) {
        val response = send(controller,method,path)
        status(response) mustBe code
        contentAsJson(response) mustBe body
      }
    }
  }

  "Similarity routes" must "return 503 on every route when service lookup fails" in {
    val controller = new Controller(Failure(new IllegalStateException("unavailable")))
    for ((method,path) <- paths) {
      val response = send(controller,method,path)
      status(response) mustBe SERVICE_UNAVAILABLE
      contentAsJson(response) mustBe issues("Similarity service not available")
    }
  }

  "Similarity routes" must "authenticate and authorize before validating any parsed JSON body" in {
    val controller = new Controller(Failure(new IllegalStateException("must not load")))
    for (path <- postPaths;
         body <- Seq("[]","{}","{\"contract\":17}",Json.obj("contract" -> contractVersion).toString,
                     Json.obj("contract" -> "v9").toString)) {
      status(send(controller,POST,path,body,None)) mustBe UNAUTHORIZED
      status(send(controller,POST,path,body,
        Some("Bearer all-but:test_similarity_search"))) mustBe FORBIDDEN
    }
    controller.lookups mustBe 0
  }

  "Similarity routes" must "return 500 with gateway issues for failed futures and synchronous service exceptions" in {
    val service = new StubService
    val controller = new Controller(Success(service))
    for (failure <- Seq(new IllegalArgumentException("metric violation"),new IllegalStateException("metric failure"));
         synchronous <- Seq(false,true)) {
      service.fail = Some(failure)
      service.throwSynchronously = synchronous
      for ((method,path) <- paths) {
        val response = send(controller,method,path)
        status(response) mustBe INTERNAL_SERVER_ERROR
        contentAsJson(response) mustBe issues("Server error: similarity service failed")
      }
    }
  }

  "Similarity routes" must "preserve 413 for bodies larger than the JSON parser limit" in {
    val controller = new Controller(Failure(new IllegalStateException("must not load")))
    val oversized = Json.obj("padding" -> ("x" * (2 * 1024 * 1024))).toString
    for (path <- postPaths) {
      status(send(controller,POST,path,oversized)) mustBe REQUEST_ENTITY_TOO_LARGE
    }
    controller.lookups mustBe 0
  }

  "Similarity routes" must "reject malformed and unreadable bodies and check contract before other fields or service lookup" in {
    val service = new StubService
    val controller = new Controller(Success(service))
    for (path <- postPaths) {
      val malformed = send(controller,POST,path,"{")
      status(malformed) mustBe BAD_REQUEST
      contentAsJson(malformed) mustBe issues("Malformed JSON")
      for (body <- Seq("[]","{}","{\"contract\":17}","{\"contract\":null}",
                       Json.obj("contract" -> contractVersion).toString)) {
        val response = send(controller,POST,path,body)
        status(response) mustBe BAD_REQUEST
        (contentAsJson(response) \ "issues").as[Seq[JsValue]] must not be empty
      }
      for (version <- Seq("v0","v0.2","v9");
           body <- Seq(Json.obj("contract" -> version),
                       requestBody(path).as[JsObject] + ("contract" -> Json.toJson(version)))) {
        val response = send(controller,POST,path,body.toString)
        status(response) mustBe CONFLICT
        contentAsJson(response) mustBe issues(s"Unsupported contract, supported: $contractVersion")
      }
    }
    controller.lookups mustBe 0
    service.searchCalls mustBe empty
    service.explanationCalls mustBe empty
  }

  "Similarity routes" must "reject missing or wrongly typed explanation members before calling the service" in {
    val service = new StubService
    val controller = new Controller(Success(service))
    val request = explanationRequest.as[JsObject]
    val invalid = Seq(
      request - "rerank",
      request - "patientId",
      request + ("rerank" -> Json.arr()),
      request + ("patientId" -> Json.toJson(17))
    )
    for (body <- invalid) {
      val response = send(controller,POST,"/similarity/explanations",body.toString)
      status(response) mustBe BAD_REQUEST
      (contentAsJson(response) \ "issues").as[Seq[JsValue]] must not be empty
    }
    controller.lookups mustBe 0
    service.explanationCalls mustBe empty
  }

  "Similarity routes" must "reject malformed JSON even before authentication" in {
    val controller = new Controller(Failure(new IllegalStateException("must not load")))
    for (path <- postPaths) {
      val response = send(controller,POST,path,"{",None)
      status(response) mustBe BAD_REQUEST
      contentAsJson(response) mustBe issues("Malformed JSON")
    }
    controller.lookups mustBe 0
  }

  override protected def afterAll(): Unit = {
    try {
      await(system.terminate())
      ()
    } finally super.afterAll()
  }
}

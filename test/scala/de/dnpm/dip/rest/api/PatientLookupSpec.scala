package de.dnpm.dip.rest.api

import java.lang.reflect.Proxy
import java.time.{Instant, LocalDateTime}
import scala.concurrent.{ExecutionContext, Future}
import scala.jdk.CollectionConverters._
import scala.util.Random
import cats.Monad
import org.apache.pekko.actor.ActorSystem
import org.apache.pekko.stream.{Materializer, SystemMaterializer}
import org.scalatest.BeforeAndAfterAll
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.must.Matchers
import org.slf4j.LoggerFactory
import ch.qos.logback.classic.{Level, Logger, LoggerContext}
import ch.qos.logback.classic.spi.ILoggingEvent
import ch.qos.logback.core.read.ListAppender
import play.api.cache.{AsyncCacheApi, Cached}
import play.api.libs.json.{JsNull, JsValue, Json, OFormat}
import play.api.mvc.{ControllerComponents, EssentialAction, Result}
import play.api.routing.Router.Routes
import play.api.test.FakeRequest
import play.api.test.Helpers._
import de.ekut.tbi.generators.Gen
import de.dnpm.dip.auth.api.{Authorization, UserAuthenticationService, UserPermissions}
import de.dnpm.dip.coding.Coding
import de.dnpm.dip.model.{Id, Patient, Site, Snapshot}
import de.dnpm.dip.mtb.model.MTBPatientRecord
import de.dnpm.dip.mtb.query.api._
import de.dnpm.dip.rd.model.RDPatientRecord
import de.dnpm.dip.rd.query.api._
import de.dnpm.dip.rest.util.AuthorizationConversions._
import de.dnpm.dip.service.mvh.MVHService
import de.dnpm.dip.service.query._
import de.dnpm.dip.service.validation.ValidationService
import de.dnpm.dip.util.Completer

class PatientLookupSpec extends AnyFlatSpec with Matchers with BeforeAndAfterAll
{
  private implicit val system: ActorSystem = ActorSystem("patient-lookup-test")
  private implicit val mat: Materializer = SystemMaterializer(system).materializer
  private implicit val ec: ExecutionContext = system.dispatcher
  private implicit val random: Random = new Random(42)
  private val previousSite = Option(System.getProperty(Site.PROP))
  if (previousSite.isEmpty && sys.env.get(Site.ENV).isEmpty) {
    System.setProperty(Site.PROP,"TEST:Test site")
  }

  private class Fixture[U <: UseCaseConfig](
    prefix: UseCasePrefix.Value,
    records: Seq[U#PatientRecord],
    directory: Authorization[UserPermissions],
    readRecord: Authorization[UserPermissions]
  )(implicit recordFormat: OFormat[U#PatientRecord], criteriaFormat: OFormat[U#Criteria])
  {
    val criteriaReads: OFormat[U#Criteria] = criteriaFormat
    val components: ControllerComponents =
      stubControllerComponents(playBodyParsers = stubPlayBodyParsers(mat))
    val id = Query.Id(s"${prefix}-directory-session")
    val patientId: String = records.head.patient.id.value
    val path = s"/queries/${id.value}/patient-matches:lookup"
    var session: Option[Query[U#Criteria]] = Some(Query(
      id,LocalDateTime.now,Querier("it-user"),Coding(Query.Mode.Local),Seq.empty,None,600,Instant.now
    ))
    var resultReads = 0
    val resultSet = new ResultSet[U#PatientRecord,U#Criteria] {
      override type Filter = Filters[U#PatientRecord]
      override val id: Query.Id = Fixture.this.id
      override val results: Seq[Query.Match[U#PatientRecord,U#Criteria]] =
        records.map(record => Query.Match(Snapshot.of(record),None))
      override val defaultFilter: Filter = new Filters[U#PatientRecord] {
        override val patient = PatientFilter.empty
      }
      override protected implicit def toPredicate[F >: Filter](filter: F): U#PatientRecord => Boolean =
        _ => throw new AssertionError(s"Lookup must not use a patient filter: $filter")
    }
    val service = Proxy.newProxyInstance(
      classOf[QueryService[Future,Monad[Future],U]].getClassLoader,
      Array(classOf[QueryService[Future,Monad[Future],U]]),
      (_, method, args) => method.getName match {
        case "get" => Future.successful(if (args(0).toString == id.value) session else None)
        case "resultSet" =>
          resultReads += 1
          Future.successful(Some(resultSet))
        case name => throw new AssertionError(s"Unexpected query service call: $name")
      }
    ).asInstanceOf[QueryService[Future,Monad[Future],U]]

    val controller = new UseCaseController[U](prefix)
      with QueryAuthorizations[UserPermissions]
      with ValidationAuthorizations[UserPermissions]
      with JsonSchemata[de.dnpm.dip.service.DataUpload[U#PatientRecord]]
      with UseCaseHypermedia[U]
    {
      override def controllerComponents: ControllerComponents = components
      override protected implicit val authService: UserAuthenticationService = StubAuthService
      override protected val queryService = service
      override protected val validationService: ValidationService[Future,Monad[Future],U#PatientRecord] = null
      override protected val mvhService: MVHService[Future,Monad[Future],U#PatientRecord] = null
      override protected val cache: AsyncCacheApi = null
      override protected val cached: Cached = null
      override protected implicit val completer: Completer[U#PatientRecord] = Completer.of(identity[U#PatientRecord])
      override protected implicit val patientSetter: (U#PatientRecord,Patient) => U#PatientRecord =
        (_,_) => throw new AssertionError("Lookup must not change a record")
      override protected val formattedSchemata = Map.empty[String,cats.Eval[String]]
      override protected def FilterFrom(req: play.api.mvc.RequestHeader): Filter =
        throw new AssertionError(s"Lookup must not filter results: ${req.path}")
      override protected val filterComponent = PartialFunction.empty[String,Filter => JsValue]
      override def mvhReport(criteria: de.dnpm.dip.service.mvh.Report.Criteria) =
        throw new AssertionError(s"Lookup must not request a report: $criteria")
      override val ReadPatientDirectory = directory
      override val ReadPatientRecord = readRecord
      override val SubmitQuery = directory
      override val ReadQueryResult = directory
      override val ReadValidationInfos = directory
      override val ReadValidationReport = directory
      override val ReadInvalidPatientRecord = directory
    }

    val router = new UseCaseRouter[U] with FakeDataGen[U#PatientRecord] {
      override protected val controller: UseCaseController[U] = Fixture.this.controller
      override val additionalRoutes: Routes = PartialFunction.empty
    }

    def send(
      body: String = Json.obj("id" -> patientId).toString,
      token: Option[String] = Some("Bearer all"),
      requestPath: String = path
    ): Future[Result] = {
      val request = FakeRequest(POST,requestPath)
        .withHeaders((Seq(CONTENT_TYPE -> "application/json") ++ token.map(AUTHORIZATION -> _)): _*)
        .withBody(body)
      call(router.routes(request).asInstanceOf[EssentialAction],request)
    }
  }

  private def mtb(): Fixture[MTBConfig] = {
    import de.dnpm.dip.mtb.gens.Generators._
    val record = Gen.of[MTBPatientRecord].next
    new Fixture[MTBConfig](UseCasePrefix.MTB,Seq(
      record.copy(patient = record.patient.copy(id = Id("MTB-Case-AbC"),managingSite = Some(Site.local))),
      record.copy(patient = record.patient.copy(id = Id("remote-case"),managingSite = Some(Coding[Site]("REMOTE")))),
      record.copy(patient = record.patient.copy(id = Id("no-site-case"),managingSite = None))
    ),MTBPatientDirectoryPermissions.Read,MTBQueryPermissions.ReadPatientRecord)
  }

  private def rd(): Fixture[RDConfig] = {
    import de.dnpm.dip.rd.gens.Generators._
    val record = Gen.of[RDPatientRecord].next
    new Fixture[RDConfig](UseCasePrefix.RD,Seq(
      record.copy(patient = record.patient.copy(id = Id("RD-Case-AbC"),managingSite = Some(Site.local))),
      record.copy(patient = record.patient.copy(id = Id("remote-case"),managingSite = Some(Coding[Site]("REMOTE")))),
      record.copy(patient = record.patient.copy(id = Id("no-site-case"),managingSite = None))
    ),RDPatientDirectoryPermissions.Read,RDQueryPermissions.ReadPatientRecord)
  }

  private def withLogs[A](test: (ListAppender[ILoggingEvent],ListAppender[ILoggingEvent]) => A): A = {
    val context = LoggerFactory.getILoggerFactory.asInstanceOf[LoggerContext]
    val audit = LoggerFactory.getLogger("dnpm.dip.audit").asInstanceOf[Logger]
    val previousLevel = audit.getLevel
    val access = new ListAppender[ILoggingEvent]
    val all = new ListAppender[ILoggingEvent]
    access.start()
    all.start()
    val loggers = context.getLoggerList.asScala.toVector
    loggers.foreach(_.addAppender(all))
    audit.setLevel(Level.INFO)
    audit.addAppender(access)
    try test(access,all)
    finally {
      audit.detachAppender(access)
      loggers.foreach(_.detachAppender(all))
      audit.setLevel(previousLevel)
      access.stop()
      all.stop()
    }
  }

  private def issues(message: String): JsValue =
    Json.obj("issues" -> Json.arr(Json.obj("severity" -> "error","details" -> message)))

  private def checks[U <: UseCaseConfig](uc: String, make: () => Fixture[U], otherId: String): Unit = {
    s"$uc patient lookup" must "return a local hit with existing collection and record links and no caching" in {
      val f = make()
      val response = f.send()
      status(response) mustBe OK
      header(CACHE_CONTROL,response) mustBe Some("no-store")
      val json = contentAsJson(response)
      (json \ "size").as[Int] mustBe 1
      val entry = (json \ "entries").as[Seq[JsValue]].head
      (entry \ "id").as[String] mustBe f.patientId
      (entry \ "_links" \ "patient-record").as[String] mustBe
        s"/$uc/queries/${f.id.value}/patient-record/${f.patientId}"
      (json \ "_links" \ "query").as[String] mustBe s"/$uc/queries/${f.id.value}"
      (entry \ "matchingCriteria").toOption mustBe None
    }

    it must "strip surrounding whitespace and match only exact case-sensitive local identifiers" in {
      val f = make()
      status(f.send(Json.obj("id" -> s" \t\r\n${f.patientId}\n ").toString)) mustBe OK
      (contentAsJson(f.send(Json.obj("id" -> s" \n${f.patientId}\n ").toString)) \ "size").as[Int] mustBe 1
      for (id <- Seq(f.patientId.dropRight(1),f.patientId.toLowerCase(java.util.Locale.ROOT),
                     otherId,"remote-case","no-site-case","x" * 256)) {
        val response = f.send(Json.obj("id" -> id).toString)
        status(response) mustBe OK
        (contentAsJson(response) \ "size").as[Int] mustBe 0
        (contentAsJson(response) \ "entries").as[Seq[JsValue]] mustBe empty
        header(CACHE_CONTROL,response) mustBe Some("no-store")
      }
    }

    it must "reject absent, malformed, missing, non-string, blank and oversized identifiers without logging" in withLogs { (audit,_) =>
      val f = make()
      for (body <- Seq("","{","{}","[]","null","{\"id\":17}","{\"id\":null}",
                       "{\"id\":[]}","{\"id\":{}}","{\"id\":true}",
                       Json.obj("id" -> " \t\n ").toString,Json.obj("id" -> ("x" * 257)).toString)) {
        val response = f.send(body)
        status(response) mustBe BAD_REQUEST
        contentAsJson(response) mustBe issues("Invalid patient ID")
      }
      f.resultReads mustBe 0
      audit.list mustBe empty
    }

    it must "require authentication, both permissions and session ownership and preserve unknown-session errors" in withLogs { (audit,_) =>
      val f = make()
      status(f.send(token = None)) mustBe UNAUTHORIZED
      for (permission <- Seq(s"${uc}_patient_directory_read",s"${uc}_patient_record_read")) {
        status(f.send(token = Some(s"Bearer all-but:$permission"))) mustBe FORBIDDEN
      }
      status(f.send(token = Some("Bearer all as:other-user"))) mustBe FORBIDDEN
      val missing = f.send(requestPath = "/queries/unknown/patient-matches:lookup")
      status(missing) mustBe NOT_FOUND
      contentAsJson(missing) mustBe issues("Invalid Query ID, your query session probably timed out")
      f.resultReads mustBe 0
      audit.list mustBe empty
    }

    it must "write one structured access event per hit or miss with the token subject and only confirmed identifiers" in withLogs { (audit,_) =>
      val f = make()
      for (id <- Seq(f.patientId,"unknown")) {
        status(f.send(Json.obj("id" -> id).toString)) mustBe OK
      }
      audit.list.size mustBe 2
      val events = audit.list.asScala.toSeq
      events.foreach { event =>
        event.getLevel mustBe Level.INFO
        event.getLoggerName mustBe "dnpm.dip.audit"
        event.getFormattedMessage must not include "\n"
        val line = Json.parse(event.getFormattedMessage)
        line.as[play.api.libs.json.JsObject].keys mustBe
          Set("ts","user","useCase","action","query","outcome","resultCount","patientId")
        Instant.parse((line \ "ts").as[String]).isAfter(Instant.now.minusSeconds(60)) mustBe true
        (line \ "user").as[String] mustBe "it-user"
        (line \ "useCase").as[String] mustBe uc.toUpperCase(java.util.Locale.ROOT)
        (line \ "action").as[String] mustBe "PATIENT_LOOKUP"
        (line \ "query").as[String] mustBe f.id.value
      }
      val hit = Json.parse(events.head.getFormattedMessage)
      (hit \ "outcome").as[String] mustBe "HIT"
      (hit \ "resultCount").as[Int] mustBe 1
      (hit \ "patientId").as[String] mustBe f.patientId
      val miss = Json.parse(events.last.getFormattedMessage)
      (miss \ "outcome").as[String] mustBe "NO_HIT"
      (miss \ "resultCount").as[Int] mustBe 0
      (miss \ "patientId").get mustBe JsNull
    }

    it must "keep unconfirmed input out of every logger on successful and rejected requests" in withLogs { (audit,all) =>
      val f = make()
      val sentinel = "ZZ-SENTINEL-4711"
      status(f.send(Json.obj("id" -> sentinel).toString)) mustBe OK
      status(f.send(s"{\"id\":\"$sentinel")) mustBe BAD_REQUEST
      status(f.send(Json.obj("id" -> (sentinel * 20)).toString)) mustBe BAD_REQUEST
      audit.list.size mustBe 1
      all.list.asScala must not be empty
      for (event <- all.list.asScala ++ audit.list.asScala) {
        event.getFormattedMessage must not include sentinel
        Option(event.getArgumentArray).toSeq.flatten.mkString must not include sentinel
        Option(event.getThrowableProxy).map(_.getMessage).getOrElse("") must not include sentinel
      }
    }

    it must "dispatch only POST on the lookup route" in {
      val f = make()
      f.router.routes.isDefinedAt(FakeRequest(POST,f.path)) mustBe true
      f.router.routes.isDefinedAt(FakeRequest(GET,f.path)) mustBe false
      status(f.send()) mustBe OK
      f.resultReads mustBe 1
    }

    it must "return the lookup response when an access-log appender fails" in {
      val f = make()
      val audit = LoggerFactory.getLogger("dnpm.dip.audit").asInstanceOf[Logger]
      val previousLevel = audit.getLevel
      val failing = new ch.qos.logback.core.AppenderBase[ILoggingEvent] {
        override protected def append(event: ILoggingEvent): Unit =
          throw new AssertionError(s"Cannot append ${event.getLoggerName}")
      }
      failing.start()
      audit.setLevel(Level.INFO)
      audit.addAppender(failing)
      try {
        val response = f.send()
        status(response) mustBe OK
        (contentAsJson(response) \ "size").as[Int] mustBe 1
      } finally {
        audit.detachAppender(failing)
        audit.setLevel(previousLevel)
        failing.stop()
      }
    }

    it must "reject federated sessions and sessions with criteria before reading results or writing access events" in withLogs { (audit,_) =>
      val f = make()
      val original = f.session.get
      val criteria = Json.parse("{}").as[U#Criteria](f.criteriaReads)
      for (query <- Seq(original.copy(mode = Coding(Query.Mode.Federated)),original.copy(criteria = Some(criteria)))) {
        f.session = Some(query)
        val response = f.send()
        status(response) mustBe BAD_REQUEST
        contentAsJson(response) mustBe issues("Not a local query without criteria")
      }
      f.resultReads mustBe 0
      audit.list mustBe empty
    }
  }

  checks("mtb",() => mtb(),"RD-Case-AbC")
  checks("rd",() => rd(),"MTB-Case-AbC")

  override protected def afterAll(): Unit = {
    try {
      previousSite match {
        case Some(value) => System.setProperty(Site.PROP,value)
        case None => System.clearProperty(Site.PROP)
      }
      await(system.terminate())
      ()
    } finally super.afterAll()
  }
}

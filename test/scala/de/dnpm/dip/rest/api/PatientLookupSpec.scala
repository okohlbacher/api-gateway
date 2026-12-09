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
import play.api.libs.json.{JsValue, Json, OFormat}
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
import de.dnpm.dip.rest.util.sapphyre.Hyper
import de.dnpm.dip.service.mvh.MVHService
import de.dnpm.dip.service.query._
import de.dnpm.dip.service.validation.ValidationService
import de.dnpm.dip.util.Completer

abstract class PatientDirectoryFixture extends AnyFlatSpec with Matchers with BeforeAndAfterAll
{
  private implicit val system: ActorSystem = ActorSystem("patient-lookup-test")
  protected implicit val mat: Materializer = SystemMaterializer(system).materializer
  private implicit val ec: ExecutionContext = system.dispatcher
  private implicit val random: Random = new Random(42)
  private val previousSite = Option(System.getProperty(Site.PROP))
  if (previousSite.isEmpty && sys.env.get(Site.ENV).isEmpty) {
    System.setProperty(Site.PROP,"TEST:Test site")
  }

  protected class Fixture[U <: UseCaseConfig](
    prefix: UseCasePrefix.Value,
    val records: Seq[U#PatientRecord],
    diagnosis: U#PatientRecord => Coding[Any],
    directory: Authorization[UserPermissions],
    readRecord: Authorization[UserPermissions],
    solvedOf: U#PatientRecord => Option[Boolean] = (_: U#PatientRecord) => None
  )(implicit recordFormat: OFormat[U#PatientRecord], criteriaFormat: OFormat[U#Criteria])
  {
    val criteriaReads: OFormat[U#Criteria] = criteriaFormat
    val components: ControllerComponents =
      stubControllerComponents(playBodyParsers = stubPlayBodyParsers(mat))
    val id = Query.Id(s"${prefix}-directory-session")
    val patientId: String = records.head.patient.id.value
    val path = s"/queries/${id.value}/patient-directory:lookup"
    val listPath = s"/queries/${id.value}/patient-directory"
    var session: Option[Query[U#Criteria]] = Some(Query(
      id,LocalDateTime.now,Querier("it-user"),Coding(Query.Mode.Local),Seq.empty,None,600,Instant.now
    ))
    var resultReads = 0
    var wrapped = 0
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
      override protected val mainDiagnosis = diagnosis
      override protected val solved = solvedOf
      override implicit def HyperPatientDirectoryEntry(
        implicit id: Query.Id
      ): Hyper.Mapper[PatientDirectoryEntry] = {
        val wrap = super.HyperPatientDirectoryEntry(id)
        entry => {
          wrapped += 1
          wrap(entry)
        }
      }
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

    def list(query: String = "", token: Option[String] = Some("Bearer all"),
             requestPath: String = listPath): Future[Result] = {
      val request = FakeRequest(GET,requestPath + query)
        .withHeaders(token.map(AUTHORIZATION -> _).toSeq: _*)
      call(router.routes(request).asInstanceOf[EssentialAction],request)
    }
  }

  private val seededIds = Seq("Ab123","Ab1234","Ab12345","CasePair-AbC","casepair-abc","space #case",
    "Grouporder-A","GROUPORDER-AB") ++
    (0 until 14).reverse.map(n => f"SharedStart-$n%02d")

  protected def mtb(): Fixture[MTBConfig] = {
    import de.dnpm.dip.mtb.gens.Generators._
    val record = Gen.of[MTBPatientRecord].next
    new Fixture[MTBConfig](UseCasePrefix.MTB,Seq(
      record.copy(patient = record.patient.copy(id = Id("MTB-Case-AbC"),managingSite = Some(Site.local))),
      record.copy(patient = record.patient.copy(id = Id("remote-case"),managingSite = Some(Coding[Site]("REMOTE")))),
      record.copy(patient = record.patient.copy(id = Id("no-site-case"),managingSite = None))
    ) ++ seededIds.zipWithIndex.map { case (id,index) =>
      record.copy(patient = record.patient.copy(id = Id(id),managingSite = Some(Site.local),
        birthDate = java.time.YearMonth.of(1970 + index % 3,1),dateOfDeath = None),
        diagnoses = record.diagnoses.map(_.copy(code = Coding[de.dnpm.dip.coding.icd.ICD10GM](
          s"C${index % 3}",s"Diagnosis $index","2026"))),
        carePlans = if (index % 3 == 0) None else record.carePlans.map(_.flatMap(plan => List(
          plan.copy(issuedOn = java.time.LocalDate.of(2025,index % 2 + 1,1)),
          plan.copy(issuedOn = java.time.LocalDate.of(2024,1,1))))))
    },MTBController.directoryDiagnosis _,MTBPatientDirectoryPermissions.Read,MTBQueryPermissions.ReadPatientRecord)
  }

  protected def rd(): Fixture[RDConfig] = {
    import de.dnpm.dip.rd.gens.Generators._
    val record = Gen.of[RDPatientRecord].next
    new Fixture[RDConfig](UseCasePrefix.RD,Seq(
      record.copy(patient = record.patient.copy(id = Id("RD-Case-AbC"),managingSite = Some(Site.local))),
      record.copy(patient = record.patient.copy(id = Id("remote-case"),managingSite = Some(Coding[Site]("REMOTE")))),
      record.copy(patient = record.patient.copy(id = Id("no-site-case"),managingSite = None))
    ) ++ seededIds.zipWithIndex.map { case (id,index) =>
      record.copy(patient = record.patient.copy(id = Id(id),managingSite = Some(Site.local),
        birthDate = java.time.YearMonth.of(1970 + index % 3,1),dateOfDeath = None),
        diagnoses = record.diagnoses.map(_.copy(codes = cats.data.NonEmptyList.one(
          Coding[de.dnpm.dip.rd.model.Orphanet](s"ORPHA:${index % 3}",s"Diagnosis $index","2026")
            .asInstanceOf[Coding[de.dnpm.dip.rd.model.RDDiagnosis.Systems]]),
          verificationStatus = Coding(if (index % 2 == 0) de.dnpm.dip.rd.model.RDDiagnosis.VerificationStatus.Confirmed
            else de.dnpm.dip.rd.model.RDDiagnosis.VerificationStatus.Partial))),
        carePlans = record.carePlans.flatMap(plan => cats.data.NonEmptyList.of(
          plan.copy(issuedOn = java.time.LocalDate.of(2025,index % 2 + 1,1)),
          plan.copy(issuedOn = java.time.LocalDate.of(2024,1,1)))))
    },RDController.directoryDiagnosis _,RDPatientDirectoryPermissions.Read,RDQueryPermissions.ReadPatientRecord,
      (r: RDPatientRecord) => Some(RDController.solved(r)))
  }

  protected def withLogs[A](test: (ListAppender[ILoggingEvent],ListAppender[ILoggingEvent]) => A): A = {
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

  protected def issues(message: String): JsValue =
    Json.obj("issues" -> Json.arr(Json.obj("severity" -> "error","details" -> message)))

  protected def rejected(response: Future[Result], expectedStatus: Int): org.scalatest.Assertion = {
    status(response) mustBe expectedStatus
    header(CACHE_CONTROL,response) mustBe Some("no-store")
  }

  protected def checks[U <: UseCaseConfig](uc: String, make: () => Fixture[U], otherId: String): Unit = {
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

    it must "strip whitespace and match full identifiers and long prefixes ignoring case" in {
      val f = make()
      status(f.send(Json.obj("id" -> s" \t\r\n${f.patientId}\n ").toString)) mustBe OK
      (contentAsJson(f.send(Json.obj("id" -> s" \n${f.patientId}\n ").toString)) \ "size").as[Int] mustBe 1
      for (id <- Seq(f.patientId.dropRight(1),f.patientId.toLowerCase(java.util.Locale.ROOT),f.patientId.take(8))) {
        (contentAsJson(f.send(Json.obj("id" -> id).toString)) \ "size").as[Int] mustBe 1
      }
      for (id <- Seq(f.patientId.take(7),otherId,"remote-case","no-site-case","x" * 256)) {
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
        rejected(response,BAD_REQUEST)
        contentAsJson(response) mustBe issues("Invalid patient ID")
      }
      f.resultReads mustBe 0
      audit.list mustBe empty
    }

    it must "require authentication, both permissions and session ownership and preserve unknown-session errors" in withLogs { (audit,_) =>
      val f = make()
      rejected(f.send(token = None),UNAUTHORIZED)
      for (permission <- Seq(s"${uc}_patient_directory_read",s"${uc}_patient_record_read")) {
        rejected(f.send(token = Some(s"Bearer all-but:$permission")),FORBIDDEN)
      }
      rejected(f.send(token = Some("Bearer all as:other-user")),FORBIDDEN)
      val missing = f.send(requestPath = "/queries/unknown/patient-directory:lookup")
      rejected(missing,NOT_FOUND)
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
          Set("ts","user","useCase","action","query","outcome","resultCount","matchedBy","patientIds")
        Instant.parse((line \ "ts").as[String]).isAfter(Instant.now.minusSeconds(60)) mustBe true
        (line \ "user").as[String] mustBe "it-user"
        (line \ "useCase").as[String] mustBe uc.toUpperCase(java.util.Locale.ROOT)
        (line \ "action").as[String] mustBe "PATIENT_LOOKUP"
        (line \ "query").as[String] mustBe f.id.value
      }
      val hit = Json.parse(events.head.getFormattedMessage)
      (hit \ "outcome").as[String] mustBe "HIT"
      (hit \ "resultCount").as[Int] mustBe 1
      (hit \ "patientIds").as[Seq[String]] mustBe Seq(f.patientId)
      val miss = Json.parse(events.last.getFormattedMessage)
      (miss \ "outcome").as[String] mustBe "NO_HIT"
      (miss \ "resultCount").as[Int] mustBe 0
      (miss \ "patientIds").as[Seq[String]] mustBe empty
    }

    it must "keep unconfirmed input out of every logger on successful and rejected requests" in withLogs { (audit,all) =>
      val f = make()
      val sentinel = "ZZ-SENTINEL-4711"
      status(f.send(Json.obj("id" -> sentinel).toString)) mustBe OK
      rejected(f.send(s"{\"id\":\"$sentinel"),BAD_REQUEST)
      rejected(f.send(Json.obj("id" -> (sentinel * 20)).toString),BAD_REQUEST)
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
      f.router.routes.isDefinedAt(FakeRequest(POST,f.path.replace("patient-directory","patient-matches"))) mustBe false
      status(f.send()) mustBe OK
      f.resultReads mustBe 1
    }

    it must "restrict exact lookups to full case-sensitive identifiers and log misses" in withLogs { (audit,_) =>
      val f = make()
      for (id <- Seq(f.patientId,f.patientId.toLowerCase(java.util.Locale.ROOT),f.patientId.take(8))) {
        val response = f.send(Json.obj("id" -> id,"exact" -> true).toString)
        status(response) mustBe OK
        val expected = if (id == f.patientId) Seq(id) else Seq.empty
        (contentAsJson(response) \ "entries").as[Seq[JsValue]].map(v => (v \ "id").as[String]) mustBe expected
        val line = Json.parse(audit.list.asScala.last.getFormattedMessage)
        (line \ "patientIds").as[Seq[String]] mustBe expected
        (line \ "outcome").as[String] mustBe (if (expected.isEmpty) "NO_HIT" else "HIT")
      }
      audit.list.size mustBe 3
      rejected(f.send(Json.obj("id" -> f.patientId,"exact" -> "true").toString),BAD_REQUEST)
      audit.list.size mustBe 3
    }

    it must "find short full pseudonyms and order both spellings of a case pair" in {
      val f = make()
      for (id <- Seq("ab123","AB1234","aB12345")) {
        (contentAsJson(f.send(Json.obj("id" -> id).toString)) \ "size").as[Int] mustBe 1
      }
      (contentAsJson(f.send(Json.obj("id" -> "Ab12").toString)) \ "size").as[Int] mustBe 0
      for (id <- Seq("CasePair-AbC","casepair-abc")) {
        val json = contentAsJson(f.send(Json.obj("id" -> id).toString))
        (json \ "size").as[Int] mustBe 2
        (json \ "entries").as[Seq[JsValue]].map(v => (v \ "id").as[String]) mustBe
          Seq(id,if (id == "CasePair-AbC") "casepair-abc" else "CasePair-AbC")
      }
    }

    it must "cap a prefix response at ten while counting and logging every match in stable order" in withLogs { (audit,_) =>
      val f = make()
      val expected = (0 until 10).map(n => f"SharedStart-$n%02d")
      for (suffix <- Seq("","?sort=-id&offset=8&limit=1","?sort=bad&offset=-1&limit=0") ++ Seq.fill(10)("")) {
        val response = f.send(Json.obj("id" -> "sHaReDsTaRt-").toString,requestPath = f.path + suffix)
        status(response) mustBe OK
        val json = contentAsJson(response)
        (json \ "size").as[Int] mustBe 14
        (json \ "limit").as[Int] mustBe 10
        (json \ "offset").toOption mustBe None
        (json \ "entries").as[Seq[JsValue]].map(v => (v \ "id").as[String]) mustBe expected
        (json \ "_links").as[play.api.libs.json.JsObject].keys mustBe Set("query")
        val line = Json.parse(audit.list.asScala.last.getFormattedMessage)
        (line \ "resultCount").as[Int] mustBe 14
        (line \ "patientIds").as[Seq[String]] mustBe expected
        (line \ "patientId").toOption mustBe None
      }
      audit.list.size mustBe 13
    }

    it must "match short codes case-insensitively with O/I/L folding, after identifiers, never when exact" in withLogs { (audit,_) =>
      val f = make()
      val local = f.records.filter(_.patient.managingSite.exists(_.code == Site.local.code)).map(_.patient.id.value)
      val code = PatientDirectory.shortId(f.patientId)
      val expected = local.filter(id => PatientDirectory.shortId(id) == code).sorted
      val typed = code.toLowerCase(java.util.Locale.ROOT).replace('0','o').replace('1','l')
      for (input <- Seq(code,typed)) {
        val json = contentAsJson(f.send(Json.obj("id" -> input).toString))
        (json \ "entries").as[Seq[JsValue]].map(v => (v \ "id").as[String]) mustBe expected
        (json \ "entries").as[Seq[JsValue]].map(v => (v \ "shortId").as[String]).toSet mustBe Set(code)
      }
      val exact = contentAsJson(f.send(Json.obj("id" -> code,"exact" -> true).toString))
      (exact \ "entries").as[Seq[JsValue]] mustBe empty
      val events = audit.list.asScala.toSeq.map(e => Json.parse(e.getFormattedMessage))
      (events.head \ "matchedBy").as[Seq[String]] mustBe Seq("shortId")
      (events.last \ "matchedBy").as[Seq[String]] mustBe empty
    }

    it must "rank full matches before prefixes even when a prefix sorts earlier" in {
      val f = make()
      for (id <- Seq("grouporder-a","Grouporder-A")) {
        val response = f.send(Json.obj("id" -> id).toString)
        status(response) mustBe OK
        val json = contentAsJson(response)
        (json \ "size").as[Int] mustBe 2
        (json \ "entries").as[Seq[JsValue]].map(v => (v \ "id").as[String]) mustBe
          Seq("Grouporder-A","GROUPORDER-AB")
      }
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
        rejected(response,BAD_REQUEST)
        contentAsJson(response) mustBe issues("Not a local query without criteria")
      }
      f.resultReads mustBe 0
      audit.list mustBe empty
    }
  }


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

class PatientLookupSpec extends PatientDirectoryFixture
{
  checks("mtb",() => mtb(),"RD-Case-AbC")
  checks("rd",() => rd(),"MTB-Case-AbC")
}

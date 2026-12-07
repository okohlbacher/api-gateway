package de.dnpm.dip.rest.api

import play.api.libs.json.{JsValue, Json}
import play.api.test.Helpers._
import de.dnpm.dip.model.Site
import de.dnpm.dip.service.query.{Query, UseCaseConfig}
import de.dnpm.dip.coding.Coding

class PatientDirectorySpec extends PatientDirectoryFixture
{
  private def checks[U <: UseCaseConfig](uc: String, make: () => Fixture[U],
                                        diagnosis: U#PatientRecord => Coding[Any]): Unit = {
    s"$uc patient directory" must "sort and page local typed rows with stable ties, totals and navigation" in {
      val f = make()
      val local = f.records.filter(_.patient.managingSite.exists(_.code == Site.local.code))
      for (sort <- PatientDirectory.sortKeys) {
        val descending = sort.startsWith("-")
        def compare[A: Ordering](a: A, b: A): Int =
          if (descending) Ordering[A].compare(b,a) else Ordering[A].compare(a,b)
        val expected = local.sortWith { (a,b) =>
          val result = sort.stripPrefix("-") match {
            case "id" => compare(a.patient.id.value,b.patient.id.value)
            case "age" => compare(a.patient.age.value,b.patient.age.value)
            case "mainDiagnosis" => compare(diagnosis(a).code.value,diagnosis(b).code.value)
            case "lastBoardDecision" =>
              (a.getCarePlans.map(_.issuedOn).maxOption,b.getCarePlans.map(_.issuedOn).maxOption) match {
                case (Some(x),Some(y)) => compare(x,y)
                case (None,Some(_)) => 1
                case (Some(_),None) => -1
                case _ => 0
              }
          }
          if (result == 0) a.patient.id.value < b.patient.id.value else result < 0
        }.map(_.patient.id.value)
        val actual = (0 until local.size by 3).flatMap { offset =>
          val response = f.list(s"?offset=$offset&limit=3&sort=$sort")
          status(response) mustBe OK
          header(CACHE_CONTROL,response) mustBe Some("no-store")
          val json = contentAsJson(response)
          (json \ "size").as[Int] mustBe local.size
          (json \ "offset").as[Int] mustBe offset
          (json \ "limit").as[Int] mustBe 3
          val entries = (json \ "entries").as[Seq[JsValue]]
          val ids = entries.map(v => (v \ "id").as[String])
          ids mustBe expected.slice(offset,offset + 3)
          ids must not contain "remote-case"
          ids must not contain "no-site-case"
          for (entry <- entries) {
            val rec = local.find(_.patient.id.value == (entry \ "id").as[String]).get
            (entry \ "mainDiagnosis").get mustBe Json.toJson(diagnosis(rec))
            (entry \ "lastBoardDecision").asOpt[String] mustBe rec.getCarePlans.map(_.issuedOn).maxOption.map(_.toString)
            (entry \ "_links" \ "patient-record").as[String] mustBe
              s"/$uc/queries/${f.id.value}/patient-record/${play.utils.UriEncoding.encodePathSegment(rec.patient.id.value,"UTF-8")}"
            entry.as[play.api.libs.json.JsObject].keys mustBe
              (Set("id","managingSite","gender","age","vitalStatus","mainDiagnosis","_links") ++
                Option.when(rec.getCarePlans.nonEmpty)("lastBoardDecision"))
          }
          val links = (json \ "_links").as[Map[String,String]]
          links.get("prev") mustBe Option.when(offset > 0)(
            s"/$uc/queries/${f.id.value}/patient-directory?offset=${(offset - 3).max(0)}&limit=3&sort=$sort")
          links.get("next") mustBe Option.when(offset + 3 < local.size)(
            s"/$uc/queries/${f.id.value}/patient-directory?offset=${offset + 3}&limit=3&sort=$sort")
          ids
        }
        actual mustBe expected
        actual.distinct.size mustBe local.size
        val beyond = contentAsJson(f.list(s"?offset=2147483647&limit=100&sort=$sort"))
        (beyond \ "entries").as[Seq[JsValue]] mustBe empty
        (beyond \ "size").as[Int] mustBe local.size
        (beyond \ "_links" \ "next").toOption mustBe None
      }
      val defaults = contentAsJson(f.list())
      (defaults \ "offset").as[Int] mustBe 0
      (defaults \ "limit").as[Int] mustBe 50
      (defaults \ "entries").as[Seq[JsValue]].map(v => (v \ "id").as[String]) mustBe local.map(_.patient.id.value).sorted
    }

    it must "reject invalid paging and sort values without access events or result reads" in withLogs { (audit,_) =>
      val f = make()
      for (query <- Seq("offset=-1","offset=abc","offset=2147483648","offset=1.5",
                        "limit=0","limit=101","limit=abc","limit=2147483648",
                        "sort=abc","sort=age.value","sort=-age.value","sort=id,age","sort=")) {
        val response = f.list("?" + query)
        rejected(response,BAD_REQUEST)
        contentAsJson(response) mustBe issues("Invalid offset, limit or sort")
      }
      f.resultReads mustBe 0
      audit.list mustBe empty
    }

    it must "require authentication, both permissions, ownership and a local session without criteria" in withLogs { (audit,_) =>
      val f = make()
      rejected(f.list(token = None),UNAUTHORIZED)
      for (permission <- Seq(s"${uc}_patient_directory_read",s"${uc}_patient_record_read")) {
        rejected(f.list(token = Some(s"Bearer all-but:$permission")),FORBIDDEN)
      }
      rejected(f.list(token = Some("Bearer all as:other-user")),FORBIDDEN)
      val missing = f.list(requestPath = "/queries/unknown/patient-directory")
      rejected(missing,NOT_FOUND)
      contentAsJson(missing) mustBe issues("Invalid Query ID, your query session probably timed out")
      val original = f.session.get
      for (query <- Seq(original.copy(mode = Coding(Query.Mode.Federated)),
                        original.copy(criteria = Some(Json.parse("{}").as[U#Criteria](f.criteriaReads))))) {
        f.session = Some(query)
        val response = f.list()
        rejected(response,BAD_REQUEST)
        contentAsJson(response) mustBe issues("Not a local query without criteria")
      }
      f.resultReads mustBe 0
      audit.list mustBe empty
    }

    it must "wrap only the requested page of directory rows" in {
      val f = make()
      f.records.count(_.patient.managingSite.exists(_.code == Site.local.code)) must be > 3
      f.wrapped = 0
      val response = f.list("?limit=3")
      status(response) mustBe OK
      (contentAsJson(response) \ "entries").as[Seq[JsValue]].size mustBe 3
      f.wrapped must be > 0
      f.wrapped must be <= 3
    }
  }

  checks[de.dnpm.dip.mtb.query.api.MTBConfig]("mtb",() => mtb(),MTBController.directoryDiagnosis _)
  checks[de.dnpm.dip.rd.query.api.RDConfig]("rd",() => rd(),RDController.directoryDiagnosis _)

  "MTB directory diagnosis" must "use the latest type, first main and first diagnosis fallback" in {
    import cats.data.NonEmptyList
    import java.time.LocalDate
    import de.dnpm.dip.model.History
    import de.dnpm.dip.mtb.model.MTBDiagnosis
    import de.dnpm.dip.coding.icd.ICD10GM
    val record = mtb().records.head
    val template = record.diagnoses.head
    val date = LocalDate.of(2026,1,1)
    val secondary = template.copy(code = Coding[ICD10GM]("C01"),
      `type` = History(MTBDiagnosis.Type(Coding(MTBDiagnosis.Type.Main),date),
        MTBDiagnosis.Type(Coding(MTBDiagnosis.Type.Secondary),date.plusDays(1))))
    val main = template.copy(code = Coding[ICD10GM]("C02"),
      `type` = History(MTBDiagnosis.Type(Coding(MTBDiagnosis.Type.Main),date.plusDays(1)),
        MTBDiagnosis.Type(Coding(MTBDiagnosis.Type.Secondary),date)))
    val otherMain = main.copy(code = Coding[ICD10GM]("C03"))
    MTBController.directoryDiagnosis(record.copy(diagnoses = NonEmptyList.of(secondary,main))) mustBe main.code
    MTBController.directoryDiagnosis(record.copy(diagnoses = NonEmptyList.of(secondary))) mustBe secondary.code
    MTBController.directoryDiagnosis(record.copy(diagnoses = NonEmptyList.of(secondary,main,otherMain))) mustBe main.code
    MTBController.directoryDiagnosis(record.copy(diagnoses = NonEmptyList.of(otherMain,main))) mustBe otherMain.code
  }

  "RD directory diagnosis" must "prefer verification status, then date, then record order and preferred code system" in {
    import cats.data.NonEmptyList
    import java.time.LocalDate
    import de.dnpm.dip.rd.model.{AlphaIDSE, Orphanet, RDDiagnosis}
    import de.dnpm.dip.coding.icd.ICD10GM
    import RDDiagnosis.VerificationStatus._
    val record = rd().records.head
    val template = record.diagnoses.head
    val orpha = Coding[Orphanet]("ORPHA:558").asInstanceOf[Coding[RDDiagnosis.Systems]]
    val icd = Coding[ICD10GM]("Q01").asInstanceOf[Coding[RDDiagnosis.Systems]]
    val alpha = Coding[AlphaIDSE]("I123").asInstanceOf[Coding[RDDiagnosis.Systems]]
    val confirmed = template.copy(verificationStatus = Coding(Confirmed),recordedOn = LocalDate.of(2025,1,1),
      codes = NonEmptyList.of(alpha,icd,orpha))
    val later = confirmed.copy(recordedOn = confirmed.recordedOn.plusDays(1),codes = NonEmptyList.of(alpha,icd))
    val alphaOnly = later.copy(codes = NonEmptyList.of(alpha))
    for (status <- Seq(Unconfirmed,Provisional,Partial)) {
      val weaker = later.copy(verificationStatus = Coding(status))
      RDController.directoryDiagnosis(record.copy(diagnoses = NonEmptyList.of(weaker,confirmed))) mustBe orpha
    }
    for ((stronger,weaker) <- Seq(Partial -> Provisional,Provisional -> Unconfirmed)) {
      val best = confirmed.copy(verificationStatus = Coding(stronger))
      val other = later.copy(verificationStatus = Coding(weaker))
      RDController.directoryDiagnosis(record.copy(diagnoses = NonEmptyList.of(other,best))) mustBe orpha
    }
    RDController.directoryDiagnosis(record.copy(diagnoses = NonEmptyList.of(confirmed,later))) mustBe icd
    RDController.directoryDiagnosis(record.copy(diagnoses = NonEmptyList.of(later,alphaOnly))) mustBe icd
    RDController.directoryDiagnosis(record.copy(diagnoses = NonEmptyList.of(alphaOnly,later))) mustBe alpha
    RDController.directoryDiagnosis(record.copy(diagnoses = NonEmptyList.of(alphaOnly))) mustBe alpha
  }
}

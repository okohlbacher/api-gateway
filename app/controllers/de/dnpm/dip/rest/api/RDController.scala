package de.dnpm.dip.rest.api



import javax.inject.Inject
import scala.concurrent.ExecutionContext
import play.api.mvc.{
  Action,
  AnyContent,
  RequestHeader,
  ControllerComponents
}
import play.api.libs.json.Json
import play.api.cache.{
  Cached,
  AsyncCacheApi => Cache
}
import de.dnpm.dip.rest.util._
import de.dnpm.dip.util.Completer
import de.dnpm.dip.service.query.Query
import de.dnpm.dip.service.mvh.Report
import de.dnpm.dip.coding.Coding 
import de.dnpm.dip.model.Patient
import de.dnpm.dip.rd.model.{
  HPO,
  RDDiagnosis,
  RDPatientRecord,
  Completers
}
import de.dnpm.dip.rd.validation.api.{
  RDValidationPermissions,
  RDValidationService
}
import de.dnpm.dip.rd.query.api.{
  RDConfig,
  RDFilters,
  HPOFilter,
  DiagnosisFilter,
  RDQueryPermissions,
  RDPatientDirectoryPermissions,
  RDQueryService
}
import de.dnpm.dip.rd.mvh.api.RDMVHService
import de.dnpm.dip.auth.api.UserPermissions



class RDController @Inject()(
  override val cache: Cache,
  override val cached: Cached,
  override val controllerComponents: ControllerComponents,
)(
  implicit ec: ExecutionContext,
)
extends UseCaseController[RDConfig](UseCasePrefix.RD)
with ValidationAuthorizations[UserPermissions]
with QueryAuthorizations[UserPermissions]
with RDJsonSchemata
with RDHypermedia
{

  import scala.util.chaining._
  import Json.toJson
  import de.dnpm.dip.rest.util.AuthorizationConversions._


  override implicit val completer: Completer[RDPatientRecord] =
    Completers.rdPatientRecordCompleter

  override implicit val patientSetter: (RDPatientRecord,Patient) => RDPatientRecord =
    (record,patient) => record.copy(patient = patient)

  override protected val mainDiagnosis = RDController.directoryDiagnosis _

  override protected val solved: RDPatientRecord => Option[Boolean] = record => Some(RDController.solved(record))

  override val validationService: RDValidationService =
    RDValidationService.getInstance.get

  override val queryService: RDQueryService =
    RDQueryService.getInstance.get

  override val mvhService: RDMVHService =
    RDMVHService.getInstance.get


  override val SubmitQuery =
    RDQueryPermissions.SubmitQuery

  override val ReadQueryResult =
    RDQueryPermissions.ReadResultSummary

  override val ReadPatientRecord =
    RDQueryPermissions.ReadPatientRecord

  override val ReadPatientDirectory =
    RDPatientDirectoryPermissions.Read

  override val ReadValidationInfos =
    RDValidationPermissions.ReadValidationInfos

  override val ReadValidationReport =
    RDValidationPermissions.ReadValidationReport

  override val ReadInvalidPatientRecord =
    RDValidationPermissions.ReadInvalidPatientRecord


  import CodingExtractors._


  private val HPOCodings =
    Extractor.csvSet[Coding[HPO]]

  private val Category =
    Extractor.csvSet[Coding[RDDiagnosis.Systems]]


  override def FilterFrom(
    req: RequestHeader,
  ): RDFilters = 
    RDFilters(
      PatientFilterFrom(req),
      HPOFilter(
        req.queryString.get("hpo[value]").flatMap(_.headOption) collect {
          case HPOCodings(codings) if codings.nonEmpty => codings
        }
      ),
      DiagnosisFilter(
        req.queryString.get("diagnosis[category]").flatMap(_.headOption) collect {
          case Category(codings) if codings.nonEmpty => codings
        }
      )
    )
 

  import RDFilters._  // For Json Writes of MTBFilter components

  override val filterComponent = {
    case "patient"   => (_.patient.pipe(toJson(_)))
    case "diagnosis" => (_.diagnosis.pipe(toJson(_)))
    case "hpo"       => (_.hpo.pipe(toJson(_)))
  }

 
  //TODO: Caching
  def diagnostics(id: Query.Id): Action[AnyContent] =
    AuthorizedAction(OwnershipOf(id)).async { 
      implicit req =>

        queryService.resultSet(id)
          .map(_.map(_.diagnostics(FilterFrom(req))))
          .map(JsonResult(_,s"Invalid Query ID ${id.value}"))
    }


  override def mvhReport(criteria: Report.Criteria) =
    Action.async { 
      mvhService.report(criteria)
        .map(toJson(_))
        .map(Ok(_))
    }

}

object RDController
{
  // Solved: at least one diagnosis is confirmed (partial, provisional and unconfirmed count as unsolved).
  private[api] def solved(record: RDPatientRecord): Boolean =
    record.diagnoses.exists(_.verificationStatus.code.enumValue == RDDiagnosis.VerificationStatus.Confirmed)

  private[api] def directoryDiagnosis(record: RDPatientRecord): Coding[Any] = {
    import RDDiagnosis.VerificationStatus._
    val ranks = Map(Confirmed -> 3,Partial -> 2,Provisional -> 1,Unconfirmed -> 0)
    val diagnosis = record.diagnoses.toList.maxBy(d => (ranks(d.verificationStatus.code.enumValue),d.recordedOn))
    val systems = Seq(
      Coding.System[de.dnpm.dip.rd.model.Orphanet].uri,
      Coding.System[de.dnpm.dip.coding.icd.ICD10GM].uri,
      Coding.System[de.dnpm.dip.rd.model.AlphaIDSE].uri
    )
    diagnosis.codes.toList.minBy(code => systems.indexOf(code.system))
  }
}

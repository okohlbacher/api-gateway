package de.dnpm.dip.rest.api

import java.time.LocalDate
import de.dnpm.dip.coding.Coding
import de.dnpm.dip.model.{Age, Gender, Id, Patient, Site, VitalStatus}
import play.api.libs.json.{Json, OWrites}
import play.api.mvc.RequestHeader

final case class PatientDirectoryEntry(
  id: Id[Patient],
  managingSite: Option[Coding[Site]],
  gender: Coding[Gender.Value],
  age: Age,
  vitalStatus: Coding[VitalStatus.Value],
  mainDiagnosis: Coding[Any],
  lastBoardDecision: Option[LocalDate]
)

object PatientDirectoryEntry
{
  implicit val writes: OWrites[PatientDirectoryEntry] = Json.writes[PatientDirectoryEntry]
}

object PatientDirectory
{
  val sortKeys: Set[String] = Set("id","age","mainDiagnosis","lastBoardDecision")
    .flatMap(key => Set(key,s"-$key"))

  final case class Parameters(offset: Int, limit: Int, sort: String)

  def parameters(req: RequestHeader): Option[Parameters] = {
    def integer(key: String, default: Int): Option[Int] =
      req.getQueryString(key).fold(Option(default))(_.toIntOption)
    for {
      offset <- integer("offset",0).filter(_ >= 0)
      limit <- integer("limit",50).filter(n => n >= 1 && n <= 100)
      sort = req.getQueryString("sort").getOrElse("id")
      if sortKeys(sort)
    } yield Parameters(offset,limit,sort)
  }

  def ordering(sort: String): Ordering[PatientDirectoryEntry] = new Ordering[PatientDirectoryEntry] {
    private def optional[A: Ordering](left: Option[A], right: Option[A]): Int =
      (left,right) match {
        case (Some(l),Some(r)) =>
          if (sort.startsWith("-")) Ordering[A].compare(r,l) else Ordering[A].compare(l,r)
        case (None,Some(_)) => 1
        case (Some(_),None) => -1
        case _ => 0
      }

    def compare(left: PatientDirectoryEntry, right: PatientDirectoryEntry): Int = {
      val value = sort.stripPrefix("-") match {
        case "id" => optional(Some(left.id.value),Some(right.id.value))
        case "age" => optional(Some(left.age.value),Some(right.age.value))
        case "mainDiagnosis" => optional(Option(left.mainDiagnosis.code.value),Option(right.mainDiagnosis.code.value))
        case "lastBoardDecision" => optional(left.lastBoardDecision,right.lastBoardDecision)
      }
      if (value != 0) value else left.id.value.compareTo(right.id.value)
    }
  }
}

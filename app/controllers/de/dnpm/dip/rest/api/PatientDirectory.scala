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
  lastBoardDecision: Option[LocalDate],
  shortId: String,
  shortIdShared: Boolean,
  solved: Option[Boolean]
)

object PatientDirectoryEntry
{
  implicit val writes: OWrites[PatientDirectoryEntry] = Json.writes[PatientDirectoryEntry]
}

object PatientDirectory
{
  val sortKeys: Set[String] = Set("id","age","mainDiagnosis","lastBoardDecision")
    .flatMap(key => Set(key,s"-$key"))

  final case class Parameters(offset: Int, limit: Int, sort: String, since: Option[LocalDate], unsolved: Boolean)
  {
    def keep(entry: PatientDirectoryEntry): Boolean =
      since.forall(date => entry.lastBoardDecision.exists(!_.isBefore(date))) &&
        !(unsolved && entry.solved.contains(true))

    // Filter parameters for the prev/next links, in a fixed order.
    def filterQuery: String =
      since.fold("")(date => s"&since=$date") + (if (unsolved) "&unsolved=true" else "")
  }

  def parameters(req: RequestHeader): Option[Parameters] = {
    def integer(key: String, default: Int): Option[Int] =
      req.getQueryString(key).fold(Option(default))(_.toIntOption)
    for {
      offset <- integer("offset",0).filter(_ >= 0)
      limit <- integer("limit",50).filter(n => n >= 1 && n <= 100)
      sort = req.getQueryString("sort").getOrElse("id")
      if sortKeys(sort)
      since <- req.getQueryString("since") match {
        case None => Some(None)
        case Some(value) =>
          scala.util.Try(LocalDate.parse(value)).toOption.filter(_ => value.length == 10).map(Some(_))
      }
      unsolved <- req.getQueryString("unsolved") match {
        case None | Some("false") => Some(false)
        case Some("true") => Some(true)
        case _ => None
      }
    } yield Parameters(offset,limit,sort,since,unsolved)
  }

  // Crockford base32: no I, L, O, U.
  private val alphabet = "0123456789ABCDEFGHJKMNPQRSTVWXYZ"

  // Short code of a pseudonym: FNV-1a (32 bit) over the UTF-8 bytes of the lower-cased pseudonym,
  // folded to 30 bits, written as 6 base32 characters. Not unique (about n^2/2^31 colliding pairs at n patients).
  def shortId(id: String): String = {
    var hash = 0x811c9dc5
    for (byte <- id.toLowerCase(java.util.Locale.ROOT).getBytes(java.nio.charset.StandardCharsets.UTF_8)) {
      hash = (hash ^ (byte & 0xff)) * 0x01000193
    }
    val bits = (hash ^ (hash >>> 30)) & 0x3fffffff
    (25 to 0 by -5).map(shift => alphabet((bits >>> shift) & 31)).mkString
  }

  // A typed short code in canonical form (upper case, O -> 0, I/L -> 1), or None if it cannot be one.
  def shortIdInput(input: String): Option[String] =
    Some(input.toUpperCase(java.util.Locale.ROOT).map {
      case 'O' => '0'
      case 'I' | 'L' => '1'
      case c => c
    }).filter(code => code.length == 6 && code.forall(alphabet.contains(_)))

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

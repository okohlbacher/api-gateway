package de.dnpm.dip.rest.api


import scala.annotation.unused
import scala.concurrent.{
  ExecutionContext,
  Future
}
import de.dnpm.dip.auth.api.{
  UserAuthenticationService,
  UserPermissions
}
import de.dnpm.dip.service.auth.PermissionEnumeration
import play.api.mvc.{
  RequestHeader,
  Result,
  Results
}

object TestSimilarityPermissions extends PermissionEnumeration
{
  val Search = Value("test_similarity_search")
  override val display: Value => String = _ => "Similarity search"
  override val description: Value => String = _ => "Test similarity search permission"
}


object StubAuthService extends UserAuthenticationService
{
  val permissions: Set[String] = Set(
    "test_similarity_search","test_unrelated",
    "mtb_patient_directory_read","mtb_patient_record_read",
    "rd_patient_directory_read","rd_patient_record_read"
  )

  override def authenticate(req: RequestHeader)(
    implicit @unused ec: ExecutionContext
  ): Future[Either[Result,UserPermissions]] = {
    val result = req.headers.get("Authorization")
      .map(_.trim)
      .map { header =>
        val parts = header.split(" as:",2)
        val id = parts.lift(1).getOrElse("it-user")
        parts(0) match {
          case "Bearer all" if id.nonEmpty => Right(user(id,permissions))
          case token if token.startsWith("Bearer all-but:") && id.nonEmpty =>
            Right(user(id,permissions - token.stripPrefix("Bearer all-but:").trim))
          case _ => Left(Results.Unauthorized)
        }
      }
      .getOrElse(Left(Results.Unauthorized))
    Future.successful(result)
  }

  private def user(id: String,permissions: Set[String]): UserPermissions =
    UserPermissions(id,"it_user",None,None,permissions)

  override def setupPermissionModel(
    implicit @unused ec: ExecutionContext
  ): Future[Boolean] =
    Future.successful(true)
}

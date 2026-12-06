package de.dnpm.dip.rest.api


import javax.inject.Inject
import scala.concurrent.ExecutionContext
import play.api.mvc.ControllerComponents
import de.dnpm.dip.rd.query.api.{
  RDSimilarityPermissions,
  RDSimilarityService
}
import de.dnpm.dip.rest.util.AuthorizationConversions._

class RDSimilarityController @Inject()(
  override val controllerComponents: ControllerComponents
)(
  implicit ec: ExecutionContext
)
extends SimilarityController(
  UseCasePrefix.RD,
  RDSimilarityService.getInstance,
  RDSimilarityPermissions.Search
)

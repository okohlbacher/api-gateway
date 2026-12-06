package de.dnpm.dip.rest.api


import javax.inject.Inject
import scala.concurrent.ExecutionContext
import play.api.mvc.ControllerComponents
import de.dnpm.dip.mtb.query.api.{
  MTBSimilarityPermissions,
  MTBSimilarityService
}
import de.dnpm.dip.rest.util.AuthorizationConversions._

class MTBSimilarityController @Inject()(
  override val controllerComponents: ControllerComponents
)(
  implicit ec: ExecutionContext
)
extends SimilarityController(
  UseCasePrefix.MTB,
  MTBSimilarityService.getInstance,
  MTBSimilarityPermissions.Search
)

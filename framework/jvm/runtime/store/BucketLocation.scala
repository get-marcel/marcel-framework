package marcel.runtime.store

/** Where a bucket keeps its objects, by what that means for machines in different regions. Only
  * Tigris has `Global` and `DualRegion`, where a read from another region can return an older
  * version of an object.
  */
enum BucketLocation:
  case Global

  case DualRegion(regions: String)

  case StronglyConsistent

object BucketLocation:
  /** Reads the `LocationConstraint` that `GetBucketLocation` answers, empty in `us-east-1`. */
  def parse(constraint: String): BucketLocation =
    constraint.trim match
      case "global" => Global
      case regions if regions.contains(',') => DualRegion(regions)
      case _ => StronglyConsistent

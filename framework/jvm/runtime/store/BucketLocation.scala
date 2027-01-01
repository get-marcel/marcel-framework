package marcel.runtime.store

/** What the location of a bucket means for machines in different regions. */
enum BucketLocation:
  /** A read from any region returns the last write. */
  case StronglyConsistent

  /** A read from another region can return an older version of an object. */
  case EventuallyConsistentAcrossRegions(location: String)

object BucketLocation:
  /** Reads the `LocationConstraint` that `GetBucketLocation` answers, empty in `us-east-1`. Only
    * Tigris answers `global`, or the regions of a dual-region bucket, such as `iad,sjc`. Any other
    * answer names a place whose reads are strongly consistent.
    */
  def parse(constraint: String): BucketLocation =
    constraint.trim match
      case location if location == "global" || location.contains(',') =>
        EventuallyConsistentAcrossRegions(location)
      case _ => StronglyConsistent

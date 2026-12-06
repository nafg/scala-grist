package grist

/** A record to add or update, identified by the values of some of its columns rather than by id.
  *
  * Columns that encode to null (such as `None` fields of a generated case class) are omitted from both parts, so
  * `require` matches only on the columns it sets, and `fields` sets only the columns it sets.
  *
  * @param require
  *   the column values a record must have to be updated; a record added because none matches gets these values too
  * @param fields
  *   the column values to set; when a column is in both, this value wins
  */
case class RecordWithRequire[A](require: A, fields: A)

object RecordWithRequire {

  /** Which records to update when several match `require` */
  sealed abstract class OnMany(val value: String)
  object OnMany {

    /** Update only the first matching record */
    case object First extends OnMany("first")

    /** Update every matching record */
    case object All extends OnMany("all")

    /** Update no record */
    case object None extends OnMany("none")
  }
}

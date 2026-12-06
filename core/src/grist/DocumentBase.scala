package grist

import io.circe.Json
import zio.Task

trait DocumentBase {
  trait TableBase[A] {
    def getRecords(filter: Map[String, Set[Json]] = Map.empty): Task[List[Record[A]]]

    def getRecordsById(ids: Set[Reference[A]]): Task[List[Record[A]]]

    def getRecordById(id: Reference[A]): Task[A]

    def addRecords(records: Seq[A]): Task[List[Reference[A]]]

    def addRecordRaw(record: Map[String, Json]): Task[Int]

    /** For each record, updates the record whose columns match `require`, or adds one if none matches. Fails if a
      * `require` sets no columns.
      *
      * @param onMany
      *   which records to update when several match
      * @return
      *   for each given record, in the same order, the records it updated or added; empty when several matched and
      *   `onMany` is [[RecordWithRequire.OnMany.None]]
      */
    def addOrUpdateRecords(
      records: Seq[RecordWithRequire[A]],
      onMany: RecordWithRequire.OnMany = RecordWithRequire.OnMany.First
    ): Task[List[List[Reference[A]]]]

    /** Sets the fields of the records with the given ids. Columns whose fields encode to null are left unchanged.
      *
      * Records that set different columns are updated in separate requests, in no defined order, so if this fails, some
      * of the records may have been updated.
      */
    def updateRecords(records: Seq[Record[A]]): Task[Unit]

    def deleteRecords(ids: Set[Reference[A]]): Task[Unit]
  }
}

package com.matejkala.readbehind

class SourceMock[ID, R](data: Map[ID, R]) extends Source[ID, R]:
  var batchCallCount = 0
  var lastIdBatch: Set[ID] = Set.empty
  var idBatches: List[Set[ID]] = List.empty

  def fetchBatch(ids: Set[ID]): Map[ID, R] =
    batchCallCount += 1
    lastIdBatch = ids
    idBatches = ids :: idBatches
    data.filter((id, _) => ids.contains(id))

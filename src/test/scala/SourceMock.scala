package com.matejkala.readbehind

class SourceMock[K, V](data: Map[K, V]) extends IndexedSource[K, V]:
  var batchCallCount = 0
  var lastKeyBatch: Set[K] = Set.empty
  var keyBatches: List[Set[K]] = List.empty

  def indexedRecords(keys: Set[K]): Map[K, V] =
    batchCallCount += 1
    lastKeyBatch = keys
    keyBatches = keys :: keyBatches
    data.filter((key, _) => keys.contains(key))

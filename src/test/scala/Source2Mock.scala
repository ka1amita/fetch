package com.matejkala.readbehind

class Source2Mock[K1, K2, V](data1: Map[K1, V], data2: Map[K2, V]) extends Source2[K1, K2, V]:
  private val reverseK1: Map[V, K1] = data1.map { case (k, v) => v -> k }
  private val reverseK2: Map[V, K2] = data2.map { case (k, v) => v -> k }

  def key1(v: V): Option[K1] = reverseK1.get(v)

  def key2(v: V): Option[K2] = reverseK2.get(v)

  var batchCallCount = 0
  var lastKeys1: Set[K1] = Set.empty
  var lastKeys2: Set[K2] = Set.empty

  def records(keys1: Set[K1], keys2: Set[K2]): Iterable[V] =
    batchCallCount += 1
    lastKeys1 = keys1
    lastKeys2 = keys2
    (data1.collect { case (k, v) if keys1.contains(k) => v } ++
      data2.collect { case (k, v) if keys2.contains(k) => v }).toSet

package com.matejkala.readbehind

trait Source[K, V] extends IndexedSource[K, V]:
  def records(keys: Set[K]): Iterable[V]

  def key(v: V): Option[K]

  final override def indexedRecords(keys: Set[K]): Map[K, V] =
    records(keys).flatMap(r => key(r).map(_ -> r).toList).toMap

trait Source2[K1, K2, V] extends IndexedSource[OneOf2[K1, K2], V]:
  def records(keys1: Set[K1], keys2: Set[K2]): Iterable[V]

  def key1(v: V): Option[K1]

  def key2(v: V): Option[K2]

  final override def indexedRecords(ids: Set[OneOf2[K1, K2]]): Map[OneOf2[K1, K2], V] =
    val keys1 = ids.collect { case OneOf2.First(k) => k }
    val keys2 = ids.collect { case OneOf2.Second(k) => k }
    records(keys1, keys2).flatMap { r =>
      key1(r).map(OneOf2.First(_) -> r).toList ++
        key2(r).map(OneOf2.Second(_) -> r).toList
    }.toMap

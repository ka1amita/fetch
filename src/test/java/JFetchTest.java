package com.matejkala.readbehind;

import org.junit.Test;

import java.util.*;

import static org.junit.Assert.assertEquals;

public class JFetchTest {

    final Map<Long, User> users = Map.of(
            1L, new User(1, "Alice"),
            2L, new User(2, "Bob"),
            3L, new User(3, "Carol"),
            4L, new User(4, "Dave")
    );

    final Map<Long, Post> posts = Map.of(
            10L, new Post(10, 1L, "FP in Scala"),
            11L, new Post(11, 2L, "Effects")
    );

    // Mock 

    @Test
    public void pureReturnsValueWithoutTouchingDataSource() {
        var result = JFetch.Interpreter.run(new JFetch.Pure<>("hello"));
        assertEquals("hello", result);
    }

    // Fixtures 

    @Test
    public void singleFetchesOneEntityInOneBatchCall() {
        var src = new DataSourceMock<>(users);
        var result = JFetch.Interpreter.run(JFetch.single(1L, src));
        assertEquals(new User(1, "Alice"), result);
        assertEquals(1, src.callCount);
    }

    @Test
    public void mapTransformsResultWithoutExtraRound() {
        var src = new DataSourceMock<>(users);
        var result = JFetch.Interpreter.run(JFetch.single(2L, src).map(User::name));
        assertEquals("Bob", result);
        assertEquals(1, src.callCount);
    }

    // Pure 

    @Test
    public void map2BatchesTwoQueriesIntoOneCall() {
        var src = new DataSourceMock<>(users);
        var fetch = JFetch.map2(
                JFetch.single(1L, src).map(User::name),
                JFetch.single(2L, src).map(User::name),
                (a, b) -> a + " & " + b
        );
        var result = JFetch.Interpreter.run(fetch);
        assertEquals("Alice & Bob", result);
        assertEquals(1, src.callCount);
        assertEquals(Set.of(1L, 2L), src.lastIds);
    }

    // Single 

    @Test
    public void sequenceIssuesExactlyOneBatchCall() {
        var src = new DataSourceMock<>(users);
        var fetch = JFetch.sequence(List.of(
                JFetch.single(1L, src), JFetch.single(2L, src),
                JFetch.single(3L, src), JFetch.single(4L, src)
        ));
        var result = JFetch.Interpreter.run(fetch);
        assertEquals(List.of(
                new User(1, "Alice"), new User(2, "Bob"),
                new User(3, "Carol"), new User(4, "Dave")
        ), result);
        assertEquals(1, src.callCount);
    }

    @Test
    public void emptySequenceDoesntIssueAnyCall() {
        var src = new DataSourceMock<>(users);
        var fetch = JFetch.sequence(List.of());
        var result = JFetch.Interpreter.run(fetch);
        assertEquals(List.of(), result);
        assertEquals(0, src.callCount);
    }

    @Test
    public void sequencePreservesOriginalListOrder() {
        var src = new DataSourceMock<>(users);
        var ids = List.of(4L, 2L, 1L, 3L);
        var fetches = ids.stream().map(id -> JFetch.single(id, src)).toList();
        var result = JFetch.Interpreter.run(JFetch.sequence(fetches));
        assertEquals(ids, result.stream().map(User::id).toList());
    }

    // map2 / Zipped 

    @Test
    public void duplicateIdsDeduplicatedInBatch() {
        var src = new DataSourceMock<>(users);
        var fetch = JFetch.sequence(List.of(JFetch.single(1L, src), JFetch.single(1L, src)));
        var result = JFetch.Interpreter.run(fetch);
        assertEquals(Set.of(1L), src.lastIds);
        assertEquals(List.of(new User(1, "Alice"), new User(1, "Alice")), result);
    }

    // sequence 

    @Test
    public void flatMapRequiresTwoRoundsForSequentialDependency() {
        var src = new DataSourceMock<>(users);
        var fetch = JFetch.single(1L, src).flatMap(u -> JFetch.single(u.id() + 1, src));
        var result = JFetch.Interpreter.run(fetch);
        assertEquals(new User(2, "Bob"), result);
        assertEquals(2, src.callCount);
    }

    @Test
    public void chainedFlatMapsRequireOneRoundPerStep() {
        var src = new DataSourceMock<>(users);
        var fetch = JFetch.single(1L, src)
                .flatMap(u -> JFetch.single(u.id() + 1, src))
                .flatMap(u -> JFetch.single(u.id() + 1, src));
        var result = JFetch.Interpreter.run(fetch);
        assertEquals(new User(3, "Carol"), result);
        assertEquals(3, src.callCount);
    }

    @Test
    public void flatMapAfterPureDoesNotAddExtraRound() {
        var src = new DataSourceMock<>(users);
        var fetch = new JFetch.Pure<>(2L).flatMap(id -> JFetch.single(id, src));
        var result = JFetch.Interpreter.run(fetch);
        assertEquals(new User(2, "Bob"), result);
        assertEquals(1, src.callCount);
    }

    // flatMap 

    @Test
    public void independentFetchesOnEachFlatMapSideAreBatchedWithinTheirRound() {
        var src = new DataSourceMock<>(users);
        // Round 1: fetch users 1 and 2 together
        // Round 2: fetch users 3 and 4 together (ids derived from round-1 results)
        var fetch = JFetch.map2(
                JFetch.single(1L, src),
                JFetch.single(2L, src),
                (u1, u2) -> List.of(u1.id() + 2, u2.id() + 2)
        ).flatMap(ids -> JFetch.map2(
                JFetch.single(ids.get(0), src),
                JFetch.single(ids.get(1), src),
                List::of
        ));
        var result = JFetch.Interpreter.run(fetch);
        assertEquals(List.of(new User(3, "Carol"), new User(4, "Dave")), result);
        assertEquals(2, src.callCount);
    }

    @Test
    public void identicalIndependentFetchesAreNotFetchedAgain() {
        var src = new DataSourceMock<>(users);
        // Round 1: fetch users 1 and 2 together
        // Round 2: don't fetch users 1 and 2 again (ids identical to the round-1)
        var fetch = JFetch.map2(
                JFetch.single(1L, src),
                JFetch.single(2L, src),
                (u1, u2) -> List.of(u1.id(), u2.id())
        ).flatMap(ids -> JFetch.map2(
                JFetch.single(ids.get(0), src),
                JFetch.single(ids.get(1), src),
                List::of
        ));
        var result = JFetch.Interpreter.run(fetch);
        assertEquals(List.of(new User(1, "Alice"), new User(2, "Bob")), result);
        assertEquals(1, src.callCount);
        assertEquals(List.of(Set.of(1L, 2L)), src.idsHistory);
    }

    @Test
    public void partiallyIdenticalIndependentFetchesAreFetchedWithoutTheIdenticalPart() {
        var src = new DataSourceMock<>(users);
        // Round 1: fetch users 1 and 2 together
        // Round 2: don't fetch user 1 again but fetch user 3 (ids derived from round-1 results)
        var fetch = JFetch.map2(
                JFetch.single(1L, src),
                JFetch.single(2L, src),
                (u1, u2) -> List.of(u1.id() + 1, u2.id() + 1)
        ).flatMap(ids -> JFetch.map2(
                JFetch.single(ids.get(0), src),
                JFetch.single(ids.get(1), src),
                List::of
        ));
        var result = JFetch.Interpreter.run(fetch);
        assertEquals(List.of(new User(2, "Bob"), new User(3, "Carol")), result);
        assertEquals(2, src.callCount);
        assertEquals(List.of(Set.of(1L, 2L), Set.of(3L)), src.idsHistory);
    }

    @Test
    public void mixingTwoEntityTypesBatchesEachInOneRound() {
        var userSrc = new DataSourceMock<>(users);
        var postSrc = new DataSourceMock<>(posts);
        var fetch = JFetch.map2(
                JFetch.single(1L, userSrc),
                JFetch.single(10L, postSrc),
                (u, p) -> u.name() + " wrote '" + p.title() + "'"
        );
        var result = JFetch.Interpreter.run(fetch);
        assertEquals("Alice wrote 'FP in Scala'", result);
        assertEquals(1, userSrc.callCount);
        assertEquals(1, postSrc.callCount);
    }

    @Test
    public void sequenceOverMixedSourcesBatchesEachSourceIndependently() {
        var userSrc = new DataSourceMock<>(users);
        var postSrc = new DataSourceMock<>(posts);
        var fetch = JFetch.map2(
                JFetch.sequence(List.of(JFetch.single(1L, userSrc), JFetch.single(2L, userSrc))),
                JFetch.sequence(List.of(JFetch.single(10L, postSrc), JFetch.single(11L, postSrc))),
                (users, posts) -> Map.entry(users.stream().map(User::name).toList(), posts.stream().map(Post::title).toList())
        );
        var result = JFetch.Interpreter.run(fetch);
        assertEquals(List.of("Alice", "Bob"), result.getKey());
        assertEquals(List.of("FP in Scala", "Effects"), result.getValue());
        assertEquals(1, userSrc.callCount);
        assertEquals(1, postSrc.callCount);
    }

    @Test
    public void flatMapAcrossEntityTypesBatchesWithinEachRound() {
        var userSrc = new DataSourceMock<>(users);
        var postSrc = new DataSourceMock<>(posts);
        // 4 sequential steps → 4 rounds; each round touches exactly one source
        var fetch = JFetch.single(10L, postSrc) // round 1: posts
                .flatMap(p -> JFetch.single(1L, userSrc)) // round 2: users
                .flatMap(u -> JFetch.single(11L, postSrc)) // round 3: posts
                .flatMap(p -> JFetch.single(2L, userSrc)); // round 4: users
        var result = JFetch.Interpreter.run(fetch);
        assertEquals(new User(2, "Bob"), result);
        assertEquals(2, postSrc.callCount);
        assertEquals(2, userSrc.callCount);
    }

    record User(long id, String name) {
    }

    record Post(long id, long authorId, String title) {
    }

    static class DataSourceMock<ID, T> implements JFetch.DataSource<ID, T> {
        private final Map<ID, T> data;
        private final List<Set<ID>> idsHistory = new ArrayList<>();
        private int callCount = 0;
        private Set<ID> lastIds = null;

        DataSourceMock(Map<ID, T> data) {
            this.data = data;
        }

        @Override
        public Map<ID, T> fetch(Set<ID> ids) {
            callCount++;
            lastIds = Set.copyOf(ids);
            idsHistory.add(lastIds);
            var result = new HashMap<ID, T>();
            ids.stream().filter(data::containsKey).forEach(id -> result.put(id, data.get(id)));
            return result;
        }
    }
}

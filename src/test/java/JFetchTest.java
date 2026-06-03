package com.matejkala.readbehind;

import org.junit.Test;

import java.util.*;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertNull;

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

    @Test
    public void pureReturnsValueWithoutTouchingDataSource() {
        var result = JFetch.Interpreter.run(new JFetch.Pure<>("hello"));
        assertEquals("hello", result);
    }

    @Test
    public void singleFetchesOneEntityInOneBatchCall() {
        var src = new DataSourceMock<>(users);
        var result = JFetch.Interpreter.run(JFetch.single(1L, src));
        assertEquals(new User(1, "Alice"), result);
        assertEquals(1, src.callCount);
    }

    @Test
    public void givenRecordDoesntExistThenTheSingleFetchResultsInNullInOneBatchCall() {
        var src = new DataSourceMock<>(users);
        var result = JFetch.Interpreter.run(JFetch.single(-1L, src));
        assertNull(result);
        assertEquals(1, src.callCount);
    }

    @Test(expected = NullPointerException.class)
    public void givenRecordDoesntExistThenThrows() {
        var src = new DataSourceMock<>(users);
        var result = JFetch.Interpreter.run(JFetch.single(-1L, src).map(User::name));
        assertNull(result);
        assertEquals(1, src.callCount);
    }

    @Test
    public void givenRecordDoesntExistThenMapCoercesToNullResultWhenUsedWithOption() {
        var src = new DataSourceMock<>(users);
        var result = JFetch.Interpreter.run(JFetch.singleOption(-1L, src).map(optUser -> optUser.map(User::name)));
        assertEquals(Optional.empty(), result);
        assertEquals(1, src.callCount);
    }

    @Test
    public void mapTransformsResultWithoutExtraRound() {
        var src = new DataSourceMock<>(users);
        var result = JFetch.Interpreter.run(JFetch.single(2L, src).map(User::name));
        assertEquals("Bob", result);
        assertEquals(1, src.callCount);
    }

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

    @Test
    public void sequenceIssuesExactlyOneBatchCall() {
        var src = new DataSourceMock<>(users);
        var fetch = JFetch.sequence(List.of(
                JFetch.single(1L, src),
                JFetch.single(2L, src),
                JFetch.single(3L, src),
                JFetch.single(4L, src)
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

    @Test
    public void duplicateIdsDeduplicatedInBatch() {
        var src = new DataSourceMock<>(users);
        var fetch = JFetch.sequence(List.of(JFetch.single(1L, src), JFetch.single(1L, src)));
        var result = JFetch.Interpreter.run(fetch);
        assertEquals(Set.of(1L), src.lastIds);
        assertEquals(List.of(new User(1, "Alice"), new User(1, "Alice")), result);
    }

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

    @Test
    public void optionalSingleReturnsPresentWhenFound() {
        var src = new DataSourceMock<>(users);
        var result = JFetch.Interpreter.run(JFetch.singleOption(1L, src));
        assertEquals(Optional.of(new User(1, "Alice")), result);
        assertEquals(1, src.callCount);
    }

    @Test
    public void optionalSingleReturnsEmptyWhenNotFound() {
        var src = new DataSourceMock<>(users);
        var result = JFetch.Interpreter.run(JFetch.singleOption(-1L, src));
        assertEquals(Optional.empty(), result);
        assertEquals(1, src.callCount); // source is still called — it decides what's absent
    }

    @Test
    public void optionalSinglesAreBatchedTogetherInOneRound() {
        var src = new DataSourceMock<>(users);
        var fetch = JFetch.map2(
                JFetch.singleOption(1L, src),
                JFetch.singleOption(-1L, src),
                List::of
        );
        var result = JFetch.Interpreter.run(fetch);
        assertEquals(List.of(Optional.of(new User(1, "Alice")), Optional.empty()), result);
        assertEquals(1, src.callCount);
        assertEquals(Set.of(1L, -1L), src.lastIds);
    }

    @Test
    public void optionalWithPresentFetchRunsAndWrapsResult() {
        var src = new DataSourceMock<>(users);
        var result = JFetch.Interpreter.run(
                JFetch.sequence(Optional.of(JFetch.single(2L, src)))
        );
        assertEquals(Optional.of(new User(2, "Bob")), result);
        assertEquals(1, src.callCount);
    }

    @Test
    public void optionalWithEmptyDoesNotCallDataSource() {
        var src = new DataSourceMock<>(users);
        var result = JFetch.Interpreter.run(
                JFetch.sequence(Optional.empty())
        );
        assertEquals(Optional.empty(), result);
        assertEquals(0, src.callCount);
    }

    @Test
    public void flatMapFetchesAuthorWhenForeignKeyPresent() {
        var postSrc = new DataSourceMock<>(Map.of(
                10L, new PostOpt(10, Optional.of(1L), "FP in Scala")
        ));
        var userSrc = new DataSourceMock<>(users);

        var fetch = JFetch.single(10L, postSrc)
                .flatMap(post -> JFetch.sequence(
                        post.authorId().map(id -> JFetch.single(id, userSrc))
                ));
        var result = JFetch.Interpreter.run(fetch);

        assertEquals(Optional.of(new User(1, "Alice")), result);
        assertEquals(1, postSrc.callCount);
        assertEquals(1, userSrc.callCount);
    }

    @Test
    public void flatMapReturnsEmptyWhenForeignKeyAbsent() {
        var postSrc = new DataSourceMock<>(Map.of(
                12L, new PostOpt(12, Optional.empty(), "Anonymous")
        ));
        var userSrc = new DataSourceMock<>(users);

        var fetch = JFetch.single(12L, postSrc)
                .flatMap(post -> JFetch.sequence(
                        post.authorId().map(id -> JFetch.single(id, userSrc))
                ));
        var result = JFetch.Interpreter.run(fetch);

        assertEquals(Optional.empty(), result);
        assertEquals(1, postSrc.callCount);
        assertEquals(0, userSrc.callCount); // FK absent → second round never touches userSrc
    }

    @Test
    public void presentAndAbsentFksAreResolvedInSameRound() {
        // Round 1: both posts fetched together.
        // Round 2: only the post with authorId present produces a Single node;
        //         the other becomes Pure(empty). One user batch covers both continuations.
        var postSrc = new DataSourceMock<>(Map.of(
                10L, new PostOpt(10, Optional.of(1L), "FP in Scala"),
                12L, new PostOpt(12, Optional.empty(), "Anonymous")
        ));
        var userSrc = new DataSourceMock<>(users);

        var fetch = JFetch.map2(
                JFetch.single(10L, postSrc).flatMap(p ->
                        JFetch.sequence(p.authorId().map(id -> JFetch.single(id, userSrc)))),
                JFetch.single(12L, postSrc).flatMap(p ->
                        JFetch.sequence(p.authorId().map(id -> JFetch.single(id, userSrc)))),
                List::of
        );
        var result = JFetch.Interpreter.run(fetch);

        assertEquals(List.of(Optional.of(new User(1, "Alice")), Optional.empty()), result);
        assertEquals(1, postSrc.callCount);
        assertEquals(1, userSrc.callCount); // one user batch, not two
    }

    private record User(long id, String name) {
    }

    private record Post(long id, long authorId, String title) {
    }

    private record PostOpt(long id, Optional<Long> authorId, String title) {
    }

    private static class DataSourceMock<ID, T> implements JFetch.DataSource<ID, T> {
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

package com.matejkala.readbehind;

import net.jqwik.api.ForAll;
import net.jqwik.api.Property;
import net.jqwik.api.constraints.LongRange;
import net.jqwik.api.constraints.Size;

import java.util.*;
import java.util.function.Function;

import static com.matejkala.readbehind.JFetch.Interpreter.run;
import static org.junit.Assert.assertEquals;

/**
 * Property-based tests for JFetch's functor, applicative, and monad laws, plus
 * batching invariants that are specific to this library.
 * <p>
 * Each @Property is run for 100 randomly generated inputs by default.  Failures
 * are automatically shrunk to the smallest reproducing case by jqwik.
 * <p>
 * "Equality" of two JFetch computations means: they produce the same result when
 * interpreted (observational / extensional equality).  Structural equality of the
 * tree is irrelevant and deliberately not tested.
 */
class JFetchMonadicPropertiesTest {

    // Fixed data universe shared across all tests.
    private static final Map<Long, User> DB = Map.of(
            1L, new User(1L, "Alice"),
            2L, new User(2L, "Bob"),
            3L, new User(3L, "Carol"),
            4L, new User(4L, "Dave")
    );

    private static CountingDataSourceMock db() {
        return new CountingDataSourceMock();
    }

    // ── Functor laws ──────────────────────────────────────────────────────────
    //
    // fmap id  ≡  id
    // fmap (g ∘ f)  ≡  fmap g ∘ fmap f

    @Property
    void functorIdentity(@ForAll @LongRange(min = 1, max = 4) long id) {
        assertEquals(
                run(JFetch.single(id, db())),
                run(JFetch.single(id, db()).map(x -> x))
        );
    }

    // ── Monad laws ────────────────────────────────────────────────────────────
    //
    // Left identity:   pure a >>= f  ≡  f a
    // Right identity:  m >>= pure    ≡  m
    // Associativity:   (m >>= f) >>= g  ≡  m >>= (x -> f x >>= g)

    @Property
    void functorComposition(@ForAll @LongRange(min = 1, max = 4) long id) {
        Function<User, String> f = User::name;
        Function<String, String> g = String::toUpperCase;
        assertEquals(
                run(JFetch.single(id, db()).map(f.andThen(g))),
                run(JFetch.single(id, db()).map(f).map(g))
        );
    }

    @Property
    void monadLeftIdentityPure(@ForAll String value) {
        // Variant with a pure f — no DataSource involved.
        Function<String, JFetch<String>> f = s -> new JFetch.Pure<>(s.toUpperCase());
        assertEquals(run(new JFetch.Pure<>(value).flatMap(f)), run(f.apply(value)));
    }

    @Property
    void monadLeftIdentityWithFetch(@ForAll @LongRange(min = 1, max = 4) long id) {
        // Variant where f issues a fetch: pure(id) >>= single  ≡  single(id)
        var src1 = db();
        var src2 = db();
        assertEquals(
                run(new JFetch.Pure<>(id).flatMap(i -> JFetch.single(i, src1))),
                run(JFetch.single(id, src2))
        );
    }

    @Property
    void monadRightIdentity(@ForAll @LongRange(min = 1, max = 4) long id) {
        assertEquals(
                run(JFetch.single(id, db()).flatMap(JFetch.Pure::new)),
                run(JFetch.single(id, db()))
        );
    }

    // ── Derived law ───────────────────────────────────────────────────────────
    //
    // flatMap(x -> pure(f(x)))  ≡  map(f)
    // Follows from left identity + right identity, but worth asserting directly.

    @Property
    void monadAssociativity(
            @ForAll @LongRange(min = 1, max = 4) long baseId,
            @ForAll @LongRange(min = 1, max = 4) long fId,
            @ForAll @LongRange(min = 1, max = 4) long gId
    ) {
        // Each side of the equation gets its own fresh sources so that call counts
        // accumulated on one side cannot influence the other.
        var lSrc = db();
        var rSrc = db();

        Function<User, JFetch<String>> fL = u -> JFetch.single(fId, lSrc).map(v -> u.name() + "+" + v.name());
        Function<String, JFetch<String>> gL = s -> JFetch.single(gId, lSrc).map(v -> s + ":" + v.name());

        Function<User, JFetch<String>> fR = u -> JFetch.single(fId, rSrc).map(v -> u.name() + "+" + v.name());
        Function<String, JFetch<String>> gR = s -> JFetch.single(gId, rSrc).map(v -> s + ":" + v.name());

        assertEquals(
                run(JFetch.single(baseId, lSrc).flatMap(fL).flatMap(gL)),        // (m >>= f) >>= g
                run(JFetch.single(baseId, rSrc).flatMap(u -> fR.apply(u).flatMap(gR)))  // m >>= (x -> f x >>= g)
        );
    }

    // ── Applicative law ───────────────────────────────────────────────────────
    //
    // Homomorphism: map2(pure a, pure b, f)  ≡  pure(f(a, b))
    // No DataSource should be involved on either side.

    @Property
    void flatMapPureEqualsMap(@ForAll @LongRange(min = 1, max = 4) long id) {
        Function<User, String> f = User::name;
        assertEquals(
                run(JFetch.single(id, db()).flatMap(u -> new JFetch.Pure<>(f.apply(u)))),
                run(JFetch.single(id, db()).map(f))
        );
    }

    // ── Batching properties ───────────────────────────────────────────────────
    //
    // These are invariants specific to JFetch's applicative-batching guarantee.

    @Property
    void applicativeHomomorphism(
            @ForAll @LongRange(min = 1, max = 4) long a,
            @ForAll @LongRange(min = 1, max = 4) long b
    ) {
        assertEquals(
                run(JFetch.map2(new JFetch.Pure<>(a), new JFetch.Pure<>(b), Long::sum)),
                run(new JFetch.Pure<>(a + b))
        );
    }

    @Property
    void map2AlwaysIssuedInOneBatch(
            @ForAll @LongRange(min = 1, max = 4) long id1,
            @ForAll @LongRange(min = 1, max = 4) long id2
    ) {
        var src = new CountingDataSourceMock();
        run(JFetch.map2(JFetch.single(id1, src), JFetch.single(id2, src), List::of));
        assertEquals(1, src.calls);
    }

    @Property
    void sequenceAlwaysIssuedInOneBatch(
            @ForAll @Size(min = 1, max = 8) List<@LongRange(min = 1, max = 4) Long> ids
    ) {
        var src = new CountingDataSourceMock();
        run(JFetch.sequence(ids.stream().map(id -> JFetch.single(id, src)).toList()));
        assertEquals(1, src.calls);
    }

    @Property
    void sequenceFetchesExactlyTheDistinctIds(
            @ForAll @Size(min = 1, max = 8) List<@LongRange(min = 1, max = 4) Long> ids
    ) {
        var src = new CountingDataSourceMock();
        run(JFetch.sequence(ids.stream().map(id -> JFetch.single(id, src)).toList()));
        assertEquals(new HashSet<>(ids), src.lastIds);
    }

    // ── Helpers ───────────────────────────────────────────────────────────────

    @Property
    void sequencePreservesResultOrder(
            @ForAll @Size(min = 1, max = 8) List<@LongRange(min = 1, max = 4) Long> ids
    ) {
        var src = new CountingDataSourceMock();
        var result = run(JFetch.sequence(ids.stream().map(id -> JFetch.single(id, src)).toList()));
        assertEquals(
                ids.stream().map(id -> DB.get(id).name()).toList(),
                result.stream().map(User::name).toList()
        );
    }

    record User(long id, String name) {
    }

    static class CountingDataSourceMock implements JFetch.DataSource<Long, User> {
        int calls = 0;
        Set<Long> lastIds = Set.of();

        @Override
        public Map<Long, User> fetch(Set<Long> ids) {
            calls++;
            lastIds = Set.copyOf(ids);
            var result = new HashMap<Long, User>();
            ids.stream().filter(DB::containsKey).forEach(id -> result.put(id, DB.get(id)));
            return result;
        }
    }
}

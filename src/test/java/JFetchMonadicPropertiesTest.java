package com.matejkala.readbehind;

import net.jqwik.api.*;
import net.jqwik.api.constraints.LongRange;
import net.jqwik.api.constraints.Size;

import java.util.*;
import java.util.function.Function;

import static com.matejkala.readbehind.JFetch.Interpreter.run;
import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertNull;

/**
 * Property-based tests for JFetch's functor, applicative, and monad laws, plus
 * batching invariants and the null-propagation behaviour for absent keys.
 * <p>
 * Each @Property is run for 100 randomly generated inputs.  Failures are
 * automatically shrunk to the smallest reproducing case by jqwik.
 * <p>
 * "Equality" of two JFetch computations means: they produce the same result when
 * interpreted (observational / extensional equality).
 * <p>
 * IDs are generated in [1..100]; the @Provide map has keys in the same range but
 * is generated independently, so absent keys appear naturally in ~50% of trials
 * without any artificial separate range or Assume guard.  All functions in the
 * law tests use Java string-concatenation, which converts null to "null" rather
 * than throwing, so the laws hold for both present and absent IDs.
 */
class JFetchMonadicPropertiesTest {

    private static <ID> JFetch.DataSource<ID, String> src(Map<ID, String> data) {
        return ids -> {
            var result = new HashMap<ID, String>();
            ids.stream().filter(data::containsKey).forEach(id -> result.put(id, data.get(id)));
            return result;
        };
    }

    // ── Functor laws ──────────────────────────────────────────────────────────
    //
    //   fmap id       ≡  id
    //   fmap (g ∘ f)  ≡  fmap g ∘ fmap f

    private static DataSourceMock counting(Map<Long, String> data) {
        return new DataSourceMock(data);
    }

    // Single shared key universe: IDs and map keys both in [1..100].
    // Being generated independently means the ID is absent from the map roughly
    // half the time — no special range tricks needed.
    @Provide
    Arbitrary<Map<Long, String>> maps() {
        return Arbitraries.maps(
                Arbitraries.longs().between(1L, 100L),
                Arbitraries.strings().alpha().ofMaxLength(5)
        ).ofMinSize(0).ofMaxSize(10);
    }

    // ── Monad laws ────────────────────────────────────────────────────────────
    //
    //   pure a >>= f              ≡  f a
    //   m >>= pure                ≡  m
    //   (m >>= f) >>= g           ≡  m >>= (x -> f x >>= g)

    @Property
    void functorIdentity(
            @ForAll @LongRange(min = 1, max = 100) long id,
            @ForAll("maps") Map<Long, String> map
    ) {
        assertEquals(
                run(JFetch.single(id, src(map))),
                run(JFetch.single(id, src(map)).map(x -> x))
        );
    }

    @Property
    void functorComposition(
            @ForAll @LongRange(min = 1, max = 100) long id,
            @ForAll("maps") Map<Long, String> map,
            @ForAll Function<String, String> f,
            @ForAll Function<String, String> g
    ) {
        assertEquals(
                run(JFetch.single(id, src(map)).map(f.andThen(g))),
                run(JFetch.single(id, src(map)).map(f).map(g))
        );
    }

    @Property
    void customFunctorComposition() {
        var map = Map.<Integer, String>of();
        var f = (Function<String, String>) String::toUpperCase;
        var g = (Function<String, String>) String::toLowerCase;
        assertEquals(
                run(JFetch.single(1, src(map)).map(f.andThen(g))),
                run(JFetch.single(1, src(map)).map(f).map(g))
        );
    }

    @Property
    void monadLeftIdentityPure(@ForAll String value) {
        Function<String, JFetch<String>> f = JFetch.Pure::new;
        assertEquals(run(new JFetch.Pure<>(value).flatMap(f)), run(f.apply(value)));
    }

    @Property
    void monadLeftIdentityWithFetch(
            @ForAll @LongRange(min = 1, max = 100) long id,
            @ForAll("maps") Map<Long, String> map
    ) {
        // pure(id) >>= single(_, src)  ≡  single(id, src)
        assertEquals(
                run(new JFetch.Pure<>(id).flatMap(i -> JFetch.single(i, src(map)))),
                run(JFetch.single(id, src(map)))
        );
    }

    // ── Derived law ───────────────────────────────────────────────────────────
    //
    //   m.flatMap(x -> pure(f(x)))  ≡  m.map(f)

    @Property
    void monadRightIdentity(
            @ForAll @LongRange(min = 1, max = 100) long id,
            @ForAll("maps") Map<Long, String> map
    ) {
        // Holds for null too: both sides produce null when id is absent.
        assertEquals(
                run(JFetch.single(id, src(map)).flatMap(JFetch.Pure::new)),
                run(JFetch.single(id, src(map)))
        );
    }

    // ── Applicative law ───────────────────────────────────────────────────────
    //
    //   map2(pure a, pure b, f)  ≡  pure(f(a, b))

    @Property
    void monadAssociativity(
            @ForAll @LongRange(min = 1, max = 100) long baseId,
            @ForAll @LongRange(min = 1, max = 100) long fId,
            @ForAll @LongRange(min = 1, max = 100) long gId,
            @ForAll("maps") Map<Long, String> map
    ) {
        var lSrc = counting(map);
        var rSrc = counting(map);

        Function<String, JFetch<String>> fL = s -> JFetch.single(fId, lSrc).map(v -> s.toUpperCase() + v);
        Function<String, JFetch<String>> gL = s -> JFetch.single(gId, lSrc).map(v -> s.toUpperCase() + v);
        Function<String, JFetch<String>> fR = s -> JFetch.single(fId, rSrc).map(v -> s.toUpperCase() + v);
        Function<String, JFetch<String>> gR = s -> JFetch.single(gId, rSrc).map(v -> s.toUpperCase() + v);

        assertEquals(
                run(JFetch.single(baseId, lSrc).flatMap(fL).flatMap(gL)),              // (m >>= f) >>= g
                run(JFetch.single(baseId, rSrc).flatMap(s -> fR.apply(s).flatMap(gR))) //  m >>= (x -> f x >>= g)
        );
    }

    // ── Batching properties ───────────────────────────────────────────────────

    @Property
    void flatMapPureEqualsMap(
            @ForAll @LongRange(min = 1, max = 100) long id,
            @ForAll("maps") Map<Long, String> map,
            @ForAll Function<String, String> f
    ) {
        assertEquals(
                run(JFetch.single(id, src(map)).flatMap(s -> new JFetch.Pure<>(f.apply(s)))),
                run(JFetch.single(id, src(map)).map(f))
        );
    }

    @Property
    void applicativeHomomorphism(@ForAll String a, @ForAll String b) {
        assertEquals(
                run(JFetch.map2(new JFetch.Pure<>(a), new JFetch.Pure<>(b), String::concat)),
                run(new JFetch.Pure<>(a + b))
        );
    }

    @Property
    void map2AlwaysIssuedInOneBatch(
            @ForAll @LongRange(min = 1, max = 100) long id1,
            @ForAll @LongRange(min = 1, max = 100) long id2,
            @ForAll("maps") Map<Long, String> map
    ) {
        var src = counting(map);
        // String.valueOf handles null; we care about call count, not the result.
        run(JFetch.map2(JFetch.single(id1, src), JFetch.single(id2, src),
                (a, b) -> a + b));
        assertEquals(1, src.calls);
    }

    @Property
    void sequenceAlwaysIssuedInOneBatch(
            @ForAll @Size(min = 1, max = 8) List<@LongRange(min = 1, max = 100) Long> ids,
            @ForAll("maps") Map<Long, String> map
    ) {
        var src = counting(map);
        run(JFetch.sequence(ids.stream().map(id -> JFetch.single(id, src)).toList()));
        assertEquals(1, src.calls);
    }

    // ── Absent-key behaviour ──────────────────────────────────────────────────
    //
    //   advanceSingle resolves cache.get(src).get(id) = null for absent keys.
    //   Non-overlapping ranges make the absent case structurally guaranteed
    //   without needing Assume.

    @Property
    void sequenceFetchesExactlyTheDistinctIds(
            @ForAll @Size(min = 1, max = 8) List<@LongRange(min = 1, max = 100) Long> ids,
            @ForAll("maps") Map<Long, String> map
    ) {
        var src = counting(map);
        run(JFetch.sequence(ids.stream().map(id -> JFetch.single(id, src)).toList()));
        assertEquals(new HashSet<>(ids), src.lastIds);
    }

    @Property
    void sequencePreservesResultOrder(
            @ForAll @Size(min = 1, max = 8) List<@LongRange(min = 1, max = 100) Long> ids,
            @ForAll("maps") Map<Long, String> map
    ) {
        // map.get(id) is null for absent IDs; result list contains nulls too.
        // Stream.toList() and List.equals both handle null elements correctly.
        var src = counting(map);
        var result = run(JFetch.sequence(ids.stream().map(id -> JFetch.single(id, src)).toList()));
        assertEquals(ids.stream().map(map::get).toList(), result);
    }

    @Property
    void singleWithAbsentKeyReturnsNull(
            @ForAll @LongRange(min = 1, max = 100) long presentId,
            @ForAll @LongRange(min = 1001, max = 1100) long absentId,
            @ForAll String value
    ) {
        assertNull(run(JFetch.single(absentId, src(Map.of(presentId, value)))));
    }

    @Property
    void singleOptionReturnsPresentForPresentKey(
            @ForAll @LongRange(min = 1, max = 1_000_000) long id,
            @ForAll String value
    ) {
        assertEquals(
                Optional.of(value),
                run(JFetch.singleOption(id, src(Map.of(id, value))))
        );
    }

    // ── Helpers ───────────────────────────────────────────────────────────────

    @Property
    void singleOptionReturnsEmptyForAbsentKey(
            @ForAll @LongRange(min = 1, max = 100) long presentId,
            @ForAll @LongRange(min = 1001, max = 1100) long absentId,
            @ForAll String value
    ) {
        assertEquals(
                Optional.empty(),
                run(JFetch.singleOption(absentId, src(Map.of(presentId, value))))
        );
    }

    @Property
    void absentKeyPropagatesThroughMap(
            @ForAll @LongRange(min = 1, max = 100) long presentId,
            @ForAll @LongRange(min = 1001, max = 1100) long absentId,
            @ForAll String value
    ) {
        // Documents the unsafe default: null flows into .map() silently.
        // Use singleOption to avoid it.
        var result = run(JFetch.single(absentId, src(Map.of(presentId, value)))
                .map(v -> v == null ? "ABSENT" : v.toUpperCase()));
        assertEquals("ABSENT", result);
    }

    private static class DataSourceMock implements JFetch.DataSource<Long, String> {
        final Map<Long, String> data;
        int calls = 0;
        Set<Long> lastIds = Set.of();

        DataSourceMock(Map<Long, String> data) {
            this.data = data;
        }

        @Override
        public Map<Long, String> fetch(Set<Long> ids) {
            calls++;
            lastIds = Set.copyOf(ids);
            var result = new HashMap<Long, String>();
            ids.stream().filter(data::containsKey).forEach(id -> result.put(id, data.get(id)));
            return result;
        }
    }
}

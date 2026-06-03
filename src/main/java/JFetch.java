package com.matejkala.readbehind;

import java.util.*;
import java.util.function.BiFunction;
import java.util.function.Function;

/**
 * A description of a data-fetching computation that produces a value of type {@code T}.
 * <p>
 * Nothing executes at construction time. Call {@link Interpreter#run} to run it.
 * The interpreter collects all visible IDs per round, fires one {@link DataSource#fetch}
 * per distinct source, and repeats until the tree collapses to {@link Pure}.
 * <p>
 * Nodes connected only through {@link Zipped} have no sequential dependency and are
 * batched together in a single round. Each {@link FlatMapped} boundary introduces at least
 * one additional round, because the continuation is opaque until its input is resolved.
 */
@SuppressWarnings("OptionalUsedAsFieldOrParameterType")
public abstract sealed class JFetch<T> {

    private JFetch() {
    }

    public static <A> JFetch<A> pure(A value) {
        return new JFetch.Pure<>(value);
    }

    @SuppressWarnings("unchecked")
    public static <ID, A> JFetch<A> single(ID id, DataSource<ID, A> source) {
        return new Single<>(new Request(id, (DataSource<Object, Object>) source));
    }

    public static <ID, A> JFetch<Optional<A>> sequenceSingle(Optional<ID> maybeId, DataSource<ID, A> source) {
        return sequence(maybeId.map(id -> JFetch.single(id, source)));
    }
    
    public static <ID, A> JFetch<Optional<A>> singleOption(ID id, DataSource<ID, A> source) {
        return JFetch.single(id, source).map(Optional::ofNullable);
    }

    public static <A, B, C> JFetch<C> map2(JFetch<A> fa, JFetch<B> fb, BiFunction<A, B, C> f) {
        return new Zipped<>(fa, fb, f);
    }

    public static <A> JFetch<List<A>> sequence(List<JFetch<A>> fetches) {
        JFetch<List<A>> acc = new Pure<>(Collections.emptyList());
        for (int i = fetches.size() - 1; i >= 0; i--) {
            final JFetch<A> fa = fetches.get(i);
            final JFetch<List<A>> tail = acc;
            acc = map2(fa, tail, (a, list) -> {
                var result = new ArrayList<A>(list.size() + 1);
                result.add(a);
                result.addAll(list);
                return Collections.unmodifiableList(result);
            });
        }
        return acc;
    }

    public static <A> JFetch<Optional<A>> sequence(Optional<JFetch<A>> maybeFetch) {
        return maybeFetch
                .map(fetch -> fetch.map(Optional::of))
                .orElseGet(() -> new JFetch.Pure<>(Optional.empty()));
    }

    public <B> JFetch<B> map(Function<T, B> f) {
        return new Mapped<>(this, f);
    }

    public <B> JFetch<B> flatMap(Function<T, JFetch<B>> f) {
        return new FlatMapped<>(this, f);
    }

    @FunctionalInterface
    public interface DataSource<ID, T> {
        Map<ID, T> fetch(Set<ID> ids);
    }

    static final class Pure<A> extends JFetch<A> {
        public final A value;

        public Pure(A value) {
            this.value = value;
        }
    }

    static final class Single<A> extends JFetch<A> {
        final Request req;

        Single(Request req) {
            this.req = req;
        }
    }

    static final class Mapped<A, B> extends JFetch<B> {
        final JFetch<A> fetch;
        final Function<A, B> f;

        Mapped(JFetch<A> fetch, Function<A, B> f) {
            this.fetch = fetch;
            this.f = f;
        }
    }

    static final class Zipped<A, B, C> extends JFetch<C> {
        final JFetch<A> left;
        final JFetch<B> right;
        final BiFunction<A, B, C> f;

        Zipped(JFetch<A> left, JFetch<B> right, BiFunction<A, B, C> f) {
            this.left = left;
            this.right = right;
            this.f = f;
        }
    }

    static final class FlatMapped<A, B> extends JFetch<B> {
        final JFetch<A> fetch;
        final Function<A, JFetch<B>> f;

        FlatMapped(JFetch<A> fetch, Function<A, JFetch<B>> f) {
            this.fetch = fetch;
            this.f = f;
        }
    }

    private record Request(Object id, DataSource<Object, Object> source) {
    }

    /**
     * Round-based interpreter for {@link JFetch}.
     * <p>
     * Each round:
     * <ol>
     *   <li>{@code pending} — traverse the tree, collect all IDs visible at the frontier
     *       (stops at {@link FlatMapped} boundaries whose left side is not yet resolved).
     *   <li>Group IDs by {@link DataSource} identity, call {@code fetchBatch} once per source.
     *   <li>{@code advance} — substitute results into the tree, collapsing resolved nodes to
     *       {@link Pure}, and unfold any {@link FlatMapped} whose input is now ready.
     *   <li>Repeat until the whole tree is {@link Pure}.
     * </ol>
     * <p>
     * A pure-applicative tree (no {@link FlatMapped}) always completes in exactly one round,
     * regardless of how many distinct sources it touches.
     */
    public static final class Interpreter {

        private Interpreter() {
        }

        private static List<Request> pending(JFetch<?> fetch) {
            return switch (fetch) {
                case JFetch.Pure<?> ignored -> List.of();
                case JFetch.Single<?> s -> List.of(new Request(s.req.id(), s.req.source()));
                case JFetch.Mapped<?, ?> m -> pending(m.fetch);
                case JFetch.Zipped<?, ?, ?> z -> {
                    var r = new ArrayList<>(pending(z.left));
                    r.addAll(pending(z.right));
                    yield r;
                }
                case JFetch.FlatMapped<?, ?> fm -> pending(fm.fetch);
            };
        }

        private static <T> JFetch<T> advance(JFetch<T> fetch, Map<DataSource<Object, Object>, Map<Object, Object>> cache) {
            return switch (fetch) {
                case JFetch.Pure<T> _ -> fetch;
                case JFetch.Single<T> s -> advanceSingle(s, cache);
                case JFetch.Mapped<?, T> m -> advanceMapped((Mapped<?, T>) m, cache);
                case JFetch.Zipped<?, ?, T> z -> advanceZipped((Zipped<?, ?, T>) z, cache);
                case JFetch.FlatMapped<?, T> fm -> advanceFlatMapped((FlatMapped<?, T>) fm, cache);
            };
        }

        @SuppressWarnings("unchecked")
        private static <A> JFetch<A> advanceSingle(Single<A> s, Map<DataSource<Object, Object>, Map<Object, Object>> cache) {
            var src = s.req.source();
            return new Pure<>((A) cache.get(src).get(s.req.id()));
        }

        @SuppressWarnings("unchecked")
        private static <A, B> JFetch<B> advanceMapped(Mapped<A, B> raw, Map<DataSource<Object, Object>, Map<Object, Object>> cache) {
            var advanced = advance(raw.fetch, cache);
            return advanced instanceof JFetch.Pure<?> p
                    ? new Pure<>(raw.f.apply((A) p.value))
                    : new Mapped<>(advanced, raw.f);
        }

        @SuppressWarnings("unchecked")
        private static <A, B, C> JFetch<C> advanceZipped(Zipped<A, B, C> raw, Map<DataSource<Object, Object>, Map<Object, Object>> cache) {
            var advLeft = advance(raw.left, cache);
            var advRight = advance(raw.right, cache);
            return advLeft instanceof JFetch.Pure<?> pl && advRight instanceof JFetch.Pure<?> pr
                    ? new Pure<>(raw.f.apply((A) pl.value, (B) pr.value))
                    : new Zipped<>(advLeft, advRight, raw.f);
        }

        @SuppressWarnings("unchecked")
        private static <A, B> JFetch<B> advanceFlatMapped(FlatMapped<A, B> raw, Map<DataSource<Object, Object>, Map<Object, Object>> cache) {
            var advanced = advance(raw.fetch, cache);
            return advanced instanceof JFetch.Pure<?> p
                    ? raw.f.apply((A) p.value)
                    : new FlatMapped<>(advanced, raw.f);
        }

        @SuppressWarnings("unchecked")
        public static <A> A run(JFetch<A> fetch) {
            var currentFetch = fetch;
            var cache = new HashMap<DataSource<Object, Object>, Map<Object, Object>>();
            while (true) {
                if (currentFetch instanceof JFetch.Pure<?> p) {
                    return (A) p.value;
                }

                // Phase 1: collect all requests visible at the current frontier.
                var reqs = pending(currentFetch);

                // Phase 2: group requests by source identity, fire one remote fetch per source.
                var reqIdsBySrcs = new LinkedHashMap<DataSource<Object, Object>, Set<Object>>();
                for (var req : reqs) {
                    if (!cache.computeIfAbsent(req.source(), _ -> new HashMap<>()).containsKey(req.id())) {
                        reqIdsBySrcs.computeIfAbsent(req.source(), _ -> new HashSet<>()).add(req.id());
                    }
                }

                for (var reqIdsBySrc : reqIdsBySrcs.entrySet()) {
                    var src = reqIdsBySrc.getKey();
                    var reqIds = reqIdsBySrc.getValue();
                    var fetched = src.fetch(reqIds);
                    cache.get(src).putAll(fetched);
                }

                // Phase 3: substitute results, simplify tree.
                currentFetch = advance(currentFetch, cache);
            }
        }
    }
}

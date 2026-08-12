# Constraint Lattice Programming

## Motivation

**Igor is a compositional language for constraints.** Constraints
compose via meet (conjunction/intersection) and join (disjunction/union)
into new constraints — closed binary operations producing values of the
same type, with all the algebraic properties (associativity,
commutativity, idempotence, absorption) that compositional values
require. The structure that emerges is a complete bounded lattice under
set inclusion, with top (unconstrained) and bottom (overconstrained).
This is the technical content of compositionality.

The lattice structure is already implicit in Igor — `i/and` is meet at
the expression level, `i/or` is join at the expression level,
unsatisfiability is bottom — but the API doesn't expose constraints as
first-class compositional values. Making the compositional structure
explicit has consequences for what to keep, what to remove, and what
to add.

The elementary nature of lattice algebra is not a weakness. Convex.world
(Clojure-based distributed ledger) is precedent: undergraduate-level
math becomes a foundation for novel system properties when the algebra
is honored throughout the implementation. The same is true here.
Normalization via lattice laws as AST rewrites enables structural
caching and redundancy detection without solving. The native solver's
immutable stores make incremental composition cheap. These are
engineering consequences of taking the algebra seriously, not
philosophical scaffolding.

## 1. Remove minimize/maximize/soft/violation

### Rationale

**Optimization destroys compositionality.** Hard constraints under
meet/join form a complete bounded lattice with associativity,
commutativity, idempotence, and absorption — exactly the properties
that make constraints first-class compositional values. Introducing
a continuous objective function replaces this discrete algebraic
structure with a ranking over solutions. You lose:

- **Commutativity**: constraint order shouldn't affect the solution set,
  but optimization makes operational order matter.
- **Idempotence**: meeting a constraint with itself is identity, but
  minimizing twice isn't.
- **The compositional structure itself**: soft constraints rank rather
  than filter. They induce an ordering over solutions rather than an
  algebra over constraints. Combining ranked preferences selects among
  solutions rather than producing new constraint objects — there is
  nothing to compose.

Additionally:
- An objective function is a plan, and plans systematically miss the
  most interesting solutions (Stanley & Lehman, novelty search).
- If optimization is needed, it belongs in a transform node (Clojure
  code in the pipeline), not inside a solve node.

### Changes

**Delete:**
- `src/routaverra/igor/soft.clj`
- `test/routaverra/igor/soft_test.clj`

**Remove from `routaverra.igor`:**
- `minimize`, `maximize` (fns)
- `soft`, `violation` (re-exports from soft.clj)

**Modify `solver.clj`:**
- Remove the `objective` parameter from `solve` and `solve-mzn`.
- The MiniZinc directive is always `"solve satisfy;"`.
- Remove the `direction` precondition from `solve`.

**Keep:**
- `alternatives` / `choice` — constructive disjunction is channeled
  join with an observable indicator variable. It is lattice-compatible
  and genuinely useful.

**Native solver (`igor-native-solver`):**
- Remove the `objective-var` / `direction` path from
  `engine.clj`'s `solve-native-sync`.
- `search.clj`'s `solve-optimize` can remain as dead code for now
  (separate repo, no public API exposure).

---

## 2. Native solver enables incremental composition

**Composition should be cheap.** If meeting a new constraint into an
existing constraint system requires regenerating the entire model,
spawning a subprocess, and re-solving from scratch, then the
"compositional" claim is rhetorical — composition is structurally
expensive at the implementation level. The native solver makes meet
incremental: at the implementation level, adding a new constraint to
an existing store is literally adding a propagator and re-running
fixpoint from the current state. Structural sharing in Clojure's
persistent maps makes the previous state still available for
backtracking. Composition is cheap because immutability is free.

This is fundamentally at odds with MiniZinc's batch model (write .mzn,
spawn subprocess, parse output, discard state):

| | MiniZinc | Native solver |
|---|---|---|
| Invocation | Subprocess per solve | In-process function call |
| State | Stateless — fresh start every time | Immutable maps — cheap fork via structural sharing |
| Incremental meet | Impossible — must regenerate entire model | Add propagator, re-propagate from current state |
| Compositional latency | ~100ms+ per step (subprocess overhead) | ~1ms per step (function call) |

The native solver's architecture (Clojure persistent maps for the
store, event-driven fixpoint propagation) is already an incremental
composition engine — it doesn't yet expose that interface as part of
the public API. The interactive UX of the eventual GUI tool falls out
as a downstream consequence.

### Proposed two-tier architecture

- **Composition tier (native):** the composer builds up constraint
  systems incrementally via meet. Low latency matters because
  composition should feel cheap. Global constraints rarely needed at
  this stage. The native solver maintains state between moves.
- **Production tier (MiniZinc):** once the composed constraint system
  is finalized, compile to MiniZinc for thorough solving with industrial
  backends (Gecode, Chuffed, OR-Tools) and full global constraint
  support (regular, cost_regular, graph, cumulative).

The existing `{:solver :native}` / `{:solver :minizinc}` selection
mechanism supports this. No new plumbing needed — just a usage pattern.

### Future: incremental composition API

The native solver could expose its store directly so meet and relax
become primitive operations on solver state:

```clojure
;; Sketch — not a commitment to this exact API
(def state (native/init decisions bindings))
(def state' (native/meet state new-constraint))    ;; compose in
(def state'' (native/relax state' new-constraint)) ;; decompose out
(native/solutions state')                           ;; enumerate from current position
```

Constraint retraction requires re-propagating from a saved checkpoint.
Immutable stores make saving checkpoints free. Re-propagation cost
depends on problem size.

---

## 3. `i/and` and `i/or` are already meet and join

An earlier draft of this spec proposed adding `meet`/`join` as
constraint-level operators backed by a `Lattice` record and an
`ILattice` protocol. On reflection that's overengineering. At the
semantics level, `(i/meet a b)` and `(i/and a b)` produce the same
solution set. They're identical. Adding a parallel set of operators
would be ceremony around what's already there.

`i/and` *is* meet. `i/or` *is* join. The lattice algebra is the
*theory* of what these operators do; it doesn't need a parallel
implementation. Constraints in Igor are already first-class Clojure
values — they can be named, stored in vars, passed around, and
recombined. The capabilities I claimed `meet`/`join` would unlock
(comparison, relaxation, decomposition, structural equality) all
operate on the existing AST. They're new functions on existing types,
not a new type.

The genuine new capabilities live in section 4, on the AST nodes
themselves.

### The one place where naming matters: compositional units

There is one capability that does require a small amount of new
machinery: distinguishing **user-level compositional units** from
boolean glue inside an expression. Concretely:

```clojure
(def in-range (i/and (i/> x 0) (i/< x 10)))
(def my-constraints (i/and in-range (i/= y 5)))
```

When asking "what are the constituents of `my-constraints`?", there
are two reasonable answers:

- **Flat:** `[(> x 0) (< x 10) (= y 5)]` — every leaf of every nested `and`
- **As-written:** `[in-range (= y 5)]` — the things composed at this level

If `(i/relax my-constraints in-range)` should remove the bounded-x
clause as a unit, the system needs to know `in-range` is a marked
compositional unit, not three loose atoms. Three options:

1. **Metadata on the AST node.** Lightweight: `(vary-meta (i/and ...) assoc ::unit-name "in-range")`. The AST stays the same; provenance is decoration. Compositional units are AST nodes with `::unit-name` in their meta. `i/relax` walks the constituents looking for matching meta.

2. **Convention.** The top-level args of an outer `and` are units; nested `and`s are flattened. Invisible but rigid — relying on call-site shape rather than explicit marking.

3. **Don't track it.** `i/relax` operates on atomic predicates. Users can compose by holding their own var bindings (`(def my-constraints-without-in-range (i/and (i/= y 5)))`) and reassembling manually.

Recommendation: **option 1 (metadata)** when this becomes needed. It's the lightest addition that supports named relaxation, and it doesn't require new types or protocols. Defer until there's a real workflow asking for it. In the meantime, option 3 (no tracking) is fine — users can hold their own structure.

### Relationship to `alternatives`

`alternatives` stays. It's channeled disjunction — `or` with an
observable indicator variable that tells you which branch was taken.
It remains useful as a specialization for the case where you want to
know which branch the solver chose. Nothing about the lattice framing
changes this.

---

## 4. The AST is the compositional substrate

The Igor AST (records implementing `IExpress`: `TermAnd`, `TermOr`,
`TermPlus`, `Decision`, etc.) is already an algebraic type with ground
pass-through: when all arguments are ground, constructors return
Clojure values directly. When arguments contain decisions (unbound
variables), the constructors return AST nodes.

This means the AST is *already* the algebraic type that compositional
operations act on. `TermAnd` is the lattice meet at the term level.
`TermOr` is the join. The records, the protocols, the ground
pass-through pattern all support compositional values.

The genuine new capabilities all live here — as functions on the
existing AST, not as a new type alongside it. This is where the
elementary algebra does real engineering work.

### 4a. Normalization (canonical forms)

For comparing composed constraints structurally (`stricter?`,
`equivalent?`, `redundant?`) without invoking the solver, the AST
needs canonical forms. Currently `(i/and a b)` and `(i/and b a)` are
different records despite being semantically identical compositions.

The lattice laws *are* the AST rewrites:

- **Commutativity:** sort `TermAnd`/`TermOr` argv by canonical order
- **Idempotence:** `(and a a)` → `a`
- **Absorption:** `(and a (or a b))` → `a`
- **Identity:** `(and a true)` → `a`, `(or a false)` → `a`
- **Annihilation:** `(and a false)` → `false`, `(or a true)` → `true`

This could be a `normalize` function on `IExpress`, or a separate
pass applied before comparison/caching.

Structural normalization enables — these are real engineering wins,
not philosophical scaffolding:

- **Structural caching.** Two constraint compositions that normalize
  to the same AST hash to the same cache key. The solver doesn't
  re-solve equivalent compositions posed differently.
- **Redundancy detection without solving.** If `(meet A B)` normalizes
  to `A`, then `B` is redundant given `A` — discoverable structurally,
  no solver invocation required.
- **Meaningful equality between composed values.** Two constraint
  systems built up via different sequences of meets are equal as
  compositional values iff their normalized ASTs are equal.

### 4b. Comparison utilities

Once normalization is in place, lattice comparison becomes structural
rather than requiring full enumeration of solution sets:

```clojure
;; Are these the same constraint (same solution set)?
(i/equivalent? c1 c2)
;; True iff (= (normalize c1) (normalize c2))

;; Does c1 imply c2? (c1's solution set ⊆ c2's)
(i/stricter? c1 c2)
;; Structural test where possible; falls back to solving for hard cases.

;; Is c2 redundant given c1?
(i/redundant? c1 c2)
;; True iff (i/stricter? c1 c2) — adding c2 doesn't shrink the solution set.
```

These are new functions that operate on existing IExpress values.
No new types, no new protocol — just functions in the public API.

The honest implementation note: full structural decision of `stricter?`
is undecidable in general (it's at least NP-hard), but the easy cases
(absorption, idempotence, syntactic subset of meet constituents) catch
most practical situations without invoking the solver. Hard cases fall
back to enumeration or sampling.

### 4c. Substitution / constraint transformation

```clojure
;; Replace a sub-constraint
(i/substitute my-constraint old-expr new-expr)

;; Weaken a bound
(i/substitute my-constraint (i/< x 3) (i/< x 5))
```

The AST being immutable records with `:argv` vectors makes tree
transformation a generic walk. No new machinery — just `clojure.walk`
plus equality on AST nodes (which becomes meaningful once normalization
is in place).

### 4d. Introspection

```clojure
(i/decisions my-constraint)         ;; all decision variables mentioned (already exists in api.clj)
(i/constraint-types my-constraint)  ;; #{:and :all-different :regular ...}
(i/depth my-constraint)             ;; AST depth
```

`i/decisions` already exists. The others are simple tree walks over
the existing AST.

### 4e. Where this lives in the protocols

Most of the new capability fits into ordinary functions in
`routaverra.igor` that walk existing AST nodes. The one place that
might want a protocol is `normalize` — if normalization is
node-specific (different rewrites for different term types), it could
extend `IExpress`:

```clojure
;; Either: add to IExpress
(defprotocol IExpress
  ...existing methods...
  (normalize [self]))

;; Or: a separate protocol that only relevant nodes implement
(defprotocol INormalize
  (normalize [self]))
```

The choice depends on whether every IExpress value should be
normalizable (probably yes — most can have a no-op `normalize` that
returns themselves) or only the lattice-relevant nodes (`TermAnd`,
`TermOr`).

No `Lattice` record. No `ILattice` protocol. The AST is the substrate;
the new capabilities are functions on it.

---

## Implementation sequence

1. **Remove minimize/maximize/soft/violation** — purely subtractive,
   low risk, immediately aligns the API with the compositional
   commitment. `i/and` and `i/or` remain as-is; they are already meet
   and join.
2. **AST normalization** — the lattice laws as AST rewrites
   (commutativity, idempotence, absorption, identity, annihilation)
   on `TermAnd` and `TermOr`. Enables structural comparison and
   caching. Medium effort.
3. **Comparison utilities** (`equivalent?`, `stricter?`, `redundant?`)
   — functions on existing AST values. Easy cases handled
   structurally via normalization; hard cases fall back to solving.
4. **Compositional unit metadata** — only when an actual workflow
   wants named relaxation. Add metadata-based marking for user-level
   compositional units. Defer until needed.
5. **Native solver incremental meet API** — exposes meet at the
   solver-state level so composition is cheap all the way down.
   Larger effort, separate repo.

Step 1 is immediate (subtractive, low risk). Steps 2-3 are near-term
when caching/comparison becomes valuable. Steps 4-5 are demand-driven
— wait for a workflow that needs them.

What's deliberately *not* in this sequence: a `Lattice` record, an
`ILattice` protocol, or a `meet`/`join` API. The earlier draft had
these, but on reflection they're ceremony. `i/and` and `i/or` are
already the operations; new capabilities live as functions on the
existing AST.

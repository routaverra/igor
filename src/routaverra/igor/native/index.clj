;; # Reading the native constraint solver
;;
;; This directory implements a propagator-based constraint solver in
;; pure Clojure, used as an alternate backend to Igor's MiniZinc path.
;; The source files are written as **literate documents**. Prose
;; explains design choices, worked examples make the algorithms
;; concrete, and Clerk renders both alongside the code.
;;
;; This page exists because Clerk lists files alphabetically, which is
;; the wrong order to learn from. Read in the order below.
;;
;; ## Read in order
;;
;; 1. **`domains.clj`**. The algebra. What a domain is, why
;;    immutability matters, why events are return values rather than
;;    callbacks. Establishes the data primitives the rest of the
;;    solver references.
;; 2. **`fixpoint.clj`**. The scheduler. The propagation loop, event
;;    routing, the priority queue. Once this reads, the rest falls
;;    into place.
;; 3. **`search.clj`**. Branching. DFS with first-fail variable
;;    selection. Why immutable stores make this much simpler than
;;    Gecode's copy-and-trail machinery.
;; 4. **`engine.clj`**. The assembly point. How user constraints
;;    become a store and propagators, how solutions come back. Closes
;;    the loop end-to-end.
;;
;; ## Reference (look up, don't read end-to-end)
;;
;; - **`propagators.clj`**. The catalog of constraint-to-propagator
;;   compilation. Two multimethods, dozens of `defmethod`s. Use the
;;   section structure to navigate; don't read top to bottom.
;; - **`globals.clj`**. Global constraint propagators (AllDifferent,
;;   Table). One propagator per global.
;; - **`sets.clj`**. Set-variable propagators (intersection, union,
;;   subset, cardinality, and so on).
;;
;; ## Architecture overview
;;
;; The conceptual architecture (propagation, events, search,
;; representation choices, Gecode correspondence) is in
;; [`README.md`](README.md) in this directory. The README is the
;; *what and why*; the source files are the *how*.
;;
;; ## References
;;
;; The architecture follows Gecode closely. Primary sources, in order
;; of usefulness for understanding this code:
;;
;; - **Schulte & Tack, *Modeling and Programming with Gecode***. Free
;;   PDF at <https://www.gecode.org/doc-latest/MPG.pdf>. The canonical
;;   reference for the propagator-based architecture this solver
;;   imitates. Chapters 1–4 cover everything in the four narrative
;;   files above.
;; - **Schulte & Stuckey, *Efficient Constraint Propagation Engines***
;;   (TOPLAS 2008). The paper-length version of the same architecture,
;;   with more detail on event scheduling and propagator priority.
;; - **Régin, *A Filtering Algorithm for Constraints of Difference in
;;   CSPs*** (AAAI 1994). The original matching-based AllDifferent
;;   propagator. The version of AllDifferent in `globals.clj` is a
;;   weaker value-consistency variant; one upgrade target is this
;;   paper.
;; - **Lopez-Ortiz, Quimper, Tromp, van Beek, *A Fast and Simple
;;   Algorithm for Bounds Consistency of the AllDifferent Constraint***
;;   (IJCAI 2003). Hall-interval bounds consistency, the other upgrade
;;   target `globals.clj` is structured to grow into.
;;
;; The Gecode source itself is the deepest reference. The native solver
;; spec (`specs/native-solver.md` in the repo root) cites specific
;; Gecode files (`gecode/int/distinct/bnd.hpp`,
;; `gecode/int/extensional/`, and so on) for each constraint family.
;; Cloning Gecode locally is useful for the harder propagators:
;;
;; ```bash
;; git clone https://github.com/Gecode/gecode refs/gecode
;; ```
;;
;; ## Reading raw on GitHub vs. rendering with Clerk
;;
;; The prose blocks (`;; ...`) and worked example forms are valid
;; Clojure either way. Reading the raw source on GitHub gives you the
;; full text but no live values. Rendering with Clerk gives you both
;; (live values, syntax highlighting, navigation):
;;
;; ```bash
;; clj -X:nextjournal/clerk            # serve mode, opens browser
;; ```
;;
;; or from a REPL:
;;
;; ```bash
;; clj -M:dev:nextjournal/clerk
;; ```
;;
;; ```clojure
;; (require 'clerk-init)
;; (clerk-init/show "src/routaverra/igor/native/index.clj")
;; ```
;;
;; The `clerk-init/show` helper exists to work around an upstream Clerk
;; bug ([nextjournal/clerk#497](https://github.com/nextjournal/clerk/issues/497))
;; that crashes the analyzer on `defrecord` forms. See `dev/clerk_init.clj`.

(ns routaverra.igor.native.index)

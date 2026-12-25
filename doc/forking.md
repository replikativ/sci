# Forkable SCI worlds

Full runtime forking is enabled with
`(sci/init {:runtime-mode :forkable})`. In the default `:standard` mode SCI
retains its direct execution paths and `sci/fork` preserves its historical
behavior of copying only the namespace environment.

In forkable mode, `sci/fork` creates a branch of an interpreter's runtime state. Namespace maps,
SCI Var roots and metadata, SCI-created atom state, and values of SCI-created
volatiles are part of that state. Existing Vars, refs, aliases, and interpreted
functions keep their identity; their meaning is selected by the world in which
code is evaluated.

This is deliberately a value/realization split. Stable handles receive dense,
lineage-local integer slots. Each world realizes those slots in an array; a
fork briefly quiesces the source world and copies the array. Var reads in the
ordinary primary context keep their direct SCI realization, while descendants
select their fork-local slot. Stateful primitives update one slot at a time,
so unrelated atoms do not contend on a shared world root.

This shape combines four useful precedents:

- Clojure Vars retain a direct mutable root and thread-local binding frames.
- Julia keeps a fast latest-world realization separate from historical world
  lookup.
- Yggdrasil and Spindel make branching state and externally owned resources
  explicit.
- lambda-join treats the world itself as a persistent value while preserving
  stable per-Var cells as a realization detail.

## Semantics

- A function defined before a fork resolves Vars and SCI refs in the world
  where it is invoked, provided that world belongs to the same context
  lineage.
- An interpreted function returned by `eval-string*`, `eval-string+`, or
  `eval-form` is bound to the context that returned it when the host invokes it
  directly. This also applies to functions returned by such a function and to
  functions nested in finite persistent vectors, map keys or values, sets, or lists
  crossing that boundary. Lazy sequences and arbitrary host containers are not
  traversed. When invoked from evaluation in a related descendant, a function
  selects that active descendant instead. Context association is kept in a
  weak identity registry and does not change the function's metadata.
- Dynamic binding frames remain thread/evaluation scoped. A fork snapshots
  root bindings; it does not capture a running continuation or binding frame.
- Hosts that suspend interpreted code can explicitly capture its dynamic
  binding frame with `sci/capture-continuation-context`. After forking the SCI
  context, `sci/retarget-continuation-context` creates an independent binding
  frame for the child world, and `sci/continuation-context-fn` resumes a host
  continuation with that world and frame installed. Retargeting is restricted
  to the same SCI lineage. Ordinary `sci/fork` still does not implicitly copy
  running continuations.
- Interpreter bindings are scoped to their world. Managed asynchronous
  callbacks convey and restore both the selected world and binding frame.
- Writes before the first fork have ordinary SCI/Clojure mutable behavior.
  The first fork materializes the primary values into dense slots; later
  writes update the selected world's slots.
- A fork never waits for an evaluation. Evaluation takes no world lock; a
  fork excludes only the world's slot writers, for the length of its copy
  (no user code runs inside that section), and may also be called from
  inside an evaluation of the same world. The child gets a cut between
  individual publications: `(do (def a 1) (def b 2))` can fork as "a only",
  but a single def, namespace, type data or method publication is never
  torn, and every handle reachable in the child has its own slots. A
  `deftype`/`defrecord` is several publications (its type data, its factory
  Vars, each built-in method), so a fork while one is being evaluated can
  see the type defined with its factory still unbound or some of its
  methods not yet installed. A delay or lazy
  sequence still being realized forks as pending. A JVM Future held in the
  world forks by its state when the copy reads it: a trusted Future
  (exactly `FutureTask` or `CompletableFuture`, or one from
  `clojure.core/future` whose delegate is one of those) that is done is shared with its value, failure or
  cancellation; a pending one, or any other Future (its `isDone` is host code
  and is never called), forks as a completed future whose `deref`/`.get`
  throws an ex-info with ex-data `{:type :sci/forked-future}` (`realized?`
  and `future-done?` true, `future-cancelled?` false). The parent's task
  keeps running; nothing is waited for or re-run. Host futures are not part
  of the consistent cut: task completion is not a SCI write, so each Future
  is classified at its own moment during the copy, and two related Futures
  can fork as a combination they never had at one instant. ClojureScript has no future (`future` is a JVM addon);
  a JS Promise in a world cell is still rejected. Host `Forkable` callbacks run after the copy and must tolerate
  their source being mutated concurrently.
- `retire!` closes a world at once: new evaluations, host accesses and forks
  are refused, while evaluations already running in it (also the caller's own)
  finish against it. When no evaluation is left in it (counted per world),
  its cells and caches are cleared; the closed world itself stays as the home
  of Vars it defined, so access through them keeps failing as retired.
- An atom, delay, promise, multimethod or instance with mutable fields keeps its
  value in the world. On the JVM the value is released in all related worlds
  once the program has dropped the object everywhere: when an evaluation ends,
  while one makes many such objects, or at `release-dropped!`. An object that
  its own value refers to, such as an atom that contains itself, stays until
  its worlds are gone.

## Host cooperation

SCI cannot infer how arbitrary host objects should branch. Host types can
implement `sci.fork/Forkable`; its `fork-value` method determines the value
stored in the child world. SCI calls the method once per identical value during
one fork and preserves aliases to its result.

| Resource class | Fork behavior |
|---|---|
| Immutable or persistent value | Share it by returning `this`, or leave it unclassified |
| Duplicable application state | Return an independent copy from `fork-value` |
| Deliberately shared external resource | Return `this` |
| Affine or movable authority | Reject the non-destructive fork, or keep authority outside the SCI value world |
| Prohibited resource | Throw an explanatory exception from `fork-value` |

An embedding that lets interpreted code construct a new, independent SCI
interpreter should perform that construction through
`sci/with-detached-context`. This temporarily leaves the caller's selected
world and dynamic binding frame, runs the supplied host thunk, and restores the
caller afterwards. Evaluating an existing SCI context recursively does not need
this boundary; it is specifically for creating a separate context lineage.

Stable SCI Vars used directly by host code select the context in which they
were created. Use `sci/call-with-context` to select a particular descendant
before dereferencing or mutating an inherited Var. A Var deliberately installed
in unrelated interpreter lineages has no unambiguous implicit home and likewise
requires this explicit boundary. `sci/alter-var-root`, `sci/alter-var-meta!`,
and `sci/reset-var-meta!` preserve this selection on all supported targets;
the latter two are the portable host APIs because native ClojureScript
metadata operations can bypass SCI's world slots.

Only values directly stored in world cells are inspected. A host container that
holds mutable children must implement the protocol and copy its own graph.
Unclassified values retain the compatibility behavior of being shared, except
for known affine or mutable host primitives that SCI can identify safely.
Direct host atoms, refs, agents, volatiles, multimethods, transient
collections, lazy sequences, pending host delays, Promises, and known consuming
or external resources are rejected unless an explicit policy handles them. A
realized host Delay may be shared because its lifecycle is immutable; a JVM
Future forks by its state at the cut (see above). Mutable Java collections and common atomic/synchronization
holders are rejected as well; Clojure persistent collections are unaffected.

`sci/init` and the two-argument `sci/fork` also accept `:fork-fn`, a legacy
one-argument fallback applied to unclassified values stored in world cells. It
may copy application-owned state and should return immutable values unchanged.
The per-fork identity memo applies to protocol, callback, and built-in copying,
so identical direct cell values are transformed once and remain aliases in the
child.

SCI-owned stable handles remain world-selecting when captured by interpreted
closures, including mutable SCI deftype instances. Arbitrary mutable host
values hidden in a host closure or container are not reflectively discovered;
wrap them in a `Forkable` handle before capture. On CLJS, an instance visible
only through an opaque closure also retains its creation native-protocol
prototype, although its managed mutable fields remain fork-local. Its native
protocol methods (and those of `assoc`/`merge` copies of a record) are
therefore those of the world that constructed it, even in a world that
overrides them; a fork re-points instances held directly in world cells to
the child's prototype. The retirement rule still applies to what runs: a
method made in a retired world runs in an open related world, as any
interpreted fn does, and is refused on host calls once the type's home is
retired.

Keys shared across worlds (host maps, persistent maps held in several
worlds) need equality and hashes that stay the same in those worlds,
including any state their `hashCode`/`equals` read: a map keeps the hash it
computed at insertion, so a child that changes a Var a key's `hashCode` reads
no longer finds the entry.

An embedding that replaces a world by a promoted fork (staged replacement)
routes its host operations on inherited Vars and SCI type instances through
`sci/call-with-context` with the context it currently selects, switches that
selection to the promoted fork, then retires the old world. Host calls that
bypass the selected context follow the type's or Var's home and are refused
once it is retired.

## Current boundary

Var roots, metadata, and watch maps; namespace metadata and loaded-library
state; all logical SCI atom state; SCI-created volatile values and delays; SCI
type descriptor data; and JVM/CLJS SCI multimethod tables, preferences, and
dispatch caches are fork-local. On the JVM, the methods a SCI type implements
for built-in interfaces (`IDeref`, `IFn`, `IAtom`, `Object`, `Inst`, ...) are
part of its type data and therefore fork-local too. As for a Var, a call on
an instance uses the type's definition in the world it runs in when that
world has one; code in a world without it (a parent or sibling of the
defining world) and host calls use the definition of the type's home, the
world that evaluated the `deftype` (analysis only declares a type). A change
from a world without the definition copies it first (on CLJS including the JS
prototype), so it never alters another world's type. Once the home is
retired, user methods are refused with the retired error (an instance used as
a host map key must not outlive its type's home), printing falls back to the
default form without calling user code, and record `hash`/`=` stay
field-based. Scope of that guarantee: user printers (`print-method`, pprint
dispatch, CLJS `IPrintWithWriter`) write straight to their destination (as
upstream) with the home admitted, so they fall back only when the home is
already retired; a refusal they meet afterwards (a mutable field managed in
a retired world, a method made in one) propagates. The built-in `#object`
form falls back on any retirement refusal met while it is built. `print-dup`
of SCI instances and the CLJS host-call JIT gap (fork-state-audit) are
outside the guarantee. Only evaluating a `deftype` defines a type in a world;
registering an existing type in a context (`:namespaces`, `merge-opts`) does
not, and a world's own definition counts also before a home is elected. ClojureDart's exact-dispatch SCI multimethod
tables are fork-local as well. SCI deftypes that declare mutable fields route
their persistent field map through a managed world slot, so state diverges
even when an instance is captured by a closure or nested in a persistent
container. Immutable-field types retain direct storage.
On the JVM, SCI-created promises are fork-local as well. SCI's `memoize` uses a
fork-local atom for its cache. Effects performed by any watch are ordinary user
capabilities and are not made reversible automatically. JVM/JavaScript
SCI-owned lazy continuations and core producer caches are fork-local; see
[managed laziness](managed-laziness.md) for support boundaries and the
embedding application's `sci/retire!` lifetime obligation. Nested mutable host
objects and effects outside SCI still require application cooperation.
Direct host lazy sequences are rejected rather than silently sharing their
realization cache. CLJS native-protocol
prototypes are cloned with Type data before child deftype/record values are
copied, so later child extensions do not change the parent's instances. A
transient collection directly stored in
world state is rejected as affine by default; an explicit `:fork-fn` can
instead impose an application-specific copy, share, or rejection policy.
Directly stored JVM arrays and CLJS JavaScript arrays are shallow-copied by
default with aliases preserved. Known unmanaged host reference primitives are
also rejected by default, requiring `Forkable` or `:fork-fn` cooperation.

On the JVM and CLJS an SCI-created atom is now a dedicated `SciAtom`, not the
host's concrete `clojure.lang.Atom`/`cljs.core.Atom` class. It implements the
normal dereference, atom, metadata, validator, and watch protocols, but code
that tests the host concrete class observes this intentional representation
difference. The split is necessary for one stable identity to select different
state in different worlds. Value commits and validator replacement use an
optimistic validate-and-verify protocol per stable atom, so a validator cannot
be installed concurrently with a value it rejects and user validators run
without holding atom or world commit locks. Backing-array growth uses a
separate read/write gate on the JVM: steady-state commits to unrelated slots
remain concurrent while a resize cannot lose a concurrent mutation.

SCI-created multimethods use the same representation tradeoff on JVM and CLJS:
the stable `SciMultiFn` handle selects a fork-local host dispatch engine. SCI's
`methods`, `get-method`, `prefers`, `prefer-method`, `remove-method`, and
`remove-all-methods` accept both SCI and native host multimethods, while host
code that tests specifically for the concrete host `MultiFn` class can observe
the difference.

ClojureDart has no host hierarchy/cache engine to clone. Its stable
`SciMultiFn` instead routes the persistent exact-dispatch method map through a
dense world slot; built-in runtime multimethods created outside an SCI world
retain their process-global tables.

SCI delays also have stable interpreter-owned identity. Forking a pending delay
creates an independent pending realization in the child; forking a completed
delay inherits its cached value or exception according to the host's delay
semantics. In particular, JVM Clojure caches a thrown exception while
ClojureScript leaves that delay pending and retryable. The JVM `promise`
follows the same world split: a delivered value is inherited, while a pending
child receives an independent delivery state and no source-world waiters. Its
shared wake-up monitor is only a scheduling signal: a waiter always rechecks
the state of its own world. Host code that tests for the concrete host delay
or promise class can observe these representation differences.

Forking is O(the lineage's allocated logical slots); unused backing-array
capacity is not copied. Slot reads and writes are constant time. This
intentionally favors the common
case where reads and mutations greatly outnumber forks. A page-level
copy-on-write representation remains a possible next step if workloads with
large worlds and frequent forks justify its extra read/write indirection.

Self-describing SCI state handles are held weakly by the lineage registry. A
fork sweeps the source world's slots for handles that have become unreachable,
so an abandoned local atom does not retain its last value, metadata, validator,
or watches indefinitely. Slot numbers and array capacity are not currently
reclaimed; sweep bounds retained payloads but does not yet reduce the cost of
forking a lineage that allocated many short-lived handles. A value or watch
that refers back to its own atom also forms a world-to-value ownership cycle
and cannot be discovered by the weak-handle sweep alone.

See [Forkable runtime state audit](fork-state-audit.md) for the dynamic-binding
model, stateful primitive inventory, observed isolation gaps, and proposed
implementation order.

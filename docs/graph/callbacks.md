# Callbacks

Source: `superstructure/generic/graph/{CallbackInterface,CallbackArgumentSpec,CallbackMethodSpec,AccessSpec,CallbackInterfaceRegistry,CallbackStateBinding,CallbackMethodBinding}.F90`,
containers `CallbackArgumentSpecMap`/`AccessSpecMap`/`CallbackMethodSpecMap`/
`CallbackInterfaceIdInterfaceMap`/`CallbackServiceNameIdMap`/
`CallbackMethodAttachmentMap`. Wiring lives in
`superstructure/generic/GraphBuilder_CallbackWiring_smod.F90`.

## No special node type

A callback State is an ordinary `StateItemNode` holding a `STATE`-kind
`GraphStateItem` — real ESMF State with attached methods via
`ESMF_MethodAdd`/`ESMF_MethodExecute`. No special `GraphNode` subclass.

## Concepts and where they live

| Concept | Module | Role |
|---|---|---|
| `CallbackInterface` | `CallbackInterface.F90` | reusable contract: argument name → `CallbackArgumentSpec`, method name → `CallbackMethodSpec`. Carries **no** service-name field — that's the registry's key, not a duplicated field. |
| `CallbackArgumentSpec` | `CallbackArgumentSpec.F90` | one declared argument of an interface |
| `CallbackMethodSpec` | `CallbackMethodSpec.F90` | one method's argument-access declarations: argument name → `AccessSpec`. Lets one argument shared across methods carry a different access mode per method (e.g. PassiveTracer's `tracers` is OUT in `get`, IN in `put`) |
| `AccessSpec` | `AccessSpec.F90` | general MAPL access-mode classification (not callback-specific) — introduced for `MethodGraphNode`'s own argument declarations, reused here unchanged |
| `CallbackInterfaceRegistry` | `CallbackInterfaceRegistry.F90` | the one shared, cross-`ComponentGraph` lookup for `CallbackInterface` values, keyed by service name / `CallbackInterfaceId` |
| `CallbackStateBinding` | `CallbackStateBinding.F90` | one callback State's realized contract: which interface, its `StateItemNode`'s `NodeId`, argument→member `NodeId` map, method→attachment map |
| `CallbackMethodBinding` | `CallbackMethodBinding.F90` | the method-level binding: only the invoked `MethodGraphNode`'s `NodeId`. Nothing of the Invoker's is wired into a member, so it stores no get/put endpoints and no put network |

## CallbackInterfaceRegistry: singleton, hidden behind wrappers

A private module-level singleton (`CallbackInterfaceRegistry.F90:46`),
never exposed directly — only four public wrapper procedures:
`register_callback_interface`, `get_callback_interface`,
`get_callback_interface_by_name`, `lookup_callback_interface_id`.
Rationale: callback interfaces must be shared across every
`ComponentGraph` in a hierarchy; threading a pointer down from a root
owner is awkward, so a keyed/wrapped singleton is used instead (same
"narrower wrapper procedures hiding a singleton" idiom as
`HierarchyRegistry` — see `hierarchy-and-component-graph.md`).
`register_callback_interface` rejects a duplicate service name,
leaving the original registration unchanged.

## In place: the Invoker works on the server's own State

This version supports one case, the known GEOS use: the callback's
members are on the Invoker's grid and in the Invoker's units, and the
Invoker works on them **in place**.

- The Invoker gets the server's own composite `ESMF_State` (an
  `ESMF_NamedAlias` of it) from `%current()%get_state()` and reads and
  writes its members directly. A member owns its storage: an `alias:`
  member is the owner's INTERNAL Field itself, and a plain member is a
  Field the framework creates for that member alone, with its own Info.
  Two servers therefore never share a member's Field or attributes.
- Nothing of the Invoker's is wired into a member. The forward network has
  no edge whose target is a member, and no per-method put network exists.
  The one callback edge is `collection -> import`
  (`resolve_callback_destination`), which lets the import count as
  satisfied.
- `%execute(method)` runs only the procedure the server attached to its
  State. Data moves because the Invoker and the server touch the same
  storage, not because anything is pulled or copied.
- A grid or units difference between a member and the Invoker is a fatal,
  named error at connect (see the compatibility check below).
  Cross-grid and cross-units callbacks are not supported yet.

*Removed:* `provides:`/`receives:` on the Invoker's import, the
Invoker-side copy, provider maps, per-method put networks, the pull of get
arguments and the advance of put arguments, and `wire_callback_argument`.
`provides:`/`receives:` are now a parse-time error. The transforms
(`SnapshotTransform`, `WeightedDeltaBackTransform`,
`ConservativeColumnFillTransform`) remain, stand-alone and unwired, for the
later cross-grid design: an Invoker-side copy on its own grid, filled and
drained by per-method networks whose last transform writes into the
owner's Field.

## Handler / Invoker

- **Handler**: owns a callback State and its attached implementation.
- **Invoker**: calls an attached method on a callback State it does
  not own.

These terms are kept deliberately (see `open-questions.md`) because
"service provider" framing breaks on real examples: in one case (DYN
invoking Advection) the invoker does not own/provide the data; in
another (Aerosol) the same component both handles callbacks *and*
provides the science.

## Graph-only wiring

Callbacks are wired by the graph alone (design.md decision 25). The legacy
connection layer (`SimpleConnection`, `MatchConnection`,
`ReexportConnection`, and through them `StateClassAspect%connect_to_export`)
does nothing, at activate or connect, for a connection whose destination
import or source export declares a `callback_interface`. It finds such items
with `StateRegistry%declares_callback`, which is true when any spec in the
family at the virtual point carries the flag. Only the primary
`StateItemSpec` of a variable that declares a `callback_interface` carries
it; extensions made later do not. All other connections are unchanged.
When the graph is not populating the user States (the default registry
mode), nothing wires such a declaration, so advertising each one logs a
warning on the component's logger, from the root process only.

In practice: a Handler need not be named like the import it feeds; a
callback import can be declared in YAML (a FIELD item; give it
`vertical_dim_spec: NONE`, since nothing else fills its stagger) or in
Fortran as a STATE item; and one import can be fed by any number of
connections. `all_unsatisfied: true` on a callback import collects every
Handler of `src_comp` that matches the interface.

## Wildcard aggregation

A wildcard callback connection (one Invoker destination, N Handler
sources matched by **regex** against the flattened qualified-export
namespace — not glob; adopting existing legacy-application precedent)
is resolved entirely inside `GraphBuilder`
(`GraphBuilder_CallbackWiring_smod.F90`), not in the graph core: match
at wiring time (once sibling/descendant advertisement is complete),
validate each match against the named `CallbackInterface`, build the
destination collection State + `NamedAlias` members, register as a
normal `StateItemNode`, and bind each match as a member of the collection.
The only graph edge is `collection -> import`; no edge goes into a member.
The **collection** (not each
individual match) is what gets exposed as a public port, if visibility
further up the hierarchy is needed.

A literal `src_name` (no regex metacharacters) aggregates too, by a
different rule, **through re-export, not a subtree search**: "same-named
Handlers merge through re-export" (design.md decision 21) — a bare
connection name means an export of `src_comp` itself, as in legacy, with
re-export staying the sole control over what a parent makes visible at
each level. For a literal `src_name` on a callback-interface import, the
candidates are exactly the exports *of `src_comp` itself* under that
name:
- one of `src_comp`'s own direct exports (not a descendant's) whose
  *declared callback name* (`VariableSpec%get_callback_declared_name()`
  — its own `short_name`, unless a template expansion sets
  `callback_declared_name` to a different name all its instances share)
  equals `src_name`, in addition to the exact-qualified-name match (so an
  undeclared Handler at `src_comp` itself, matched by shape alone, is
  still a candidate);
- any export, at any depth, whose real `NodeId` is registered under a
  port named `src_name` in `src_comp`'s own export-port table — i.e.
  every source a `ReexportConnection` has merged under that name.
  `reexport_one` (`GraphBuilder_ConnectionResolution_smod.F90`) normally
  fails when a re-export's destination name is already taken by a
  different node ("Re-export destination already exists"); when both the
  already-taken export and the new source are callback exports that
  declare the *same* `callback_interface_id`, it adds the new source as a
  second export port under that name instead of failing. A name merged
  this way and then re-exported one level further carries every source
  along (`reexport_one` collects every node registered under the source
  name, not just the first).

There is no search of `src_comp`'s descendants by bare name: a
descendant's export reaches a plain `src_name` only via an explicit
re-export. An undeclared look-alike below `src_comp` is reachable only
by an explicit path or a regex. A **plain (unqualified)** `src_name`
with zero matches *and* zero rejected candidates — no Handler of
`src_comp` itself under that plain name, whether its own export or
merged in by re-export; a Handler that exists somewhere below
`src_comp` but was never re-exported is indistinguishable, from
`src_comp`'s own export-port table, from one that does not exist at
all — resolves to an empty collection (the Invoker loops zero times
over it), rather than staying an unresolved import. If a candidate
existed and was rejected (wrong interface, or declared but
non-conforming), **or if `src_name` is an explicit `/`-qualified
path** (even one with zero matches and zero rejected candidates), the
import stays unresolved, the same way a regex `src_name`'s zero-match
case always stays unresolved (bubbling either up to the parent is a
plausible fix) — an explicit path that resolves to nothing is a typo
or a stale reference, not "no Handler". Implemented in
`resolve_callback_import` (`GraphBuilder.F90`); the resolved-vs-unresolved
exception is one shared predicate, `callback_zero_match_is_empty`, used
by both
`check_one`/`connection_pt_pair_resolves`
(`GraphBuilder_ConnectionResolution_smod.F90`).

## Production binding and the compatibility check

`resolve_callback_destination` (`GraphBuilder_ConnectionDestinations_smod.F90`,
CONNECT phase, same pass as ordinary connection resolution) is the
production call site. Once per match against the Invoker's wildcard
collection, `build_callback_bindings_for_match`
(`GraphBuilder_CallbackWiring_smod.F90`) runs three steps:

1. `build_callback_state_binding` binds each interface argument to the
   matched State's member `NodeId` and attaches an `EsmfStateMethodInvoker`
   to every method. An optional argument the server State omits is
   skipped; a required one missing is an error.
2. `check_callback_members_compatible` compares every bound member with the
   Invoker (below).
3. `build_callback_method_binding` registers one `MethodGraphNode` per
   interface method, declaring and binding each present argument so the
   method node can run on its own, and returns a `CallbackMethodBinding`
   holding the method node's id. No edge is added to the graph.

**Compatibility check.** For each bound member,
`check_callback_members_compatible` builds a probe `VariableSpec` that
carries only the Invoker component's geometry and, when the interface
argument declares a concrete unit (not a `$` placeholder),
that unit (`VariableSpec%make_compatibility_characteristics`), and runs
`resolve_characteristics` against the member's descriptor. A kind present
on one side only is not compared, so an interface that declares no unit
compares only geometry, and the code names no characteristic kind. A
difference fails CONNECT with a message naming the argument, the Handler,
the Invoker and the differing kinds, ending "cross-grid/units callbacks
are not supported yet". A DEFERRED kind that the Invoker side also carries
(geometry; units when the interface declares one) is fatal, naming the
kind, and so is a conflict. Units compare as strings, so equivalent
spellings (`1` and `kg kg-1`) mismatch. If the Invoker component has no
geometry yet, no geometry is compared (logged at debug level).

**Unattached methods.** A method the interface declares but the server did
not attach is a no-op in `EsmfStateMethodInvoker`. It logs one warning per
State and method, because a typo in a method label is otherwise silent. A
"must attach" flag is a later option.

**Many Invokers per server.** Each Invoker has its own collection node,
method bindings and method nodes, all executing on the same server State,
so Invokers run one after another: each invoke updates the tracer and a
later invoke sees it. Concurrent components would need a fence; not now.

A callback wiring failure is fatal in every graph mode. `resolve_callback_destination`
registers the collection's `CALLBACK_COLLECTION:` reuse entry and its
forward edge only after every binding succeeded, so a failed binding
leaves no resolved-looking import. `graphbuilder_resolve_connections`,
given `callback_failures`, records each failed callback import (component,
item, and the contract-violation report) and continues; `run_connect_hook`
returns them and `initialize_accept_transfer` fails the phase with one
message per import, as it does for expression problems. Each step of
`resolve_callback_destination` (match, materialize, per-member binding)
sets its own report naming the step and the matched member; a deeper
step's own message is only in the error log. Only declared Handlers and
binding failures are fatal: an undeclared non-conforming candidate is still
skipped and reported as an unsupported-characteristic warning. Detection at
activate time (`check_unsatisfied_imports`) is advisory and only warns;
CONNECT is where the failure is fatal. The other connect-hook steps still
only log warnings.

The resulting bindings are stored in a `CallbackMethodBindingMap`
(`graph/containers/CallbackMethodBindingMap.F90`) field,
`callback_method_bindings`, on the collection's own `StateItemNode`
(not on each member), keyed by
`callback_method_binding_key(member_qualified_name, method_name)` —
compound string key, same keying style as `GraphBuilder.F90`'s
`item_key()`. `CallbackMemberHandle%execute` looks a matched member's
bound methods up there.

**Realization.** A member always owns its storage. `realize_callback_member`
(`GraphBuilder_CallbackRealization_smod.F90`) makes a plain member's Field
with `materialize_field_extension`. An alias member is the owner's INTERNAL
item, which must already be materialized: realization fails with a message
naming the member if it is not (INTERNAL items are allocated before the
composite that aliases them). It looks for no predecessor in the forward
network, so
realization order between a server and its Invoker does not matter.
`fill_callback_collection` inserts `MAPL_NamedAlias(member_state)` of the
server's composite State, which shares storage with it, so what the server
inserts later is seen.

**Several connections, one collection.** An import has one collection, built
by the first connection that resolves and extended by each later one
(`extend_callback_collection`); `resolve_callback_destination` keeps one
reuse entry per connection source (`CALLBACK_COLLECTION:<import>|<src_comp>|<pattern>`),
so a repeated resolve adds nothing. A member name already in the collection
fails ("collection already holds a Handler named ..."): the same Handler
reached by two connection shapes that produce one key (for example a `<self>`
connection naming `CHEM/DU/cb` and a `CHEM/DU` connection naming `cb`) is
rejected, not merged. Connections to one import should reach each Handler
one way.

**Nested collection members.** `fill_callback_collection` nests each member
by component path (`add_member_at_path`): the collection holds substate
`OWNER_A`, which holds the server State `MIXING_CB`, and
`ESMF_StateGet(collection, 'OWNER_A/MIXING_CB', ...)` finds it. A member
with no path stays flat. An empty path segment fails with a message
(`add_member_at_path`), and so does a member name that is the leading path
of another ('DU' next to 'DU/cb'; `check_callback_member_paths`). The graph-side names (iterator, handle,
method binding keys) are `callback_member_key`: `<src_comp>/<qualified
name>`, unprefixed for `<self>`.

## Invoker-side execution: iterating a collection and invoking a method

`begin_callback_collection(this, import_short_name, rc)`
(`GraphBuilder_CallbackExecution_smod.F90`) is the Invoker's entry point:
given its own `OuterMetaComponent` and the short name of a callback
IMPORT, it returns a `CallbackCollectionIterator` over that import's
matched Handler members, reusing the resource-index/reuse-entry lookup
chain `resolve_callback_destination` already built for it at CONNECT
(`'CALLBACK_COLLECTION:' // <import NodeId>%to_string()`).
An IMPORT with no resource index yet, or no reuse entry (never matched
by a connection), yields a zero-member iterator rather than an error —
an unresolved callback import is reported elsewhere, not here.

The iterator is advance-first, like a Fortran `do` loop: a freshly built
iterator sits "before first". Call `%advance()` once before trusting
`%done()` or calling `%current()`; `%current()` before any `%advance()`,
or once `%done()` is true, is a caller-ordering bug and fails loudly
(`_ASSERT`) rather than indexing past the collected member-name list.
Member names are collected once at construction into a `StringVector`
(the same collect-first idiom `GraphBuilder_CallbackRealization_smod.F90`
uses for its own `StateItemMemberMap` walk): the iterator must stay
valid across the caller's whole loop, including intervening `%execute()`
calls, so it cannot hold a live `StateItemMemberMap` iterator into a map
later code could in principle touch again.

One iterator "member" is one matched Handler, not one interface
argument: `StateItemMemberMap`'s keys are `callback_member_key`, the
matched export's qualified name with the source component's name in
front (`OWNER_A/MIXING_CB` for a Handler of component `OWNER_A`; the
qualified name alone when the connection's source is `<self>`, e.g.
`HANDLER/cb`/`HANDLER2/cb` for a regex that matches two children), not an
argument name like `quantity`.

`%current(rc)` returns a `CallbackMemberHandle`: the server's own composite
`ESMF_State` (`%get_state(rc)`, the State the Invoker reads and writes in
place), the member's qualified name (`%get_member_qualified_name()`), the
Invoker import's callback interface id (`%get_interface_id()`), and enough
of the collection node's own `CallbackMethodBindingMap` to invoke one
bound method by name. `%execute(method, rc)` builds the same
`callback_method_binding_key(member_qualified_name, method)` already
bound at CONNECT (`resolve_callback_destination`), looks it up on the
collection node, fails loudly on an unknown method (before anything
runs), and otherwise calls `invoke_callback_method`, which runs the method
node once. The method body works on the server's State, so there is no
get or put direction to move: an Invoker that writes a member in place
has written the owner's storage, and the next Invoker sees it.

Before the first method runs, `%execute()` checks the member's State
against the Invoker import's interface (looked up by `%get_interface_id()`;
no check when the import declares none) with
`check_callback_state_conformance`. A State that does not conform fails
with the report (interface, version, Handler, State and one line per
violation) before the method runs, and the failure is not remembered, so
the next `%execute()` or request fails again. A conforming State is marked
checked for that Invoker's interface and is not checked again against it.
`%check_conformance(rc)` on the handle requests the check explicitly, and
`%check_all(rc)` on the iterator does it for every member of the collection
(each at most once, whatever the iterator's position, without advancing it);
it fails once with the reports of all non-conforming members, a blank line
apart. The check is lazy so a
Handler can set its attribute values in its own user initialization, after
the State is realized. The Handler's name and the checked flag live in the
callback State's Info (`/MAPL/callback/handler`, and one flag per Invoker
interface id under `/MAPL/callback/checked/`). A State is checked at most
once per interface, so a second Invoker whose interface differs is checked
too.

## Open items

See `open-questions.md`: Handler/Invoker term choice (low-stakes), and
distinguishing ESMF placement (`StateIntent`) from callback-role
semantics without overloading `StateIntent` itself.

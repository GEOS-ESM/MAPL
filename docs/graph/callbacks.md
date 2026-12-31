# Callbacks

A callback lets one component (the **Invoker**) call a procedure that
another component (the **Handler**) attached to a State the Handler
exports, and lets the Invoker work on the Fields in that State, under a
written contract that MAPL checks.

This file describes the callback code in
`superstructure/generic/graph/callback/`, the callback parts of
`superstructure/generic/GraphBuilder*.F90`, and the test tools in
`gridcomps/callback_test/`. For how to write the registration file and what
its error messages mean, see the
[user guide page](../user_guide/docs/callback_registration_file.md).
`GLOSSARY.md` maps legacy terms to graph terms.

## Overview

### Two patterns

A callback is used in one of two ways, and a contract belongs to one of
them.

- **Offer data.** The Invoker works on the Handler's Fields in place. The
  Handler's `get` and `put` are hooks: they make the Fields current before
  the Invoker reads them and take the result afterwards. The example is
  `turbulent_mixing` below.
- **Request a computation.** The Handler's attached procedure does the
  work, and the Invoker only asks for it. The Invoker never touches the
  Field data. The example is `scale_field`
  ([worked example](#worked-example-scale_field)); the aerosol optics
  call that GEOS radiation makes into GOCART has this shape.

**The Invoker coding rule: always call `execute` for each method the
contract defines.** The framework cannot tell the Invoker whether a Handler
attached a method, and the Invoker cannot know that a Handler's
characteristics match its own, so a Handler's hook may be doing conversion
or other work. A contract therefore has no `required:` flag on a method
(a Handler with no work to do in a method says so by attaching
`MAPL_NOOP_METHOD`). MAPL attaches a failing default to every declared
method, so a method no Handler attached makes the call fail, naming the
State and the method.

### Words used here

- **Handler**: a component that owns a *callback State* and attaches
  procedures to it. (The component that serves the request.)
- **Invoker**: a component that calls those procedures on a callback State it
  does not own. (The component that makes the request.)
- **Callback State**: an ordinary `ESMF_State` the Handler exports. Its
  *members* are state items (a Field, a FieldBundle or a State, as the
  argument's `kind` says), one for each *argument* of the contract that the
  Handler provides; an optional argument may be absent. (Handler declarations
  in YAML support Field members only today.) Its Info holds attribute
  values. The Handler attaches its procedures to it by name
  (`ESMF_MethodAddReplace`, wrapped by `StateAddMethod`), for example `get` and
  `put`.
- **Contract** (also *callback interface*): the written description of what a
  callback State must hold and what the Invoker may call. A contract's
  "arguments" are named State items (the members of the callback State), not
  Fortran arguments: every method has the one form `subroutine m(state, rc)`
  and finds its data in the State. It has a name and a
  version, for example `turbulent_mixing` version 1. Contracts are not
  written in Fortran. They are read from one YAML file, the *registration
  file*, at program start.
- **Collection**: the State the Invoker gets for one callback import. It
  holds the callback States of every Handler the import was connected to.
- **The graph**: MAPL3's internal record of every import, export and
  internal item, and of what feeds what. A Handler's callback State is one
  more item in it; nothing about callbacks is a special kind of graph node.

### One example: `turbulent_mixing`

GEOS wants one component (turbulence) to mix tracers that many other
components own (dust, sea salt, ...). The owners do not know how to mix and
the mixer does not know what tracers exist. The contract `turbulent_mixing`,
as the test copy `gridcomps/callback_test/callback_interfaces_geos.yaml`
writes it (GEOS owns the real contract; its registration file,
`geos_callback_interfaces.yaml`, lives in the GEOS_FieldDictionary
repository; MAPL defines no `turbulent_mixing` service), says:

| Part | What it declares |
|---|---|
| arguments | `mixed_quantity` (3-D field, required), `air_mass` (3-D, required, the mass weight of `mixed_quantity`), `dry_deposition_velocity` (2-D, optional) |
| methods | `get` (runs before the Invoker mixes; `mixed_quantity`, `air_mass` and `dry_deposition_velocity` are `out` of the Handler), `put` (runs after; `mixed_quantity` is `in` to the Handler) |
| attributes | `mix_like` (required: `heat`, `moisture` or `momentum`) and `bottom_boundary` (default `neumann_homogeneous`; also `neumann`, `robin`, `dirichlet`), both set on the `mixed_quantity` member |
| rule | when `bottom_boundary` is `robin`, `dry_deposition_velocity` is required |

**Who declares what.**

- *Registration file* (named by `mapl: callback_interfaces`, default
  `callback_interfaces.yaml` in the run directory): the contract above, once
  per experiment.
- *Handler* (a dust component, say): an export named, for example,
  `MIXING_CB` that says `callback_interface: turbulent_mixing`, with
  `members:` that alias its own internal tracer and air-mass items. In its
  own initialize it sets `mix_like` (and `bottom_boundary` if it is not the
  default) on the `mixed_quantity` member's Info, and attaches `get` and
  `put`.
- *Invoker* (the mixer): an import, also declared `callback_interface:
  turbulent_mixing`.
- *Their parent*: an ordinary connection from the Handler to the Invoker's
  import. `all_unsatisfied: true` collects every Handler of the source
  component that fits the contract.

**What the Invoker calls.** In its run method the Invoker asks for an
iterator over its import (`begin_callback_collection`), optionally asks that
every Handler be checked (`check_all`), then loops: `advance`, `current`
(a handle on one Handler), `execute('get')`, read the attributes and Fields
from the handle's State and mix the tracer **in place**, `execute('put')`.
`execute` only runs the procedure the Handler attached. It moves no data,
because the Invoker and the Handler share the same Field storage.

**What MAPL checks, and when.**

1. At program start the registration file is loaded and validated.
2. At the connect phase of initialization, each Handler's *declared* members
   are checked against the contract (are the required members there, is each
   the right kind and dims). Then each member's grid is compared with the
   Invoker's, and, where the contract states a concrete unit for the argument,
   the member's units with that unit. Units that differ but convert give the
   Invoker a converted copy ([units conversion](#units-conversion)).
3. Before the first `execute` on a Handler's State (or at `check_all`), the
   *realized* State is checked: attribute values, allowed values, unknown
   keys, rules, weights, Field rank. This is lazy because a Handler sets its
   attribute values in its own initialize, after the State exists.

**What happens on a grid mismatch.** Suppose the Handler component `OWNER_X`
runs on a coarser grid than the mixer, `INVOKER`. At step 2, connect gives
the Invoker a regridded copy of each argument, and every `put` sends back
only the Invoker's change, weighted by `air_mass` and regridded
conservatively, so each owner column keeps its total; see
[regridded arguments](#regridded-arguments).

The tests that run this whole example from YAML are in
`gridcomps/callback_test/tests/Test_TurbulentMixingLifecycle.pf`, with the
component YAMLs in `gridcomps/callback_test/tests/lifecycle/`.

### What works today, and where

Callbacks run only in **graph mode with the graph filling the user States**.
A production run selects it with one key in the framework configuration:

```yaml
mapl:
  graph_mode: graph     # registry (default) | both | graph
```

`MaplFramework%initialize` reads the key right after it loads the
registration file and before any component exists. The value is the default
for every hierarchy created afterwards; a root component whose own hconfig
names `graph_mode:` overrides it for that hierarchy, and the children of a
hierarchy follow their root. Each hierarchy stores its own settings, so two
hierarchies in one process can run in different modes. The one value sets
three settings together (`mapl_GraphModeConfig_mod`):

| `graph_mode` | graph mode | graph fills the user States | extension Fields created |
|---|---|---|---|
| `registry` (default; also when the key or the `mapl:` section is absent) | registry | no | no |
| `both` | both | no | yes |
| `graph` | graph | yes | yes |

`both` runs the graph beside the legacy registry for comparison only; it
logs one warning line at initialization, and callback States do not exist in
it. Any other value fails initialization with a message naming the key and
the three allowed values. There is no environment variable. Graph mode
without the graph filling the States stays a test setup. The scenario tests
set the three settings of one hierarchy one at a time, through
`mapl_HierarchyRegistry_mod`.

Programs without a framework configuration, such as a unit-test executable,
stay in `registry` unless a root component's hconfig names a mode. In a
`registry` run, advertising a callback declaration logs a warning that
nothing wires it. The warning names the key to set. The registration file itself is loaded in
every MAPL program at initialization, graph mode or not. Only a program
driven by the Cap (`mapl_cap_create`) also reports it and freezes the
registry; a program without the Cap, such as a unit test, can still register
interfaces in code after loading.

## Source map

Source: `superstructure/generic/graph/callback/` (`CallbackInterface`,
`CallbackArgumentSpec`, `CallbackMethodSpec`, `CallbackArgumentOptions`,
`CallbackAttributeSpec`, `CallbackCallScalarSpec`, `CallbackRule`,
`CallbackInterfaceRegistry`, `CallbackRegistrationLoader`,
`CallbackStateConformance`, `CallbackContractViolation`,
`CallbackContractReport`, `CallbackAttributeAccess`, `CallbackStateBinding`,
`CallbackMethodBinding`, `CallbackValueType`), plus `graph/AccessSpec.F90`,
`graph/EsmfStateMethodInvoker.F90` and the gFTL containers in
`graph/containers/` (`CallbackArgumentSpecMap`, `CallbackMethodSpecMap`,
`CallbackAttributeSpecMap`, `CallbackCallScalarSpecMap`, `CallbackRuleVector`,
`CallbackInterfaceIdInterfaceMap`, `CallbackServiceNameIdMap`,
`CallbackArgumentOptionsMap`, `AccessSpecMap`, `CallbackMethodAttachmentMap`,
`CallbackMethodBindingMap`). Wiring and
execution live in `superstructure/generic/GraphBuilder_CallbackWiring_smod.F90`,
`GraphBuilder_CallbackRealization_smod.F90` and
`GraphBuilder_CallbackExecution_smod.F90`. Test tools, the test copy of the
GEOS registration file (`callback_interfaces_geos.yaml`) and the name
constants of its `turbulent_mixing` contract (`TurbulentMixingConstants`):
`gridcomps/callback_test/`.

| Concept | Module | Role |
|---|---|---|
| `CallbackInterface` | `CallbackInterface.F90` | the contract: version, summary, arguments, methods, attributes, call scalars, rules. Carries **no** service-name field; the name is the registry's key. |
| `CallbackArgumentSpec` | `CallbackArgumentSpec.F90` | one declared argument: kind, dims, optional, extensive, weight, units |
| `CallbackMethodSpec` | `CallbackMethodSpec.F90` | one method's access declarations: argument name → `AccessSpec`, plus per-argument options. One argument can carry a different access per method (`mixed_quantity` is `out` in `get` and `in` in `put`). |
| `AccessSpec` | `AccessSpec.F90` | general MAPL access-mode classification (`in`, `out`, `inout`), not callback-specific; reused here unchanged |
| `CallbackAttributeSpec`, `CallbackCallScalarSpec`, `CallbackRule` | same-named files | one attribute, call scalar, rule of a contract |
| `CallbackInterfaceRegistry` | `CallbackInterfaceRegistry.F90` | the one shared lookup for contracts, keyed by name or `CallbackInterfaceId` |
| `CallbackStateBinding` | `CallbackStateBinding.F90` | one Handler State's realized contract: which interface, the State's `NodeId`, argument → member `NodeId`, method → attachment |
| `CallbackMethodBinding` | `CallbackMethodBinding.F90` | the method-level binding: only the invoked `MethodGraphNode`'s `NodeId` |

A `NodeId` is the graph's handle for one node. A callback State is an
ordinary `StateItemNode` (the graph node for one state item) holding a
`STATE`-kind payload; there is no special `GraphNode` subclass for it.

## The contract

A `CallbackInterface` is built by `declare_argument`, `declare_method`,
`set_method_argument_access`, `declare_attribute`, `declare_call_scalar` and
`declare_rule`. The registration-file loader calls these, so a file gets the
same checks as code. Nothing in production code builds a contract by hand.

**Header.** An integer `version` of at least 1, a one-line `summary`, and an
optional `description`. The version is recorded and reported; nothing
compares versions.

**Arguments.** Each has a name and:

- `kind`: `field` (default), `bundle` or `state`. A `members:` YAML entry can
  only answer a `field` argument.
- `dims`: `xyz` (horizontal and vertical), `xy` (horizontal only) or `z`
  (vertical only). Required for a field. At realize time a field's rank must
  match (see Conformance).
- `optional`: default false. An optional argument the Handler leaves out is
  skipped everywhere.
- `extensive`: default false; true means a per-area quantity such as a mass.
- `weight_for`: names another argument that this one is the mass weight of.
  The weight must be extensive; the weighted argument must not be; the weight
  must be required whenever the weighted argument is.
- `units`: a concrete unit (`kg kg-1`), or `$<name>` for a placeholder that a
  Handler binds with `units: {<name>: '<unit>'}` on its member; every
  placeholder must be bound before the State is realized. Two arguments that
  name the same placeholder are linked.

**Methods.** Each method maps argument names to an access (`in`, `out` or
`inout`) and, optionally, options. The only option is `put_flavour` (`value`
or `delta`). It is stored and returned, but nothing reads it yet: in the
same-grid model the Invoker writes the member in place. Method names are the
interface's own (`get` and `put` are the convention, not built in). The
registration file requires at least one method per contract. The access
modes `in`, `out` and `inout` are informational today: nothing enforces them,
and nothing stops a Handler's procedure from writing an `in` argument. They
are what the later cross-grid wiring uses to decide which copies to make and
which deltas to apply back to the owner.

**Attributes.** Named values stored in Info under the shared namespace key
`/MAPL/shared` (`INFO_SHARED_NAMESPACE` in `utils/MAPL_ESMF_InfoKeys.F90`)
followed by `/<interface>/<attribute>`, for example
`/MAPL/shared/turbulent_mixing/mix_like`. `MAPL_InfoSetShared` and
`MAPL_InfoGetShared` add the `/MAPL/shared` part themselves, so a caller
passes `<interface>/<attribute>`; `MAPL_CallbackGetAttribute` does the same.
A key written without the shared namespace is not found by the accessors.

- `type`: `integer`, `real`, `logical`, `string`, or `list of <type>`. Real
  accepts 4-byte or 8-byte storage; integer and real are distinct and are
  read without conversion.
- `scope`: `member` (default; stored on the Info of the member of the
  argument named by `host_argument`) or `state` (stored on the callback
  State's own Info). A member-scoped attribute must name a host argument that
  is declared, required, and not itself a weight. A state-scoped one must not.
- `required` (default false; a required attribute cannot have a default),
  `default`, and `allowed` (strings and integers only; a default must lie in
  it).

**Call scalars.** Named scalars written into the callback State's own Info
just before a call: a `type` (no lists) and `written_by` (`invoker` or
`handler`). The writer is a convention for callers; the setter
`MAPL_CallbackSetScalar` checks the name and type but not who calls it.

**Rules.** "When attribute `a` has value `v`, arguments `x, ...` are
required." A rule names a declared attribute, a value legal for it, and only
declared *optional* arguments. A rule cannot test a list attribute. Rules
are one-directional: "`robin` requires a deposition velocity" says nothing
about a Handler that supplies a deposition velocity with another boundary.
That reverse check is the Invoker's own code (the test Invoker rejects a bound
`dry_deposition_velocity` the boundary does not use).

**Names.** No name in a contract may contain `/`, because `/` separates the
interface namespace from the attribute name in Info.

## The registration file and the registry

`CallbackRegistrationLoader` reads the registration file with ESMF HConfig.
`MaplFramework%initialize` calls `load_configured_callback_registration_file`
with the framework's `mapl:` section, so every MAPL program, a unit-test
executable included, loads it. Format, an example and the errors are in the
user guide page.

- **Path.** The `mapl:` key `callback_interfaces` names the file (a path
  string; `CALLBACK_INTERFACES_KEY`). A configured file that does not exist
  is an error at start-up: `Callback registration file not found at
  configured path (mapl: callback_interfaces): "<path>"`. With no key the
  loader reads `./callback_interfaces.yaml`
  (`DEFAULT_CALLBACK_INTERFACES_PATH`), relative to the current working
  directory, and that file may be missing (below). The key is a scalar
  today; a mapping form (for a CRC check against the generated name
  constants) can be added later the way `field_dictionary` grew one.
- **All or nothing.** Every entry is built and validated before any is
  registered. Loading stops at the first bad entry and registers nothing from
  the file. An error names the file, the interface, the key and, where a name
  was wrong, the legal names.
- **Missing default file.** Not an error. The registry is marked "no file". The error
  comes only when something looks up an interface and the registry is empty
  because no file was found: `no callback_interfaces.yaml found in <cwd>`. A
  file that was found, even an empty one, gets the generic "not registered"
  message instead.
- **Duplicates.** A repeated top-level interface name, or a repeated argument,
  method, attribute or call-scalar name inside one entry, is a load error.
  A repeated *scalar* key inside one entry (a second `version:`) is not
  detected: HConfig's by-key lookup silently returns the first one. The
  shipped file headers say so.
- **Freeze.** `mapl_cap_create` calls `freeze_callback_registry` and then
  `report_callback_registry` before `make_driver`, which is the call that
  runs the root `SetServices`. After the freeze every registration fails with
  `CallbackInterfaceRegistry: registry is frozen, cannot register interface
  <name>`. Without a Cap (a unit test) code may still register.
- **Startup report.** One log record per line, from the `MAPL` logger at info
  level: the file path, its CRC-32 and the number of interfaces, then one line
  per interface in sorted name order with version and summary.
- **Files in the tree.** The canonical GEOS registration file,
  `geos_callback_interfaces.yaml`, lives in the GEOS_FieldDictionary
  repository next to `geos_field_dictionary.yaml`. When that checkout has it,
  the top `CMakeLists.txt` installs it to `etc/` (the same rule, over the
  three mepo checkout layouts, installs the field dictionary). A run names it
  with `mapl: callback_interfaces`, or copies or links it as
  `callback_interfaces.yaml`. The files in MAPL are test-only and are copied
  into a test working directory by CMake: `callback_interfaces_test.yaml`
  (`toy_scaling`, `superstructure/generic/tests/`),
  `gridcomps/callback_test/callback_interfaces_geos.yaml` (the test copy of
  the `turbulent_mixing` contract, used to exercise the machinery) and
  `gridcomps/callback_test/callback_interfaces_scale_field.yaml`
  (`scale_field`). Hand-written name constants exist for each
  (`ToyScalingConstants`, in `superstructure/generic/tests/`;
  `TurbulentMixingConstants` and `ScaleFieldConstants`, in
  `gridcomps/callback_test/`); names stay run-time strings checked against
  the registry, and no code is generated from the file.

### The registry is a hidden singleton

A private module-level singleton in `CallbackInterfaceRegistry.F90`, reached
only through wrapper procedures: `register_callback_interface`,
`get_callback_interface`, `get_callback_interface_by_name`,
`get_callback_interface_name`, `lookup_callback_interface_id`,
`freeze_callback_registry`, `list_callback_interface_names`, the
`mark_callback_registry_*`/`is_callback_registry_no_file` pair,
`make_callback_registry_report`, and the test-only
`reset_callback_registry_for_testing`. Contracts must be shared by every
`ComponentGraph` in a hierarchy, and threading a pointer down from a root
owner is awkward, so a keyed, wrapped singleton is used (the same idiom as
`HierarchyRegistry`; see `hierarchy-and-component-graph.md`).
`register_callback_interface` rejects a duplicate name, leaving the first
registration unchanged, a name containing `/`, and any registration after the
freeze.

## Declaring a Handler and an Invoker

**Handler (YAML).** An export with `callback_interface: <name>` is a callback
State. `members:` maps each member name to an optional map of `alias:` (make
the member the Handler's own INTERNAL Field of that name; no copy), `units:`,
`dims:`, `vertical_dim_spec:` and `vertical_grid:`. An entry with no `alias:`
is a Field the framework creates for that member alone. Both kinds own their
storage: two Handlers never share a member's Field or Info. A member whose
name is an interface argument must answer a `field` argument. A key outside
that list is rejected at parse time. Nested composite members and
`template: true` (one callback State per matching internal item) have no YAML
form: a component must build a `VariableSpec` directly in Fortran, call
`%declare_member` on it, and submit it with `MAPL_GridCompAddVarSpec`. What is
missing is a dedicated high-level callback declaration API (task 5.2c). The
graph builds the State and inserts its members when the
graph populates the user States, and records the interface name and the
Handler's name in the State's Info.

**Invoker.** An import declared `callback_interface: <name>`. In YAML it is a
FIELD item and must say `vertical_dim_spec: NONE`, because nothing else fills
its stagger. In Fortran it is a STATE item:
`make_VariableSpec(ESMF_STATEINTENT_IMPORT, short_name=..., itemtype=MAPL_STATEITEM_STATE, callback_interface='...')`.
`provides:` and `receives:` on an import are a parse-time error: an Invoker
works on the members of the State it is handed.

An unregistered `callback_interface:` name fails with the registry's message
(`service name '<name>' not registered; registered: <sorted names>`).

## Conformance

Two stages, because a Handler cannot set attribute values until the State
exists.

**1. At connect (declaration level).** `export_conforms_to_interface`
(`GraphBuilder_CallbackWiring_smod.F90`) checks a matched export's *declared*
members: every required argument is present, each present member has the
declared kind, and a field has the declared `dims` (read from the member's
own horizontal spec and vertical info; a mirrored or unset spec is skipped
and a member with neither a horizontal nor a vertical dimension is reported
as having none). All violations are returned, not just the first. A
**declared** Handler (its export says `callback_interface:`) that fails is a
wiring error with the full report. An **undeclared** export that merely
matches by shape and fails is skipped and reported as an
unsupported-characteristic warning, as before.

**2. Before the first `execute` (realized level).**
`check_callback_state_conformance` runs on the realized `ESMF_State` and its
members' Info, with no graph dependency. It collects violations in a fixed
order: arguments (presence, kind, Field rank), weights (presence, geometry),
attributes (presence, type, allowed values), unknown keys under
`<interface>/`, and last the rules, so a rule whose attribute already failed
is never evaluated or reported. Details:

- Structural: extra members, extra attributes and keys under another
  interface's namespace are ignored. One procedure may serve several
  interfaces.
- A weight must be on the same geometry as the argument it weights. A missing
  required weight is reported as a missing argument ("the weight of ..."); an
  optional weight that is absent while the argument it weights is present is
  a weight error.
- Rank: with `g` the geometry's dimension count (2 for lat-lon, 1 for a mesh
  or location stream), `xyz` is rank `g + 1` with one ungridded dimension that
  is the vertical; `xy` is rank `g` with none; `z` is rank 1 with one. A
  field with no recorded vertical stagger gets the benefit of the doubt (only
  rank and ungridded count are checked). A field with any other ungridded
  dimension does not conform.
- Defaults: an absent optional attribute reads as its declared default, and
  the framework logs once per State and attribute, at info level on
  `mapl.generic`: `callback State '<state>' of Handler '<handler>': '<key>' is
  not set; using its default <value>`. A rule-required argument is never
  defaulted.
- The framework does not look at what the procedures do or whether the
  Invoker reads every bound argument. An Invoker that rejects a bound but
  unused argument must do it in its own code (the test Invoker does).

**Report wording.** One failure per callback State:

```
callback contract violation: interface '<name>' (version <v>), Handler '<component>', callback State '<state>':
  <one indented line per violation>
```

The violation lines are quoted in the user guide page.

**When, and how often.** `CallbackMemberHandle%execute` runs the check before
the first method on that State (skipped if the import declares no interface).
A State that fails is not remembered, so the next `execute` or request fails
again. A State that passes is marked checked for that Invoker's interface and
is not checked again against it. `%check_conformance(rc)` on the handle
requests the check explicitly. `%check_all(rc)` on the iterator does it for
every member, each at most once, without moving the iterator, and fails once
with all the reports, a blank line apart. The Handler's name and the checked
flags live in the callback State's Info (`/MAPL/callback/handler`, and one
flag per Invoker interface id under `/MAPL/callback/checked/`). A State is
checked at most once per interface, so a second Invoker whose interface
differs is checked too.

**Reading and writing attributes.** The Handler stores a member-scoped
attribute with `MAPL_InfoSetShared(cb_state, '<member>', '<interface>/<name>',
value)`; there is no `MAPL_CallbackSetAttribute`. `MAPL_InfoSetShared(state,
short_name, key, value)` writes to the Info of the *named item* (the Field
member), not to the State itself; without `short_name` it writes to the
State's own Info, which is where a state-scoped attribute and a call scalar
live. The Invoker reads with
`MAPL_CallbackGetAttribute(state, name, value, member=...)`, which takes the
interface from the name recorded in the State, rejects an undeclared name
(listing the legal ones), and returns the default for an absent optional
attribute. A string `value` must be a fixed-length character variable long
enough for the result. A Handler that reads a call scalar the Invoker wrote
has no accessor today: it calls `MAPL_InfoGetShared(state, key=
'<interface>/<name>', value=...)` with a hand-built key.

## Graph-only wiring

Callbacks are wired by the graph alone. The legacy connection layer
(`SimpleConnection`, `MatchConnection`, `ReexportConnection`, and through
them `StateClassAspect%connect_to_export`) does nothing, at activate or
connect, for a connection whose destination import or source export declares
a `callback_interface`. It finds such items with
`StateRegistry%declares_callback`, which is true when any spec in the family
at the virtual point carries the flag. Only the primary `StateItemSpec` of a
variable that declares a `callback_interface` carries it; extensions made
later do not. All other connections are unchanged. When the graph is not
populating the user States, nothing wires such a declaration, so advertising
each one logs a warning on the component's logger, from the root process
only.

In practice: a Handler need not be named like the import it feeds; a callback
import can be declared in YAML or Fortran; and one import can be fed by any
number of connections. `all_unsatisfied: true` on a callback import collects
every Handler of `src_comp` that matches the interface.

## Matching Handlers to an import

A callback connection has one destination (the Invoker's import) and any
number of sources. Resolution is entirely inside `GraphBuilder`
(`GraphBuilder_CallbackWiring_smod.F90`, `resolve_callback_import` in
`GraphBuilder.F90`), not in the graph core. Matching happens at connect, once
the sibling and descendant exports are advertised: match, validate each match
against the import's contract, build the collection State with one
`ESMF_NamedAlias` member per match, register it as an ordinary
`StateItemNode`, and bind each match. The only graph edge is
`collection -> import`, which lets the import count as satisfied; no edge
goes into a member. The collection is what is exposed as a public port if the
import must be visible further up the hierarchy.

**Regex `src_name`.** The pattern is a **regex** (not a glob, following
existing legacy-application precedent) matched against the flattened
qualified-export names of the source component's subtree.

**Literal `src_name`** (no regex metacharacters) matches by a different rule,
**through re-export, not a subtree search**: same-named Handlers merge
through re-export. A bare name means an export of `src_comp` itself, as in
legacy, and re-export stays the sole control over what a parent makes visible
at each level. The candidates are exactly:

- one of `src_comp`'s own direct exports (not a descendant's) whose
  *declared callback name* (`VariableSpec%get_callback_declared_name()`, its
  own `short_name` unless a template expansion gives it a shared name) equals
  `src_name`, in addition to the exact-qualified-name match (so an undeclared
  Handler at `src_comp` itself, matched by shape alone, is still a
  candidate);
- any export, at any depth, whose `NodeId` is registered under a port named
  `src_name` in `src_comp`'s own export-port table, that is, every source a
  `ReexportConnection` merged under that name. `reexport_one`
  (`GraphBuilder_ImportExportPropagation_smod.F90`) normally fails when a
  re-export's destination name is already taken by a different node
  ("Re-export destination already exists"); when both the taken export and the
  new source are callback exports declaring the *same* `callback_interface`,
  `reexport_add_or_merge` adds the new source as a second port under that
  name instead. A merged name re-exported one level further carries every
  source along.

There is no search of `src_comp`'s descendants by bare name. An undeclared
look-alike below `src_comp` is reachable only by an explicit path or a regex.
A **plain (unqualified)** `src_name` with zero matches *and* zero rejected
candidates resolves to an empty collection (the Invoker loops zero times),
not to an unresolved import. If a candidate existed and was rejected (wrong
interface, or declared but non-conforming), or if `src_name` is an explicit
`/`-qualified path, the import stays unresolved, as a regex with zero matches
always does. The single predicate `callback_zero_match_is_empty`
(`GraphBuilder_ConnectionResolution_smod.F90`) holds the rule; its caller is
`source_satisfies_import`, which decides whether an import counts as already
satisfied. This re-export design is the owner's current choice, tentative until there
is real-world use.

## Binding at connect and the compatibility check

`resolve_callback_destination` (`GraphBuilder_ConnectionDestinations_smod.F90`,
connect phase, in the same pass as ordinary connection resolution) is the
production call site. For each match it calls
`build_callback_bindings_for_match` (`GraphBuilder_CallbackWiring_smod.F90`):

1. `build_callback_state_binding` binds each interface argument to the
   matched State's member `NodeId` and attaches an `EsmfStateMethodInvoker`
   to every method. An optional argument the server omits is skipped; a
   required one missing is an error.
2. `check_callback_members_compatible` compares every bound member with the
   Invoker (below).
3. `build_callback_method_binding` registers one `MethodGraphNode` per
   interface method, declaring and binding each present argument so the node
   can run on its own, and returns a `CallbackMethodBinding` holding the
   node's id. No edge is added to the graph.

The bindings are stored in a `CallbackMethodBindingMap` field
(`callback_method_bindings`) on the collection's own `StateItemNode`, keyed
by `callback_method_binding_key(member_key, method_name)`, a compound string
in the same style as `item_key()` in `GraphBuilder.F90`.

**Compatibility check.** For each bound member,
`check_callback_members_compatible` builds a probe `VariableSpec` that
carries only the Invoker component's geometry and, when the argument
declares a concrete unit (not a `$` placeholder), that unit
(`VariableSpec%make_compatibility_characteristics`), and runs
`resolve_characteristics` against the member's descriptor. A kind present on
one side only is not compared, so an interface that declares no unit compares
only geometry, and the code names no characteristic kind itself. A
difference in units that convert is built as a conversion
([units conversion](#units-conversion)). Any other difference fails connect
with a message naming the argument, the Handler, the Invoker and the kinds
that cannot convert, ending "cross-grid callbacks are not supported yet".
Units that cannot convert fail with `... in PHYSICAL_UNITS: the owner's
units=m cannot be converted to the Invoker's units=s`. A member characteristic
still `DEFERRED` that the Invoker side also carries is fatal and the message
names the kind (`still unresolved (DEFERRED) in GEOMETRY; the member must be
resolved before callbacks bind`), and so is a conflict. Units compare as
strings, so equivalent spellings (`1` and `kg kg-1`) mismatch. If the Invoker
component has no geometry yet, no geometry is compared (logged at debug
level). The loop stops at the first argument, in name order, that fails.

**Failure is fatal in every graph mode.** `resolve_callback_destination`
registers the collection's `CALLBACK_COLLECTION:` reuse entry and its forward
edge only after every binding succeeded, so a failed binding leaves no
resolved-looking import. `graphbuilder_resolve_connections`, given
`callback_failures`, records each failed callback import and continues;
`run_connect_hook` returns them and `initialize_accept_transfer` fails the
phase with one message per import:
`GraphBuilder: callback import <component>:<import>: <report>`. Each step of
`resolve_callback_destination` (match, materialize, per-member binding) sets
its own report naming the step and the matched member; a deeper step's own
message is only in the error log. Only declared Handlers and binding failures
are fatal. Activation-time detection (`check_unsatisfied_imports`) is
advisory and only warns; connect is where the failure is fatal. The other
connect-hook steps still only log warnings. A collection node registered
before a failed binding stays in the graph unreferenced, because
`ComponentGraph` has no node removal; members already added to a shared
collection stay, so a retry after a hard failure reports a duplicate-key
error.

## Realizing the collection

`realize_callback_member` (`GraphBuilder_CallbackRealization_smod.F90`)
gives a member its storage. A plain member's Field is made with
`materialize_field_extension`. An alias member is the owner's INTERNAL item,
which must already be materialized: realization fails with a message naming
the member if it is not (INTERNAL items are allocated before the composite
that aliases them). It looks for no predecessor in the forward network, so
the order in which a server and its Invoker are realized does not matter.
`fill_callback_collection` inserts `MAPL_NamedAlias(member_state)` of the
server's composite State, which shares storage with it, so whatever the
server inserts later is seen.

**Several connections, one collection.** An import has one collection, built
by the first connection that resolves and extended by each later one
(`extend_callback_collection`); `resolve_callback_destination` keeps one reuse
entry per connection source
(`CALLBACK_COLLECTION:<import>|<src_comp>|<pattern>`), so a repeated resolve
adds nothing. A member name already in the collection fails (`GraphBuilder:
callback collection already holds a Handler named ...`): the same Handler
reached by two connection shapes that produce one key (for example a
`<self>` connection naming `CHEM/DU/cb` and a `CHEM/DU` connection naming
`cb`) is rejected, not merged. Connections to one import should reach each
Handler one way.

**Nested members.** `fill_callback_collection` nests each member by component
path (`add_member_at_path`): the collection holds substate `OWNER_A`, which
holds the server State `MIXING_CB`, and
`ESMF_StateGet(collection, 'OWNER_A/MIXING_CB', ...)` finds it. A member with
no path stays flat. An empty path segment fails with a message, and so does a
member name that is the leading path of another (`DU` next to `DU/cb`;
`check_callback_member_paths`). The graph-side names (iterator, handle,
method-binding keys) are `callback_member_key`: `<src_comp>/<qualified
name>`, unprefixed for `<self>`.

## Execution: the Invoker side

When no argument is converted, the Invoker works **in place** on the
server's own State:

- It gets the server's composite `ESMF_State` (an `ESMF_NamedAlias` of it)
  from `%current()%get_state()` and reads and writes the members directly.
  Writing a member writes the owner's storage; the next Invoker sees it.
- Nothing of the Invoker's is wired into a member.
- `%execute(method)` runs only the procedure the server attached to its
  State. Data moves because the Invoker and the server touch the same
  storage, not because anything is pulled or copied.

When an argument's units are converted, the Invoker gets its own State and
`execute` moves the converted arguments around the procedure; see
[units conversion](#units-conversion).

`begin_callback_collection(this, import_short_name, rc)`
(`GraphBuilder_CallbackExecution_smod.F90`) is the entry point: given the
Invoker's own `OuterMetaComponent` and the short name of a callback IMPORT,
it returns a `CallbackCollectionIterator` over that import's matched
members. It reuses the lookup chain `resolve_callback_destination` already
built at connect (`'CALLBACK_COLLECTION:' // <import NodeId>%to_string()`). An
import with no resource index yet, or no reuse entry (never matched by a
connection), yields a zero-member iterator rather than an error; an
unresolved callback import is reported elsewhere.

The iterator is advance-first, like a Fortran `do` loop: a fresh iterator
sits "before first". Call `%advance()` once before trusting `%done()` or
calling `%current()`. `%current()` before any advance, or once `%done()` is
true, is a caller-ordering bug and fails loudly (`CallbackCollectionIterator:
current() called before advance() or after done()`). Member names are
collected once at construction into a `StringVector`, so the iterator stays
valid across the caller's whole loop, including intervening `%execute()`
calls.

One iterator "member" is one matched Handler, not one interface argument.
Its key is `callback_member_key`: `OWNER_A/MIXING_CB` for a Handler export
`MIXING_CB` of component `OWNER_A`; the qualified name alone when the
connection's source is `<self>` (`HANDLER/cb` and `HANDLER2/cb` for a regex
matching two children).

`%current(rc)` returns a `CallbackMemberHandle` with:

- `%get_state(rc)`: the server's own composite State, which the Invoker reads
  and writes in place, or the Invoker's own State when an argument is
  converted;
- `%get_member_qualified_name()` and `%get_interface_id()`;
- `%execute(method, rc)`: builds the `callback_method_binding_key` already
  bound at connect, looks it up on the collection node, fails loudly on an
  unknown method before anything runs (`CallbackMemberHandle: execute() -
  unknown method "<m>" for member: <key>`), runs the lazy conformance check
  (above), sends converted `in`/`inout` arguments back, calls
  `invoke_callback_method`, which runs the method node once, and then pulls
  converted `out`/`inout` arguments into the Invoker's copies;
- `%check_conformance(rc)`.

**Unattached methods.** When MAPL realizes a Handler's callback State for a
declared interface, it attaches `MAPL_NOT_IMPLEMENTED_METHOD` under every
method the interface declares, before any Handler code runs. A Handler's
attach through `StateAddMethod` replaces it (`StateAddMethod` uses
`ESMF_MethodAddReplace`). A method the Handler never attaches therefore still
holds the default, and `EsmfStateMethodInvoker` fails at the call with
`callback State 'MIXING_CB': method 'put' is not implemented; the Handler did
not attach an implementation. If there is no work to do in the method, attach
MAPL_NOOP_METHOD.` Nothing is checked before the first `execute`, so a method
that runs before the missing one has already run when the failure comes. A
Handler with no work to do in a method attaches `MAPL_NOOP_METHOD`, and the
Invoker still calls it. A method name that was never declared and never
attached, for example one the Invoker's interface declares and a Handler that
declares no interface lacks, fails at the call too, listing the attached
methods. Both procedures are exported by `StateAddMethod.F90` and available
through `use MAPL`. For a converted argument MAPL moves data around the
call (see [units conversion](#units-conversion) and
[regridded arguments](#regridded-arguments)); the call itself runs only what
the Handler attached.

**Many Invokers per server.** Each Invoker has its own collection node,
method bindings and method nodes, all executing on the same server State, so
Invokers run one after another: each invoke updates the tracer and a later
one sees it. Concurrent components would need a fence; not now.

**Converted callbacks assume sequential components.** A units-converted
put sends the Invoker's whole copy back, so one caller's get and put must not
interleave with another caller's put on the same owner item; with components
that run one after another they cannot. A regridded put sends only the
Invoker's change since its snapshot, so interleaved puts from several
Invokers add up instead. If components ever run concurrently, a
fence that orders callbacks to the same component will be needed. MAPL
does not check for it (`check_put_allowed` is where such a check would
go).

**The Invoker coding rule.** Every `select case` on an attribute value ends
in an error default. The framework cannot enforce it, but a typo or a new
allowed value must never fall through silently. The test Invoker follows it
(`TurbulentMixingStep.F90`).

## The same-grid limit

A member on another grid is converted for the Invoker only when it is a
Field on two known geoms (see [regridded arguments](#regridded-arguments)).
Any other geometry difference (a bundle, or a geom known only by id) is a
fatal error at connect, ending "cross-grid callbacks are not supported
yet". `provides:`/`receives:` are rejected at parse time. The vertical grid
is not compared for a callback argument yet: that check waits for the
vertical delta-back (a later slice), since only a converted argument could
use it. `ConservativeColumnFillTransform`
(refills negative columns from `max(c, 0)` with a fill diagnostic, enabled
by the `non_negative: {fill: column}` item key) exists and is tested
stand-alone, but nothing wires it yet.

## Regridded arguments

A Field member on another known grid differs from the Invoker only in
`GEOMETRY`, which opts in to callback conversion
(`GeometryCharacteristic`'s `build_return_transform`) with a delta return
(`returns_delta`). Unlike a units copy, whose put sends the whole copy, a
regridded put sends only the Invoker's change. At connect, per
(Invoker import, matched Handler State):

- the forward leg is a private regrid chain from the owner item `O` to the
  Invoker item `IA`, first-order conservative unless the member names a
  regrid method (`StateItemCharacteristic%callback_copy_goal`);
- an argument that some method hands to the Handler (`in`, `inout`) also
  gets a snapshot item `S`, filled from `IA` by a `SnapshotTransform` in the
  forward network, and a `WeightedDeltaBackTransform` in the put network:
  `value` from `IA`, `snapshot` from `S`, and `owner_in` and `owner_out` both
  bound to `O` (`O` is read in place, with no edge). When the contract names
  a weight for the argument (`weight_for`) and the Handler binds it, the
  delta is weighted: `weight_invoker` is the weight's snapshot (its copy when
  it has none) and `weight_owner` is the weight's owner item, read as it
  stands when the put runs. A weight that is bound but not converted with
  the argument is a connect error;
- an argument that is only `out` gets no snapshot and no put leg
  (`build_regrid_put_legs`).

`execute` advances every copy it sends, pulls every owner through the put
network, then copies each sent copy into its snapshot, so a second put
with no get between sends nothing more. After the Handler's procedure each
returned argument's copy and then its snapshot are pulled through the
forward network. Several Invokers on different grids have their own copies,
snapshots and put networks, and their changes add up on `O`. A regrid
together with another conversion (for example units) is a connect error.
If a `put` method also changes the weight, `weight_owner` is the updated
weight. Exact tracer-mass conservation therefore assumes the weight is not
modified in the same `put` method as the tracer.
The tests are in `Test_BridgeProbeLifecycle.pf` (budget, one put applied
once, inout, two Invokers interleaved), `Test_TurbulentMixingLifecycle.pf`
(coarser and finer owner, weighted) and `Test_CallbackCompatibility.pf`.

## Units conversion

Where the contract states a concrete unit for an argument and the member is
in another unit that converts, the Invoker works on its own converted copy
(`check_callback_members_compatible`, `convert_callback_argument`). A kind
converts for callbacks only when its characteristic opts in through
`build_return_transform`; units and geometry do (geometry is described under
[regridded arguments](#regridded-arguments)). Per (Invoker import, matched
Handler State), at connect:

- each converted argument gets a private forward chain (no other consumer
  shares it) from the owner's member to a new Invoker item, in the forward
  network;
- when some method hands the argument to the Handler (`in` or `inout`), a
  put chain from the Invoker item back into the owner's member, in a put
  network owned by the collection's graph and shared by the State's
  methods. An argument that is only `out` gets no put chain;
- the Invoker's own State is a STATE node, found by `callback_view_key`.

The Invoker items get their Fields at the realize step
(`realize_callback_copies`). The first `get_state` fills the Invoker's
State: its copies, an alias of every other member, and the Handler State's
shared (contract) Info and Handler name as they are then (the copies also
get the owner Field's shared Info); its interface name is the Invoker's. Nothing is synced later, and
`get_state` never refills a copy, so an Invoker's unsent edits stay.

`execute(method)` works per argument: each converted argument the method
reads (`in`, `inout`) is sent first (MAPL advances the Invoker item's
revision and pulls the owner's item through the put network); the Handler's
procedure runs once; then each one it writes (`out`, `inout`) is returned
(MAPL advances the owner item's revision and pulls the Invoker item through
the forward network). The revisions are advanced by hand because both sides
write through pointers. Undefined cells stay undefined both ways.

Errors, all named: units that cannot convert, and a member that is not a
Field, fail at connect; so does a converted argument in a contract that
declares call scalars (they are not carried between the two States), and
two converted arguments that alias one owner item and are both sent back
(two producers in one put network). A put, or a first `inout`, of an
argument no earlier method returned to the Invoker fails at `execute`. A contract with no stated unit, or a member in that unit, uses
the member in place as before. The tests are
`gridcomps/callback_test/tests/Test_BridgeProbeLifecycle.pf` and
`superstructure/generic/tests/Test_CallbackCompatibility.pf`.

## Handler / Invoker as terms

Both terms are kept deliberately (see `open-questions.md`) because a
"service provider" framing breaks on real examples: in one case (a dynamics
component invoking advection) the invoker does not own or provide the data;
in another (aerosol) the same component both handles callbacks *and*
provides the science.

## Worked example: scale_field

The smallest end-to-end example of "request a computation": the Invoker asks
each Handler to scale the Handler's own Field, and the Handler's attached
procedure does it. Same grid only. The files are in
`gridcomps/callback_test/`.

The contract, `callback_interfaces_scale_field.yaml` (test-only; it is not in
the GEOS test copy):

```yaml
scale_field:
  version: 1
  summary: ask the Handler to scale a field in place
  arguments:
    quantity:
      kind: field
      dims: xy
  methods:
    apply:
      quantity: inout
  attributes:
    factor:
      type: real
      scope: state
      default: 2.0
```

`factor` is state-scoped, so it lives on the callback State's own Info (under
`/MAPL/shared/scale_field/factor`) and no `host_argument` is given. The
Handler is a component whose YAML aliases `quantity` to an INTERNAL field and
exports it as the State `SCALE_CB` (`tests/lifecycle/scale_owner.yaml`). In
its initialize (`ScaleFieldHandler.F90`) it optionally sets `factor` and
attaches `apply`:

```fortran
if (is_present) then   ! "factor:" in the component's own YAML section
   call MAPL_InfoSetShared(cb_state, &
        SCALE_FIELD_INTERFACE_NAME // '/' // SCALE_FIELD_ATTRIBUTE_FACTOR, &
        factor, _RC)
end if
if (attach) then
   call StateAddMethod(cb_state, SCALE_FIELD_METHOD_APPLY, apply, _RC)
end if
```

`apply` does the work:

```fortran
subroutine apply(state, rc)
   ...
   call MAPL_CallbackGetAttribute(state, SCALE_FIELD_ATTRIBUTE_FACTOR, factor, _RC)
   call ESMF_StateGet(state, SCALE_FIELD_ARGUMENT_QUANTITY, field, _RC)
   call ESMF_FieldGet(field, farrayPtr=quantity, _RC)
   quantity = factor * quantity
```

The Invoker (`ScaleFieldInvoker.F90`) declares the import `SCALE_CB` in its
`SetServices` and, in `Run`, only asks:

```fortran
iter = begin_callback_collection(outer_meta, SCALE_IMPORT_NAME, _RC)
call iter%advance()
do while (.not. iter%done())
   handle = iter%current(_RC)
   call handle%execute(SCALE_FIELD_METHOD_APPLY, _RC)
   call iter%advance()
end do
```

It never reads or writes the Field. It calls `execute` whether or not the
Handler attached `apply`, which is the Invoker coding rule above; the
contract has one method, so there is no `select case` to give an error
default to.

`Test_ScaleFieldLifecycle.pf` builds a GCM from YAML (graph mode on, as in
`Test_TurbulentMixingLifecycle.pf`), runs one step and reads the Handler's own
Field. It asserts that the field started at 3 becomes 6 with the default
`factor`, 15 when the Handler sets `factor` to 5, and that the run step
fails, with the not-implemented message naming `apply`, when the Handler never
attached `apply`.

## Test tools

All in `gridcomps/callback_test/` (library `callback_test_gridcomp`), with
tests in `gridcomps/callback_test/tests/`.

- **Configurable Handler** (`ConfigurableCallbackHandler.F90`,
  `build_configurable_handler`): not an `ESMF_GridComp`. Tests call it
  directly to build a real callback `ESMF_State` that conforms by
  construction, from a small HConfig section with the keys `interface`,
  `geometry` (required; `esmf_geom`, and `vertical_grid` for `xyz`
  arguments), `supply` (per argument, exactly one of `constant`, `profile` or
  `function`; the function is an arithmetic expression of `lon`, `lat` and,
  for `xyz`, `level`), `state_attributes`, `member_attributes`,
  `non_negative` (returned as descriptors, since it writes no Info) and
  `record`. `record` only builds placeholder export fields named
  `mapl_mock_<method>_<argument>` in a separate State; no value is recorded
  yet, because that needs an Invoker. A `z` argument and non-`field`
  arguments are rejected. The Info prefix `mapl_mock/` is reserved for it.
  An unknown top-level key is an error.
- **`MockTracerOwner`** (`MockTracerOwner.F90`): a real Handler component.
  Its YAML declares the INTERNAL tracer and air mass and the export callback
  State; its `tracer_owner:` section gives the tracer name, `air_mass`,
  `mix_like`, `bottom_boundary`, the `initial` profile, a constant `source`
  added each run, `dry_deposition_velocity`, `attach_methods`,
  `callback_state` and `extra_attribute_name`/`extra_attribute_value` (a key
  the contract does not declare, for a failing test). A key left out is not
  set, so a non-conforming owner is one with `mix_like` missing or not
  allowed.
- **`TurbulentMixingTestInvoker`** (`TurbulentMixingTestInvoker.F90`): a real
  Invoker component. Its `Run` takes the iterator over `MIXING_CB`, calls
  `check_all` on the first step, and for each Handler runs `get`, mixes the
  tracer in place with `run_turbulent_mixing_step` (`TurbulentMixingStep.F90`,
  which dispatches on `mix_like` and `bottom_boundary` and rejects a bound
  `dry_deposition_velocity` that the boundary does not use), and runs `put`.
  Every mix is logged in a module-level array the tests read. The
  coefficients and surface values in the step are test constants, not a
  production contract.
- **`ScaleFieldHandler` and `ScaleFieldInvoker`**
  (`ScaleFieldHandler.F90`, `ScaleFieldInvoker.F90`): the "request a
  computation" example; see the next section.
- **Lifecycle tests** (`Test_TurbulentMixingLifecycle.pf`): a GCM built from
  YAML runs the whole initialize and run sequence with graph mode on, for one
  or two Invokers, two owners into one Invoker, the four bottom boundaries
  with hand-checked columns, a Handler named differently from the import, a
  YAML import, two owners merged by a re-export, the conformance failures (and
  that nothing was mixed), and the coarser/finer-owner connect failures.

## What is not built yet

- **The rest of cross-grid callbacks**: column fill
  (`ConservativeColumnFillTransform`) on the put leg, `put_flavour`
  consumed, a regrid combined with a units conversion, bundle arguments,
  and the vertical delta-back with the vertical-grid comparison of callback
  arguments it needs. Regrid with delta-back is built (see regridded
  arguments).
- **A match-count option on a callback import** (`>= 0` default, `>= 1`,
  `== 1`), for an empty template or plain-name match.
- **A dedicated high-level Fortran API for declaring a Handler's callback-State members**
  (task 5.2c), as ordinary state items have one. Today YAML declares them
  (Field members only); the only Fortran route is to build a `VariableSpec`,
  call `%declare_member` and submit it with `MAPL_GridCompAddVarSpec`.
- **A configurable Invoker test tool** (collection by regex, schedule,
  record) and **expectations on the configurable Handler** (call order,
  counts, bounds, budget identity).
- **Pairings across two grids and failing setups end to end** (the rest of
  the `toy_scaling` first slice). `scale_field` covers the same-grid case
  with real Handler and Invoker components; `toy_scaling` itself exists as a
  registered contract and in unit tests only.
- **An argument's `typekind` cannot be declared or checked.** An R4 member
  passes where the Invoker expects R8 and fails only at pointer access; a
  plain YAML member is always R4 (task 5.2i).
- **An argument's vertical stagger (center or edge) cannot be declared.**
  A member with no recorded stagger gets the benefit of the doubt in the
  rank check (task 5.2j).
- **The level count is not compared at connect.** What is compared is the
  geometry and, where the contract states a unit, the units
  (`check_callback_members_compatible`, which builds a probe carrying only
  those two characteristics via `make_compatibility_characteristics`). A
  vertical grid is not in that probe. `check_field_rank` in
  `CallbackStateConformance` checks only that a field's rank and ungridded
  dimension count match `xyz`/`xy`/`z`, not how many levels there are
  (task 5.2k).
- **Units are compared as strings.** `1` and `kg kg-1` differ, and no unit
  algebra is applied (task 5.2l).
- **Ungridded dimensions and non-grid geometries** (mesh, exchange grid)
  cannot be declared. This waits for a use case; a splitting mechanism is
  planned, not designed (task 5.2m).
- **Fortran API ergonomics**, all three together, before GEOS code uses
  callbacks: a validated `MAPL_CallbackSetAttribute` (a Handler sets
  attributes today with raw `MAPL_InfoSetShared` and a hand-built
  `<interface>/<attribute>` key); `MAPL_CallbackGetScalar` (a Handler reads
  call scalars with raw `MAPL_InfoGetShared` and a hand-built key); and a
  `MAPL_`-level wrapper that takes the gridcomp for the Invoker's collection
  iteration (today through `mapl_GraphBuilder_mod` and `OuterMetaComponent`)
  (task 5.2n).
- **A possible later option, not planned:** a YAML `attributes:` block on a
  Handler export that assigns attribute values. Attributes are mostly per
  tracer and best set in source.
- **A Cap-level way to give one hierarchy its own mode.** The mode is per
  hierarchy (`mapl: graph_mode:` is the default, a root hconfig `graph_mode`
  overrides it), but no Cap or GEOS configuration sets a root's key today.
- **A Cap-driven end-to-end run with callbacks.** The lifecycle test selects
  graph mode through the framework key but builds its GCM without the Cap.

## Open items

Design questions: see `open-questions.md` (Handler/Invoker term choice,
low-stakes; distinguishing ESMF placement (`StateIntent`) from callback-role
semantics without overloading `StateIntent`). Smaller known gaps:

- The re-export and plain-name matching rules are tentative until real use.
  An ordinary (non-callback) connection to a name that re-export merged under
  several sources is not itself a merge target; today's resolution picks one
  node.
- A YAML `members:` entry cannot set `typekind`, and a plain member is always
  R4, so every member in the test fixtures is an alias of an INTERNAL item. A
  plain member in an interface that wants R8 cannot be declared from YAML.
  (The contract side has the same gap: see "What is not built yet".)
- A rule's numeric trigger value has no canonical text form for comparison
  (only logical values are normalized); matching rules on numeric attributes
  is not exercised.
- Only `turbulent_mixing` exists as a GEOS-style contract, and only as the
  test copy; `implicit_flux_solve`, `convective_transport` and
  `tracer_advection` do not exist yet.
- Copying a populated gFTL map through a function result or an assignment
  can crash nondeterministically under gfortran. Several graph routines that
  hand back such a map (for example a descriptor's characteristics and the
  `StateItemNode` payload accessors) still do this.

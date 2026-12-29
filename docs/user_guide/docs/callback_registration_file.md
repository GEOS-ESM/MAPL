# Callback Registration File

## Overview

A *callback* lets one component (the **Invoker**) call a procedure that
another component (the **Handler**) attached to a State it exports, and
work on the Fields in that State. For example, a turbulence component
(the Invoker) mixes tracers that dust and sea-salt components (the
Handlers) own.

Both sides must agree on what the callback State holds and what may be
called. That agreement is a **callback interface** (also called a
*contract*): a name, a version, the items (*arguments*: Fields, and in
principle FieldBundles or States) the State must hold, except that an
optional one may be absent, the *methods* the Invoker may call and which arguments each one
reads or writes, the *attributes* the Handler must set, and *rules* that tie
an attribute value to an optional argument.

The word "argument" here means a named item of the callback State. It is not
a Fortran argument: every method is a `subroutine m(state, rc)`, and the
procedure finds its data in the State.

A callback is used in one of two ways. In **offer data**, the Invoker works on
the Handler's Fields in place, and the Handler's `get` and `put` are hooks
around that. In **request a computation**, the Handler's attached procedure
does the work and the Invoker only asks for it (the `scale_field` example in
[callbacks.md](../../graph/callbacks.md#worked-example-scale_field)).

If you know the MAPL2 mechanism (`ESMF_MethodAdd` and `ESMF_MethodExecute` on
a State, with a band number passed as an ESMF attribute):

| MAPL2 | MAPL3 callback |
|---|---|
| GOCART, the component that serves the call | Handler |
| radiation, the component that makes the call | Invoker |
| `ESMF_MethodAdd` | `StateAddMethod` |
| `ESMF_MethodExecute` | `handle%execute` |
| the band attribute the caller sets before the call | a call scalar |

Interfaces are not written in Fortran. Every experiment lists them in one
YAML file, the **callback registration file**. MAPL reads it once at start-up
and checks it; a Cap-driven run also logs what it found. Components then refer to an interface by
name (`callback_interface: turbulent_mixing`).

This page is about that file and the rules for components that use it. How
the framework wires and checks callbacks is described in
[callbacks.md](../../graph/callbacks.md).

**Status.** The file is loaded and checked in every MAPL program. Only a
program driven by the Cap also logs the start-up report and freezes the
registry (see below).
Callbacks themselves run only when MAPL runs in its graph mode with the graph
filling the component States. Select that in the framework configuration
(the file you pass to `GEOS.x`, beside the other `mapl:` keys):

```yaml
mapl:
  graph_mode: graph
```

The values are `registry` (the default, also used when the key is absent),
`both` and `graph`. Use `graph` for callbacks. `both` runs the graph beside
the legacy registry for comparison only and logs one warning line at start;
callback States do not exist in it. Any other value stops the run at start-up
with a message that names the key. There is no environment variable. The
tests under `gridcomps/callback_test/` show a complete working example.

## Where the file is and how it is found

- Name the file with the `callback_interfaces` key in the `mapl:` section of
  the framework configuration:

  ```yaml
  mapl:
    callback_interfaces: /path/to/install/etc/geos_callback_interfaces.yaml
  ```

  A relative path is relative to the current working directory of the run.
  **A configured file that does not exist stops the run at start-up**:
  *Callback registration file not found at configured path (mapl:
  callback_interfaces): "`<path>`"*.
- Without the key, the file is `callback_interfaces.yaml` in the **current
  working directory** of the run.
- It is read during MAPL initialization (`MaplFramework%initialize`), before
  any component is created, in every MAPL program, a unit-test executable
  included.
- **Without the key, no file is not an error.** The program runs normally.
  The error comes only when a component first looks an interface up: *no
  callback_interfaces.yaml found in `<directory>`*.
- GEOS keeps its file, `geos_callback_interfaces.yaml`, in the
  GEOS_FieldDictionary repository next to the field dictionary, and MAPL
  installs it to `etc/` the way it installs `geos_field_dictionary.yaml`.
  Name the installed file with `callback_interfaces`, or copy or link it into
  the run directory as `callback_interfaces.yaml`. A file you edited is a
  different file: the checksum in the start-up report (below) tells you which
  one a run used.
- Under the MAPL Cap, the registry is **frozen** after loading and before any
  component's `SetServices` runs. A component cannot register an interface in
  code. (A program without the Cap, such as a unit test, still can.)

## Format

The file is one YAML mapping. Each top-level key is an interface name (it may
not contain `/`) and its value is one interface entry. An unknown key at any
level is a load error.

| Level | Keys (R = required) |
|---|---|
| entry | `version` (R, integer, at least 1), `summary` (R, one line), `description`, `arguments` (R, may be `{}`), `methods` (R, at least one), `attributes`, `call_scalars`, `rules` |
| argument | `kind` (`field` default, `bundle`, `state`), `dims` (`xyz`, `xy` or `z`; needed for a field), `optional`, `extensive`, `weight_for`, `units`, `description` |
| method | a map from argument name to an access (`in`, `out`, `inout`), or to a map with `access` and `put_flavour` (`value` or `delta`) |
| attribute | `type` (R: `integer`, `real`, `logical`, `string` or `list of <type>`), `scope` (`member` default, or `state`), `host_argument` (R for `member`, not allowed for `state`), `required`, `default`, `allowed`, `description` |
| call scalar | `type` (R, no lists), `written_by` (R: `invoker` or `handler`), `description` |
| rule | `when` (R, exactly one `attribute: value`), `requires` (R, a list of argument names) |

What the words mean:

- `dims`: `xyz` is horizontal plus vertical, `xy` horizontal only, `z`
  vertical only.
- `optional: true`: the Handler may leave the argument out.
- `extensive: true`: a per-area quantity (a mass, say). `weight_for: a` marks
  an argument as the mass weight of argument `a`. A weight must be
  extensive, the weighted argument must not be, and the weight must be
  required whenever the weighted argument is.
- `units`: a concrete unit (`kg kg-1`) that every Handler's member must have,
  or `$name`, a placeholder each Handler fills in with `units: {name: '<unit>'}`
  on its own member. If you write no `units:`, units are not compared.
- `scope: member` puts the attribute on the Info of the Field named by
  `host_argument` (so one State can hold several Fields that each carry their
  own value). `scope: state` puts it on the callback State itself. A host
  argument must be required and must not be a weight.
- `required: true` attributes cannot have a `default`. A default must have
  the declared type and lie in `allowed` if there is one. `allowed` works
  for strings and integers only.
- A rule `when: {operation: offset}`, `requires: [offset_value]` means "if
  `operation` is `offset`, the Handler must also provide `offset_value`". A
  rule names only optional arguments and cannot test a list attribute.
- `put_flavour` is recorded but nothing reads it yet.
- The access modes `in`, `out` and `inout` are informational today. Nothing
  enforces them. The later cross-grid wiring will use them to decide which
  copies to make and which deltas to apply back to the owner.
- Rules go one way. "`robin` requires a deposition velocity" does not say
  that a deposition velocity needs `robin`. The reverse check is the
  Invoker's own code.

### Example: `turbulent_mixing`

This is the `turbulent_mixing` entry of
`gridcomps/callback_test/callback_interfaces_geos.yaml`. It is the test copy
of a contract GEOS owns, used here to exercise the machinery. Your GEOS
registration file is `geos_callback_interfaces.yaml` in the
GEOS_FieldDictionary repository (installed to `etc/`):

```yaml
turbulent_mixing:
  version: 1
  summary: mix a tracer
  arguments:
    mixed_quantity:
      kind: field
      dims: xyz
    air_mass:
      kind: field
      dims: xyz
      extensive: true
      weight_for: mixed_quantity
    dry_deposition_velocity:
      kind: field
      dims: xy
      optional: true
  methods:
    get:
      mixed_quantity: out
      air_mass: out
      dry_deposition_velocity: out
    put:
      mixed_quantity: in
  attributes:
    mix_like:
      type: string
      scope: member
      host_argument: mixed_quantity
      required: true
      allowed: [heat, moisture, momentum]
    bottom_boundary:
      type: string
      scope: member
      host_argument: mixed_quantity
      default: neumann_homogeneous
      allowed: [neumann_homogeneous, neumann, robin, dirichlet]
  rules:
    - when:
        bottom_boundary: robin
      requires:
        - dry_deposition_velocity
```

Read it as: a Handler must provide a 3-D `mixed_quantity` and a 3-D
`air_mass` (the mass that weights it), and may provide a 2-D
`dry_deposition_velocity`. The Invoker may call `get` (the Handler makes
those Fields current) and `put` (the Handler takes the mixed
`mixed_quantity`). The Handler must say what the tracer mixes like
(`mix_like`) and may say what happens at the ground (`bottom_boundary`);
if it says `robin`, it must also provide `dry_deposition_velocity`.

## The start-up report

Under the Cap, after loading and freezing, MAPL logs one record per line on
the `MAPL` logger at info level: the file, its CRC-32 checksum and how many
interfaces it registered, then each interface in sorted name order with its
version and summary.

```
Callback registration file ./callback_interfaces.yaml, CRC-32 1a2b3c4d, 1 interface(s) registered
  turbulent_mixing (version 1): mix a tracer
```

(The checksum above is an example.) When there is no file the report says so
and names the directory:

```
Callback registration: no callback_interfaces.yaml found in /path/to/run, 0 interface(s) registered
```

Check it in the log of a run. A different checksum than the one you expect
means someone edited or swapped the file.

## Duplicate keys

YAML allows a repeated key and ESMF's reader does not complain. The loader
therefore checks the cases that matter:

- **The same interface name twice at the top level** is a load error
  (`interface toy_scaling: declared more than once in this file`). Nothing
  from the file is registered.
- **The same argument, method, attribute or call-scalar name twice inside one
  interface** is a load error.
- **A repeated plain key inside one entry** (a second `version:` line, say) is
  **not detected**. ESMF's by-key lookup silently returns the first one and
  ignores the rest. Keep every key unique within an entry. The shipped files
  say this in their header comments.

## Writing a Handler

In the Handler's YAML, export a State that names the interface, with
`members:` that give each argument a Field. `alias:` makes the member the
component's own INTERNAL Field of that name, with no copy:

```yaml
mapl:
  states:
    internal:
      DU001:   {units: 'kg kg-1', typekind: R8, vertical_dim_spec: CENTER}
      AIRMASS: {units: 'kg m-2',  typekind: R8, vertical_dim_spec: CENTER}
    export:
      MIXING_CB:
        callback_interface: turbulent_mixing
        members:
          mixed_quantity: {alias: DU001,   vertical_dim_spec: CENTER}
          air_mass:       {alias: AIRMASS, vertical_dim_spec: CENTER}
```

A member with no `alias:` is a Field the framework creates for it alone. In
the Handler's own initialize (not `SetServices`: the State does not exist
until after every component's `SetServices`) it then:

- sets each attribute on the host named in the interface, under the key
  `<interface>/<attribute>`:
  `call MAPL_InfoSetShared(cb_state, 'mixed_quantity', 'turbulent_mixing/mix_like', 'heat', _RC)`.
  With the item name, `MAPL_InfoSetShared` writes to that named item (the
  Field), not to the State. The stored key is `/MAPL/shared` (the shared
  namespace, `INFO_SHARED_NAMESPACE`) followed by
  `/<interface>/<attribute>`, for example
  `/MAPL/shared/turbulent_mixing/mix_like`; the call adds the `/MAPL/shared`
  part itself. A state-scoped attribute is set on the State itself, with no
  item name;
- attaches its procedures by name:
  `call MAPL_StateAddMethod(cb_state, 'get', get_method, _RC)` and likewise `put`.
  A procedure has the form `subroutine get_method(state, rc)`. MAPL attaches
  a failing default (`MAPL_NOT_IMPLEMENTED_METHOD`) to every method the
  interface declares before your code runs, and your attach replaces it. A
  method you do not attach therefore fails with an error that names the State
  and the method, but only when an Invoker calls it. A Handler with no work
  to do in a method attaches the procedure MAPL supplies for that:
  `call MAPL_StateAddMethod(cb_state, 'put', MAPL_NOOP_METHOD, _RC)`
  Both procedures are available through `use MAPL`. Attaching the same
  method again replaces the earlier attach.

`MockTracerOwner.F90` in `gridcomps/callback_test/` is a complete small
example.

## Writing an Invoker

Declare the import with the interface name. In YAML an import must also give
`vertical_dim_spec: NONE`:

```yaml
mapl:
  states:
    import:
      MIXING_CB:
        callback_interface: turbulent_mixing
        vertical_dim_spec: NONE
```

(In Fortran it is a STATE item:
`make_VariableSpec(ESMF_STATEINTENT_IMPORT, short_name='MIXING_CB', itemtype=MAPL_STATEITEM_STATE, callback_interface='turbulent_mixing', _RC)`.)
The parent connects Handlers to it. `all_unsatisfied: true` with
`src_comp: <handler component>` collects every Handler of that component that
fits the interface, whatever it is named.

In the run method (`outer_meta` comes from `MAPL_GridCompGetOuterMeta`), loop
over the Handlers:

```fortran
iter = begin_callback_collection(outer_meta, 'MIXING_CB', _RC)
if (advance_count == 0) call iter%check_all(_RC)   ! optional: report every bad Handler at once
call iter%advance()
do while (.not. iter%done())
   handle = iter%current(_RC)
   call handle%execute('get', _RC)
   cb_state = handle%get_state(_RC)
   ! read attributes and Fields from cb_state and work on the Fields in place
   call handle%execute('put', _RC)
   call iter%advance()
end do
```

`begin_callback_collection`, `CallbackCollectionIterator` and
`CallbackMemberHandle` come from `mapl_GraphBuilder_mod`;
`MAPL_CallbackGetAttribute` from `mapl_CallbackAttributeAccess_mod`.

Rules to follow:

1. **Always call `execute` for each method the interface defines.** You
   cannot know that a Handler's characteristics match yours, so its method
   may be doing a conversion or other work. Call every method even when the
   Handler attached `MAPL_NOOP_METHOD`: that says only that the Handler has
   no work of its own to do there. If a Handler did not attach an
   implementation of a method, the run fails at your call, with an error
   that names the State and the method.
2. **Work in place.** The Fields in `cb_state` are the Handler's own storage.
   `execute` only runs the procedure the Handler attached; it does not copy
   anything, and what you write is what the Handler sees.
3. **Read attributes with `MAPL_CallbackGetAttribute`**, which finds the
   interface from the State, rejects a name the interface does not declare,
   and returns the default for an optional attribute the Handler left unset.
   Pass a fixed-length character variable for a string.
4. **Every `select case` on an attribute value must end in an error
   default.** The framework checks that the value is one of the allowed ones,
   but it cannot check your code. If a later version of the interface adds a
   value, your code must fail loudly instead of falling through.
5. **Reject an argument you do not use.** The framework does not check that
   you read every argument a Handler provides. If a bound argument means
   nothing in the mode you are in (`dry_deposition_velocity` with a boundary
   other than `robin`), fail with your own message.
6. **Every Handler member must be on the Invoker's grid.** Units are
   compared only where the interface states a concrete unit. See the next
   section.

### Same grid and units

In this version a Handler's members must be on the Invoker's grid, and, only
where the interface states a concrete unit for the argument, in exactly that
unit (compared as text, so `1` and `kg kg-1` differ). An argument with a
`$name` placeholder or no `units:` has its units left alone. MAPL checks this
when components are connected and stops the run if not. Nothing is regridded or
converted for you. Cross-grid callbacks are planned but not built.

## Common errors and what they mean

Messages are quoted as MAPL prints them. `<file>` is the path that was read.

### Loading the file

| Message | Meaning and fix |
|---|---|
| `Callback registration file not found at configured path (mapl: callback_interfaces): "<path>"` | the file named by `mapl: callback_interfaces` does not exist; fix the path or install the file |
| `mapl: callback_interfaces must be a file path` | the key's value is not a single string |
| `<file>: could not parse YAML` | the file exists but is not valid YAML |
| `<file>: interface toy_scaling: argument quantity: unknown key optinal; legal keys: kind, dims, optional, extensive, weight_for, units, description` | a misspelled or unsupported key; the message lists the legal ones for that level (entry, argument, method argument, attribute, call scalar, rule) |
| `<file>: interface X: missing required key version` | `version`, `summary`, `arguments` and `methods` are required in every entry (and `type`, `written_by`, `when`, `requires`, `access` where listed above) |
| `<file>: interface toy_scaling: argument quantity: unknown kind fieldy; legal kinds: field, bundle, state` | also `unknown dims yz; legal dims: xyz, xy, z`, `unknown access ...; legal access modes: in, out, inout`, `unknown scope ...`, `unknown type ...`, `unknown written_by ...` |
| `<file>: interface toy_scaling: declared more than once in this file` | the same interface name twice at the top level |
| `<file>: interface toy_scaling: already registered` | an interface of that name was registered before the file was read |
| `CallbackInterface: argument name already declared: quantity`, then `<file>: interface toy_scaling: could not declare argument quantity` | the same argument twice in one entry (also for methods, attributes, call scalars). Two messages: the cause first, then where |
| `CallbackInterface: argument air_mass is the weight for unknown argument mixed_quantiy; declared arguments: mixed_quantity` | `weight_for` names an argument that does not exist |
| `CallbackInterface: weight argument must be extensive: air_mass` | a weight needs `extensive: true` |
| `CallbackInterface: weight argument air_mass must be required because mixed_quantity is required` | a weight must be required whenever what it weights is |
| `CallbackInterface: rule on operation names unknown argument offset_valu; declared arguments: offset_value, quantity` | a rule names an argument that does not exist (or one that is not optional: `... names argument x, which is not optional`) |
| `CallbackInterface: attribute mix_like names unknown host argument quantiy; declared arguments: air_mass, mixed_quantity, offset_value` | `host_argument` must name a declared, required argument that is not a weight |
| `CallbackInterfaceRegistry: registry is frozen, cannot register interface toy_scaling` | something tried to register an interface after the Cap froze the registry |

A file that fails to load registers **nothing**, and MAPL initialization stops
with the first error. Loading stops at the first bad entry, so fix them one
at a time.

### Looking an interface up

| Message | Meaning and fix |
|---|---|
| `... lookup_callback_interface_id - no callback_interfaces.yaml found in <directory>` | no `mapl: callback_interfaces` key, no file in the run directory, and nothing registered by other means. Name the file with the key or stage it |
| `... lookup_callback_interface_id - service name 'x' not registered; registered: a, b` | `callback_interface: x` is not in the file; the message lists the names that are |

### Connecting components (initialize)

| Message | Meaning and fix |
|---|---|
| `GraphBuilder: callback import INVOKER:MIXING_CB: <report>` | the connect phase failed for that Invoker import; `<report>` is one of the next lines |
| `callback contract violation: interface 'turbulent_mixing' (version 1), Handler 'OWNER_A', callback State 'MIXING_CB':` followed by one indented line per problem | a declared Handler does not meet the contract; every problem found for that State is listed together. The lines are in the next table |
| `callback argument 'air_mass' of Handler 'OWNER_X/MIXING_CB' differs from Invoker 'INVOKER' in GEOMETRY; MAPL cannot convert that characteristic for a callback argument yet, so it must match the Invoker's (cross-grid callbacks are not supported yet)` | the Handler's member is on another grid (`GEOMETRY`). The names are the argument, the Handler (source component and export), and the Invoker. Put the Handler on the Invoker's grid. Units that differ are converted for the Invoker. This line is written to the error log, and the failing phase then reports the next message |
| `callback argument 'quantity' of Handler 'OWNER_B/BP_CB' differs from Invoker 'INVOKER_1' in PHYSICAL_UNITS: the owner's units=g kg-1 cannot be converted to the Invoker's units=m s-1` | the member's units and the contract's unit cannot be converted. Fix one of them |
| `could not bind callback member 'MIXING_CB' (the error logged just before this names the cause)` | read the error line just before it, as above |
| `callback argument ... differs from Invoker ...: still unresolved (DEFERRED) in GEOMETRY; the member must be resolved before callbacks bind` | the member's grid is not known yet; give the member a geometry |
| `` `provides:`/`receives:` are not supported: an Invoker works on the members of the callback State it is handed: <name> `` | remove `provides:`/`receives:` from the Invoker's import |

### The contract report lines

The text after the header line. Each line names the argument or the key and
tells what was found and what is legal.

| Line | Meaning and fix |
|---|---|
| `argument 'quantity' is missing` | a required argument is not a member of the State |
| `argument 'air_mass' (the weight of 'mixed_quantity') is missing` | a required weight is missing |
| `argument 'quantity' has kind 'FIELDBUNDLE', expected 'FIELD'` | the member is the wrong kind of item |
| `argument 'quantity' has dims 'xy', expected 'xyz'` | declared dims do not match (`has no horizontal or vertical dims` if it has neither) |
| `argument 'dry_deposition_velocity' has rank 3 (dims 'xyz'), expected rank 2 (dims 'xy')` | the realized Field has the wrong rank, for example a member that aliases a 3-D item but says nothing about dims (the default is `xy`) |
| `'turbulent_mixing/mix_like' is missing on member 'mixed_quantity'` | a required attribute was not set, or was set before the State existed. Set it in the Handler's initialize |
| `'toy_scaling/factor' is stored as 'string', declared as 'real'` | wrong type stored; no conversion is done |
| `'turbulent_mixing/mix_like' = 'plasma' is not allowed; allowed values: heat, moisture, momentum` | a value outside `allowed` |
| `'turbulent_mixing/bottom_bondary' is not a declared attribute or call scalar; legal names: bottom_boundary, mix_like` | a misspelled key under the interface's namespace |
| `rule 'turbulent_mixing/bottom_boundary = robin' requires argument 'dry_deposition_velocity', which is missing` | the attribute value makes an optional argument required. A rule is reported only if its attribute passed its own checks, so a misspelled value hides it |
| `'air_mass' is missing as the weight of 'mixed_quantity'` | an optional weighted pair is half provided |
| `'air_mass' is on a different geometry than 'mixed_quantity'` | the weight must be on the geometry of what it weights |

A Handler's State is checked at two stages, and a report appears only if a
stage finds a problem. At connect, only what the Handler's declaration shows
is checked (members, kinds, dims). Attribute values do not exist yet, so they
are checked just before the first `execute` on that State, or at `check_all`,
which the Invoker may call at the start of its first run to see every bad
Handler together. A State that fails keeps failing on every later `execute`;
a State that passes is checked once.

### Running

| Message | Meaning and fix |
|---|---|
| `CallbackMemberHandle: execute() - unknown method "x" for member: OWNER_A/MIXING_CB` | the Invoker named a method the interface does not declare |
| `callback State 'MIXING_CB': method 'put' is not implemented; the Handler did not attach an implementation. If there is no work to do in the method, attach MAPL_NOOP_METHOD.` | the Handler never attached `put` (or misspelled the label), and the Invoker called it. Attach it in the Handler's initialize, or attach `MAPL_NOOP_METHOD` if the Handler has no work to do. Methods that ran before the missing one have already run |
| `CallbackCollectionIterator: current() called before advance() or after done()` | call `advance()` once before `current()`; the iterator starts before the first Handler |
| `MAPL_CallbackGetAttribute: 'bogus' is not a declared attribute of interface 'x'; legal attribute names: alpha, beta` | misspelled attribute name |
| `callback declaration 'MIXING_CB' is not wired: the graph is not populating user States, and the legacy connections leave callbacks to the graph; set 'mapl: graph_mode: graph' in the framework configuration` (warning) | the run is not in graph mode, so the callback is declared but nothing connects it. Set `mapl: graph_mode: graph` in the framework configuration |

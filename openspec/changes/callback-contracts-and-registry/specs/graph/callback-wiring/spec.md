## ADDED Requirements

### Requirement: Imports and exports declare an expected callback interface by name
A component SHALL be able to declare, in its YAML state specification
(key `callback_interface: <name>`) or in its Fortran spec call, that an
import expects, or a STATE export implements, a registered callback
interface. The name SHALL be resolved through the registry when the
specification is read; an unregistered name SHALL fail with a message
naming the interface and the registered names. An export that declares
no interface SHALL behave as today.

#### Scenario: Import declared in YAML
- **WHEN** an Invoker's YAML import `scalers` has
  `callback_interface: toy_scaling` and `toy_scaling` is registered
- **THEN** the import is resolved as a callback collection for
  `toy_scaling`

#### Scenario: Unregistered name
- **WHEN** an import declares `callback_interface: toy_scalin`
- **THEN** reading the specification fails, naming `toy_scalin` and the
  registered interface names

#### Scenario: Export declared in YAML
- **WHEN** a Handler's STATE export declares
  `callback_interface: toy_scaling`
- **THEN** a pattern match of that export against a `toy_scaling`
  import is checked as a declared Handler

### Requirement: An Invoker executes a named method on a callback State of its collection
MAPL SHALL let an Invoker, inside its own run code, execute a method by
name on one callback State of a collection it imported. The execution
SHALL run, in order: the conformance check if that State was not yet
checked; any call scalars already written by the Invoker staying in
place; the procedure the Handler attached under that method name, with
the Handler's own callback State as its argument. The Invoker works on
the members of that State in place, so nothing is copied before or after
the procedure. An unknown method name SHALL fail with a message listing
the interface's method names. A failure of the Handler's procedure SHALL
be returned to the Invoker. A declared method to which the Handler
attached no procedure SHALL do nothing and log one warning per State and
method naming both.

#### Scenario: Get then put on a same-grid Handler
- **WHEN** an Invoker executes `get` then `put` on a `toy_scaling`
  callback State whose Handler shares its grid and units
- **THEN** after `get` the Invoker sees the Handler's `quantity` in
  place, and after `put` the Handler's export holds the value the Invoker
  wrote

#### Scenario: Unknown method name
- **WHEN** an Invoker executes `gte` on a `toy_scaling` callback State
- **THEN** execution fails with a message listing `get, put`

#### Scenario: Declared method with nothing attached
- **WHEN** an Invoker executes `get` on a callback State whose Handler
  attached no procedure under `get`
- **THEN** nothing runs, one warning names `get` and the State, and a
  second execution does not repeat the warning

#### Scenario: Optional argument the Handler omits
- **WHEN** a `turbulent_mixing` Handler's State has no
  `dry_deposition_velocity` member
- **THEN** wiring succeeds and the Invoker's execution of `get` and `put`
  runs on the members that exist

#### Scenario: Two Invokers of one Handler
- **WHEN** two Invokers import the same Handler's callback State and each
  executes `put` in turn
- **THEN** the second sees the value the first wrote, and neither wiring
  fails

#### Scenario: Handler failure is returned
- **WHEN** the Handler's `get` procedure returns a failure
- **THEN** the Invoker receives the failure

### Requirement: An Invoker iterates its collection by member
MAPL SHALL let an Invoker query the number of callback States in an
imported collection, retrieve each by position and by qualified name,
and execute methods on each in turn. The order SHALL be stable from run
to run for the same configuration. The collection State SHALL hold each
Handler's callback State nested by component path, so that a Handler
`MIXING_CB_DU001` of component `DU` is found by the lookup
`DU/MIXING_CB_DU001`.

#### Scenario: Two Handlers in one collection
- **WHEN** an Invoker's `toy_scaling` collection matches `scaler_a` and
  `scaler_b`
- **THEN** the Invoker sees two callback States, in the same order on
  every run

#### Scenario: Nested lookup by component path
- **WHEN** a collection matches a Handler `MIXING_CB_DU001` of component
  `DU`
- **THEN** the collection holds substate `DU`, which holds
  `MIXING_CB_DU001`, and `DU/MIXING_CB_DU001` finds it

### Requirement: A callback member shares the Invoker's grid and units
In this version an Invoker works in place on the members of the Handler's
callback State, so each bound member SHALL have the Invoker's grid and,
where the interface argument declares a concrete unit, that unit. Units
SHALL be compared as strings. A difference SHALL fail at connect, naming
the argument, the Handler, the Invoker and the differing
characteristics, and stating that cross-grid and cross-unit callbacks are
not supported yet. A member characteristic that is still unresolved
SHALL fail naming the characteristic. An undeclared unit and a unit
placeholder SHALL compare nothing. `provides:` and `receives:` on an
Invoker's import SHALL be a parse-time error.

#### Scenario: Mismatch is an error
- **WHEN** a `toy_scaling` Handler's member `quantity` is on a 2°×2.5°
  grid and the Invoker is on a 4°×5° grid, or the member's units differ
  from the interface's concrete unit
- **THEN** connect fails with a message naming `quantity`, the Handler
  and the Invoker, and the differing characteristic (geometry or units)

#### Scenario: Same grid and units binds
- **WHEN** every member of a Handler shares the Invoker's grid and
  units
- **THEN** connect succeeds and nothing of the Invoker's is wired into
  the member

#### Scenario: Provider declarations are rejected
- **WHEN** an Invoker's import declares `provides:` or `receives:`
- **THEN** reading the specification fails, saying that an Invoker works
  on the members of the callback State it is handed

### Requirement: Callback arguments get transforms between grids and units *(deferred)*
(Deferred: not implemented in this version, decision 24)
A difference is an error (previous requirement). The later design gives the Invoker its own copy
of a member and repairs a mismatch with the ordinary transforms, in
per-method pre-call and post-call networks. A mismatch with no transform
SHALL then be reported as for an ordinary connection.

#### Scenario: Handler on another grid *(deferred)*
- **WHEN** a `toy_scaling` Handler runs on a 2°×2.5° grid and the
  Invoker on a 4°×5° grid
- **THEN** a horizontal regrid is inserted on the `get` return of
  `quantity` and on the `put` delivery of `quantity`

### Requirement: Callback arguments are regridded first-order conservatively by default *(deferred)*
(Deferred: not implemented in this version, decision 24)
No callback argument is regridded in this version. When it lands: unless an interface rule says
otherwise, a callback argument SHALL be regridded with the first-order
conservative method in both directions.
A higher-order method SHALL NOT be used unless an argument asks for it
explicitly. On a return path, the mass part of a delta and every
extensive output SHALL use the same horizontal map.

#### Scenario: Default regrid method *(deferred)*
- **WHEN** a `turbulent_mixing` member is on another grid than the
  Invoker
- **THEN** every inserted horizontal regrid on its arguments uses the
  first-order conservative method

### Requirement: Value-flavour puts return a weighted delta *(deferred)*
(Deferred: not implemented in this version, decision 24)
The transforms exist and are tested stand-alone (tasks
6.2-6.4, scenario M2 below); wiring them into callback arguments is task
6.5. For a `put` argument with `put_flavour: value` whose Handler side is
on another grid, the framework SHALL take a snapshot `c0` of the
Invoker-side copy when `get` delivers it, and at `put` SHALL form
`ΔT = c − c0` on the Invoker grid. When the argument has a weight `w`
(`weight_for`), it SHALL return `ΔO = R†(mT ΔT) / mO`, where `mT` is the
weight delivered to the Invoker at `get`, `mO` the owner's bound weight
read at `put`, and `R†` the first-order conservative map back to the
owner grid; then add `ΔO` to the owner field. Without a weight (an
extensive argument), it SHALL return `R†(ΔT)`. When both sides share a
grid, the Invoker SHALL write the owner field directly, with no
snapshot and no delta.

#### Scenario: Stand-alone weighted delta-back (M2)
- **WHEN** two Invoker cells of area a have `mT = (10, 30)` and
  `ΔT = (4, 0)`, under one owner cell of area 2a with `mO = 20`
- **THEN** the weighted transform gives `ΔO = 1`, a gain of 40a, while
  a plain area average would give `ΔO = 2`, a gain of 80a

#### Scenario: Same grid, no delta (M1) *(deferred)*
(The same-grid part is tested through the lifecycle; only the cross-grid
parts below wait for 6.5.)
- **WHEN** a `turbulent_mixing` owner shares the Invoker's grid
- **THEN** the Invoker mixes the owner's own Field in place and the
  owner field equals the Invoker's result

#### Scenario: Coarser non-nested owner closes its budget (M3) *(deferred)*
- **WHEN** an owner on a non-nested 6°×7.5° grid with non-uniform mass
  receives a `neumann` mixing result
- **THEN** every owner column satisfies `Σk mO,k ΔcO,k = Δt F`
  within 10⁻¹² of the column scale, while the plain regrid of `ΔT`
  leaves a residual of about 1.2% of `Δt F`

### Requirement: Conservative column filling follows delta-back for non-negative owners *(deferred)*
(Deferred: not implemented in this version, decision 24)
With delta-back (task 6.5); the transform is tested
stand-alone (task 6.4, scenario M4 below).

When an owner declares its field `non_negative` with column fill, the
framework SHALL, after applying a delta, move tracer within each column
so that no value is negative and the column total is unchanged. The
fill amount SHALL be available as a diagnostic, separate from the
delta, and nonzero only in columns that went negative.

#### Scenario: Finer nested owner with fill (M4)
- **WHEN** four owner cells under one Invoker cell have bottom-layer
  `c = (0, 2, 0, 2)` and `mO = (10, 30, 10, 30)`, two upper layers with
  `c = 2` and `c = 1` and `mO = 10` in every owner column (so every
  column total stays non-negative after the change), and the Invoker's
  bottom change is −1 with no change in the upper layers
- **THEN** the pre-fill change is `(−2, −2/3, −2, −2/3)`, every owner
  column changes by −20, after the fill every value is non-negative,
  column totals are unchanged, and the fill diagnostic is nonzero only
  in the two columns that went negative

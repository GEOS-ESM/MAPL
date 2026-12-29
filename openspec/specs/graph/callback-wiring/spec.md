# Callback Wiring Specification

## Purpose

Wires the callback data model (`CallbackInterface`/`CallbackStateBinding`)
into a real component hierarchy: resolves an ordinary connection whose
destination item declares an expected `CallbackInterface` against a
flattened, hierarchy-wide qualified-export namespace, materializes
matched callback states into one collection for the receiving component,
and drives per-method invocation so a bound callback method runs exactly
once per logical call, only after every argument it needs is ready.

## Requirements

### Requirement: Descendant exports are visible under a hierarchically-qualified name
For a component's own local view of available exports, every export
advertised by that component itself SHALL be visible under its own
short name, and every export advertised by any descendant component
SHALL additionally be visible under a name qualified by that
descendant's position in the hierarchy, distinguishable from the same
short name exported by a different descendant or by the component
itself.

#### Scenario: A component's own export is visible under its own name
- **WHEN** a component advertises an export
- **THEN** that export is visible in the component's own flattened
  export namespace under its own short name

#### Scenario: A descendant's export is visible under a qualified name
- **WHEN** a descendant component advertises an export
- **THEN** that export is visible in the ancestor's flattened export
  namespace under a name that distinguishes it from an export of the
  same short name advertised elsewhere in the hierarchy

#### Scenario: Two descendants exporting the same short name remain distinguishable
- **WHEN** two different descendant components each advertise an export
  under the same short name
- **THEN** both exports are visible in the ancestor's flattened
  namespace under two distinct qualified names, neither one shadowing
  the other

#### Scenario: Re-querying the namespace does not duplicate an entry
- **WHEN** the flattened export namespace is queried more than once with
  no new export advertised in between
- **THEN** each previously-visible export still appears exactly once

### Requirement: An import declaring an expected callback interface is resolved against the flattened namespace, not by exact name
An ordinarily-declared connection whose destination import declares that
it expects to satisfy a callback interface SHALL be resolved by matching
its declared source pattern against the flattened export namespace
described above, selecting every entry whose qualified name matches and
that implements the expected interface, rather than requiring an
exact-name match against a single component's own directly-declared
exports. A destination import that does not declare an expected
callback interface SHALL continue to be resolved by exact-name matching,
unaffected by this requirement.

#### Scenario: A pattern matching multiple qualified exports selects all of them
- **WHEN** a connection's destination declares an expected callback
  interface and its source pattern matches more than one entry in the
  flattened export namespace, and every match implements the expected
  interface
- **THEN** every matching export is selected, none omitted

#### Scenario: A matching export that does not implement the expected interface is rejected
- **WHEN** a source pattern matches an export that does not implement
  the destination's expected callback interface
- **THEN** that export is not selected, and the rejection is reported
  rather than silently accepted or silently dropped with no trace

#### Scenario: A pattern matching no export resolves to an empty, valid selection
- **WHEN** a destination declaring an expected callback interface has a
  source pattern that matches no entry in the flattened export namespace
- **THEN** resolution completes with an empty selection rather than
  failing, since the qualified-export namespace may still gain matching
  entries later in the advertise sequence

#### Scenario: A destination with no declared callback interface is unaffected
- **WHEN** a connection's destination import does not declare an
  expected callback interface
- **THEN** that import continues to be resolved by ordinary exact-name
  matching, with no flattened-namespace lookup performed for it

### Requirement: Matched callback exports are materialized into one flat collection
Resolving a callback-interface-declaring destination against the
flattened namespace SHALL produce exactly one collection, owned by the
destination component, whose members are the resolved matching exports
— addressable individually by member identity, not merged or flattened
into a single opaque value — and which feeds the destination import as
that import's sole producer. Each member's identity SHALL be the
matching export's own real `NodeId`, used directly; no proxy node SHALL
be created to stand in for a matched export that belongs to a different
component than the destination, per `graph/component-hierarchy`'s
"Cross-component dependency wiring uses real node identities directly"
requirement.

#### Scenario: The materialized collection contains exactly the resolved matches
- **WHEN** a callback-interface-declaring destination resolves to a set
  of matching exports
- **THEN** the destination's materialized collection has exactly one
  member per resolved match, each individually addressable, and no
  additional or missing members

#### Scenario: Re-resolving the same destination does not duplicate collection members
- **WHEN** a callback-interface-declaring destination is resolved more
  than once with no change to the underlying advertised exports
- **THEN** the materialized collection still has exactly one member per
  match, not two

#### Scenario: A matched export's collection member is its own real node identity, with no proxy
- **WHEN** a matched export belongs to a component other than the
  destination component whose collection is being materialized
- **THEN** the collection's member for that match is the matched
  export's own real `NodeId`, not the identity of any intermediate node
  created to stand in for it in the destination's own local storage

### Requirement: A method-level binding identifies its invoked method and its converted arguments
A callback method-level binding SHALL explicitly store: the identity of
the method node it invokes; for each argument converted for the Invoker
that the method declares `in` or `inout`, the owner's item and the
Invoker's item it sends back before the Handler's procedure; for each
one it declares `out` or `inout`, the pair it pulls after; and the
identity of the put network of its (Invoker import, matched Handler
State), which every method of that State shares. A member used in place
records only the method node.

#### Scenario: Method-level binding exposes method node, converted arguments and put network
- **WHEN** a method-level binding is constructed for a bound callback
  method on a member with a converted argument
- **THEN** its invoked method node identity, each converted argument's
  owner and Invoker item identities, and the put network's identity are
  retrievable afterward

### Requirement: Each (Invoker import, matched Handler State) has one put network, shared by its methods
For an argument converted for the Invoker, the system SHALL wire the
"get" direction (from the owner's item, through the conversion, to the
Invoker's own item) into the hierarchy's forward network as a private
chain no other consumer shares, and, when some method declares the
argument `in` or `inout`, SHALL wire the "put" direction (the reverse)
into a put network: one per (Invoker import, matched Handler State),
created at connect, starting at the Invoker's item and ending at the
owner's item. An argument that is only `out` gets no put chain. Each
network SHALL remain acyclic on its own even when their union would not
be. The one-producer rule is per network, so a put-network edge into an
item that also has a forward producer is legal.

At `execute`, per converted argument: for each `in`/`inout` argument the
Invoker item's revision SHALL be advanced and the owner's item pulled
through the put network; then the Handler's procedure SHALL run once;
then for each `out`/`inout` argument the owner item's revision SHALL be
advanced and the Invoker's item pulled through the forward network. Each
pull walks exactly one network. The Invoker still receives the whole
callback State, as its own State; its Info is copied once and never
synced per call.

Status: built for units only (characteristics opt in through
`build_return_transform`). A member that needs no conversion is used in
place on the Handler's State and has no put network.

#### Scenario: Get and put networks are independently constructed
- **WHEN** a converted argument is `in` or `inout` in some method
- **THEN** the owner-to-Invoker chain is in the forward network, the
  Invoker-to-owner chain is in the put network of its (Invoker import,
  Handler State), and the forward network has no Invoker-to-owner edge

#### Scenario: Each network is acyclic on its own even if their union is not
- **WHEN** the get and put edges for the same argument share data items
  such that their combined edge set would contain a cycle
- **THEN** the forward network and the put network each still pass
  acyclicity validation, considered apart from the other

### Requirement: A bound callback method is invoked exactly once, only after every required argument path is ready
Invoking a callback method through its method-level binding SHALL first
send every converted `in` and `inout` argument back to its owner through
the put network, SHALL then invoke the bound method node exactly once,
and SHALL then pull every converted `out` and `inout` argument into the
Invoker's item through the forward network. It SHALL NOT pull an `in`
argument's Invoker item through the forward network before the call,
which would overwrite the Invoker's unsent edits. The method SHALL NOT be
invoked more than once as a side effect of preparing multiple argument
paths.

#### Scenario: Invocation waits until every required argument path is ready
- **WHEN** a callback method's invocation is requested while at least
  one of its required argument paths is not yet ready
- **THEN** the underlying method node is not invoked until every
  required argument path has been prepared

#### Scenario: An inout argument is sent, the method runs once, then it is pulled
- **WHEN** a method declares a converted argument `inout`
- **THEN** the owner's item is updated through the put network before
  the method node is invoked once, and the Invoker's item is updated
  through the forward network after it

#### Scenario: A ready method is invoked exactly once per invocation request
- **WHEN** a callback method's invocation is requested and every
  required argument path is already ready
- **THEN** the underlying method node is invoked exactly once, not once
  per argument path

#### Scenario: Preparing multiple argument paths does not trigger multiple invocations
- **WHEN** a callback method binding's several argument paths become
  ready as part of resolving one invocation request
- **THEN** the underlying method node is invoked exactly once for that
  request, regardless of how many argument paths needed preparation

# Extension chains and field/bundle materialization

Part of skill `graph-architecture` (`.opencode/skills/graph-architecture/SKILL.md`).
Old `docs/graph/ARCHITECTURE.md` section 1.1 text, split from the former `characteristics-and-transforms.md` (now an index). Concrete Transforms: `transforms-implementation.md`; status and harvest: `characteristic-status-and-harvest.md`.

Extension chains: `StateItemCharacteristic%covered_kinds(tip, goal)`
(default: its own kind; the result includes its own kind and only kinds
present in both maps) names the kinds one repair step settles.
`VerticalGridCharacteristic` overrides it: when both maps hold
`VERTICAL_ORIENTATION` the step covers it too, because the column regrid
writes the import's orientation.
`build_chain` keeps a tip map per step, replaces every covered kind with
the goal's value, and skips later mismatches the tip already covers. An
extension node's descriptor is the tip after its step;
`intermediate_node_ids` has one entry per step. Materialization reads
each link's own descriptor.

Materialization: `materialize_field_extension(graph, node_id [, name
[, with_members]], rc)` creates an empty field, calls the node's
`sync_to_info(STRUCTURAL)`, runs `MAPL_FieldEmptyComplete`, and sets
`allocation_status` to `ALLOCATED`. A characteristic must therefore write in `write_info`
(STRUCTURAL) whatever `FieldEmptyComplete` needs. Geom and vgrid come
only from the descriptor; `GraphBuilder` names no characteristic kind or
concrete characteristic type. The descriptor's `fill_value` (recorded by
`advertise_one` for every intent, applied only from the export's) is set on
the field after `FieldEmptyComplete`. `rebuild_field_extension(graph,
node_id, rc)` runs the same build for a node whose payload is already a
Field.
A node's Field is built in three steps on one object: `create_field_extension`
(empty Field, `allocation_status` `CREATED`), `describe_created_field`
(geometry written, ESMF GRIDSET) and `complete_field` (`FieldEmptyComplete`,
fill value, `ALLOCATED`). `materialize_field_extension` completes a CREATED
Field in place and is a no-op for any other existing Field;
`rebuild_field_extension` is a no-op on a created Field. "Graph-created"
means status `CREATED` and an original Field (alias id 0), so a legacy Field
that carries the same status key is not mistaken for one
(`payload_is_created` in `ExtensionMaterialization.F90`).
A node whose descriptor declares a VECTOR or BRACKET goes through the same
statuses with a `FieldBundle` of that type (`is_bundle_class`, `new_bundle`,
`complete_bundle`, `create_members`).
`create_bundle_extension` makes the empty `CREATED` bundle (alias id 0, with
the vector basis, default `NS`, or `bracket_updated`);
`materialize_field_extension` completes a `CREATED` bundle in place: the
descriptor is written, then, when `with_members` is true, a VECTOR gets two
members named for the components and a BRACKET `bracket_size` members (a
missing `bracket_size`, or more than 2, fails), each a complete Field with
units, typekind, geom and fill value (`create_members`); the status becomes
`ALLOCATED`. A completed bundle is left alone. A chain link is
completed without members: the Transform that fills it creates them at
compute. `payload_is_created` is true for such a bundle (an original, with
an allocation status in its Info) as for a Field.
Where the graph fills the user states (switch on, `GRAPH` mode) a
connection allocates nothing. `ensure_export_payload` and
`materialize_extension_chain` (`activate_only`) call
`activate_field_extension` instead: it gives the node an empty `CREATED`
Field (or memberless bundle) if it has none and marks a created payload
`ACTIVE`; an allocated payload is left alone. The owner allocates them at
realize_accepted in `allocate_activated`: declared exports with members,
then every unnamed ACTIVE node of its own graph (chain links, expression
results) without members (`for_each_state_item_node`). Completion keeps the
object, so an import that aliased an ACTIVE producer earlier stays valid.
`advertise_one` creates the Field at advertise for INTERNAL, EXPORT and
IMPORT nodes of FIELD class when graph mode is not `REGISTRY`, and the empty
bundle (`create_bundle_extension`) for every VECTOR item and for a BRACKET
export, whichever way the user-state switch is set. A BRACKET import or
internal gets none (a bracket exists only for ExtData, as an export).
A plain STATE or FIELDBUNDLE (no members, no callback interface) gets an
empty `ESMF_State` or `ESMF_FieldBundle` from `create_passthrough_extension`
(`is_passthrough_node`) at advertise only where the graph fills the user
states (switch on, `GRAPH` mode); the component fills it, the
graph never looks inside, and a connection or re-export aliases it. A plain
and a composite STATE, or two different classes, are not wired together.
Composites and expressions get no payload. A SERVICE item gets an empty `ACTIVE` SERVICE bundle from the
temporary SERVICE support (`service_port_create_bundle`), not from
`create_bundle_extension`. A declared name
containing `/` gets a Field or bundle named by the part after the last slash.
`make_characteristics` records a VECTOR's `vector_basis_kind` and component
names (split from a `(n1,n2) suffix` standard name; none when there is no
tuple) and a BRACKET's `bracket_size` as plain descriptor attributes, like
`fill_value`: never compared or mirrored, only used to shape the members.

Extension chain nodes (`find_or_build_extension_chain`, every chain)
carry a `StateItemDescriptor`: the export's characteristics plus the
import's values for the kinds converted so far.

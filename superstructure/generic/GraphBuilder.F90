#include "MAPL.h"

!------------------------------------------------------------------------------
! GraphBuilder: integration layer between the graph-neutral
! ComponentGraph/DependencyNetwork core and the rest of MAPL
! It is the only layer allowed to depend on both the
! graph core and OuterMetaComponent.
!
! Scope: advertising (StateItemNodes for import/export/internal items),
! connection resolution for MatchConnection (the Connection subtype behind
! OuterMetaComponent%connect_all), extension chains for mismatched pairs
! (mapl_ExtensionResolution_mod), validate/freeze, geometry, state
! population, callback wiring, and run-phase nodes. Not in scope:
! SimpleConnection/ReexportConnection and compiled execution.
!
! Stateless per call: every procedure takes the OuterMetaComponent it
! operates on and reads/writes only that component's ComponentGraph (via
! get_component_graph), plus a named child's graph/spec via
! get_child_component_graph()/get_child_component_spec(). That reach is a
! framework-internal carve-out, not part of
! OuterMetaComponent's public API.
!
! Advertised-item lookup uses ComponentGraph's semantic resource index
! keyed by item_key().
!
! Cross-component connections: node storage is shared hierarchy-wide, so
! a dependency edge references a child's own real NodeId directly; no
! parent-local proxy nodes exist. The edge lives in the network of the
! component that declared the connection.
!
! Two-phase timing mirrors legacy Connection activate()/connect():
!   - graphbuilder_check_unsatisfied_imports(): activate()-time analog;
!     read-only, creates no graph structure. Called via run_activate_hook
!     from initialize_advertise.F90.
!   - graphbuilder_resolve_connections(): connect()-time analog; the real
!     graph mutation (dependency edges, extension chains). Called via
!     run_connect_hook from initialize_accept_transfer.F90.
! Freezing is a separate, later phase (graphbuilder_run_graph_freeze_hook).
!
! Horizontal geometry: not a VariableSpec. GeometrySpec already decides a
! component's geometry (initialize_geom_a/b.F90). GEOM_A/GEOM_B run after
! ADVERTISE, so the geometry hook is called from initialize_geom_b.F90,
! bottom-up, once every component's geom is real.
! graphbuilder_run_geometry_hook only gives that decision graph structure:
!   - graphbuilder_advertise_geometry(): wraps this%get_geom() as a
!     geometry-proxy GraphStateItem registered as a StateItemNode under
!     the reserved GEOMETRY_ITEM_NAME key. It is deliberately not in
!     ComponentSpec%var_specs, so it cannot reach add_to_states or a
!     user-facing state.
!   - graphbuilder_resolve_geometry(): adds a dependency edge for the
!     resolved parent/child relationship, in the pull (from child) and
!     push (to child) directions. A mismatch would mean GeometrySpec and
!     the graph disagree; it is asserted, not trusted.
! The whole geometry path is a no-op when graph_mode() is
! GRAPH_MODE_REGISTRY.
!------------------------------------------------------------------------------
module mapl_GraphBuilder_mod
   use esmf, only: ESMF_Field, ESMF_FieldBundle, ESMF_Geom, ESMF_State, ESMF_STATEINTENT_EXPORT, ESMF_StateIntent_Flag, ESMF_STATEINTENT_IMPORT, ESMF_StateItem_Flag, operator(==)
   use gFTL2_StringVector, only: StringVector
   use mapl_CallbackContractReport_mod, only: format_callback_contract_report
   use mapl_CallbackContractViolation_mod, only: CallbackContractViolation
   use mapl_CallbackInterface_mod, only: CallbackInterface
   use mapl_CallbackInterfaceId_mod, only: CallbackInterfaceId, operator(==)
   use mapl_CallbackInterfaceRegistry_mod, only: get_callback_interface, get_callback_interface_name
   use mapl_CallbackMethodBinding_mod, only: CallbackMethodBinding
   use mapl_CallbackStateBinding_mod, only: CallbackStateBinding
   use mapl_StateItemCharacteristic_mod, only: StateItemCharacteristic, StateItemCharacteristicMap
   use mapl_StateItemCharacteristicKind_mod, only: &
        StateItemCharacteristicKind, operator(==)
   use mapl_ComponentGraph_mod, only: ComponentGraph
   use mapl_ComponentSpec_mod, only: ComponentSpec
   use mapl_Connection_mod, only: Connection
   use mapl_ConnectionPt_mod, only: ConnectionPt
   use mapl_DependencyNetwork_mod, only: DependencyNetwork
   use mapl_DependencyNetworkId_mod, only: DependencyNetworkId
   use mapl_ExtensionMaterialization_mod, only: materialize_field_extension
   use mapl_GraphNode_mod, only: GraphNode
   use mapl_GraphResolutionEntryVector_mod, only: GraphResolutionEntryVector
   use mapl_GraphStateItem_mod, only: GraphStateItem
   use mapl_StateItemDescriptor_mod, only: StateItemDescriptor
   use mapl_KeywordEnforcer_mod, only: KE => KeywordEnforcer
   use mapl_MultiState_mod, only: MultiState
   use mapl_NodeId_mod, only: NodeId, operator(==)
   use mapl_NodeIdLabelMap_mod, only: NodeIdLabelMap
   use mapl_NodeRevision_mod, only: NodeRevision
   use mapl_OuterMetaComponent_mod, only: OuterMetaComponent
   use mapl_PortId_mod, only: PortId
   use mapl_PortIdNodeIdMap_mod, only: PortIdNodeIdMap, PortIdNodeIdMapIterator, operator(/=)
   use mapl_StateItem_mod, only: MAPL_STATEITEM_BRACKET, MAPL_STATEITEM_EXPRESSION, MAPL_STATEITEM_FIELD, MAPL_STATEITEM_FIELDBUNDLE, MAPL_STATEITEM_SERVICE, MAPL_STATEITEM_STATE, MAPL_STATEITEM_VECTOR, MAPL_STATEITEM_VECTORBRACKET, MAPL_STATEITEM_WILDCARD
   use mapl_StateItemKeyPrefix_mod, only: INTERNAL_ITEM_KEY_PREFIX
   use mapl_StateItemMemberMap_mod, only: StateItemMemberMap
   use mapl_StateItemNode_mod, only: StateItemNode
   use mapl_VariableSpec_mod, only: VariableSpec
   use mapl_VariableSpecVector_mod, only: VariableSpecVectorIterator, operator(/=)
   use mapl_VerticalGrid_mod, only: VerticalGrid
   use mapl_VirtualConnectionPt_mod, only: VirtualConnectionPt
   use mapl_ErrorHandling_mod
   implicit none(type, external)
   private

   public :: GraphBuilder
   public :: item_key
   ! Called from GraphBuilder_Advertising_smod.F90 and
   ! GraphBuilder_CallbackWiring_smod.F90; public for the same gfortran
   ! cross-submodule-linkage reason as is_self below.
   public :: matching_internal_item_names
   ! Public because gfortran gives an ordinary (non-`module`) procedure in
   ! a private-by-default module internal linkage, so a separately
   ! compiled submodule cannot link to it (NAG does not have this
   ! limitation). Each is called from at least one submodule.
   public :: is_self
   public :: itemtype_name
   public :: for_each_descendant
   ! Called from GraphBuilder_CallbackWiring_smod.F90 as well as its home
   ! submodule; public for the same gfortran cross-submodule-linkage reason.
   public :: materialize_extension_chain
   ! Called from GraphBuilder_ImportExportPropagation_smod.F90 (reexport_one)
   ! and resolve_callback_import's plain-name/merge lookups; public for the
   ! same gfortran cross-submodule-linkage reason.
   public :: find_export_port_node_ids
   ! Public so tests and other code that identify a geometry node need not
   ! duplicate the key format.
   public :: GEOMETRY_ITEM_NAME

   ! Public so tests can exercise callback resolution steps directly,
   ! not only through GraphBuilder%resolve_connections() and
   ! check_unsatisfied_imports().
   public :: QualifiedExportEntry
   public :: build_qualified_export_namespace
   public :: resolve_callback_import
   public :: export_conforms_to_interface
   public :: materialize_callback_collection
   public :: build_callback_state_binding
   public :: build_callback_method_binding
   public :: build_callback_bindings_for_match
   public :: callback_method_binding_key
   public :: callback_member_key
   public :: callback_view_key
   public :: callback_snapshot_key
   public :: extend_callback_collection
   public :: invoke_callback_method

   ! Per-call Invoker-side handle/iterator over a collection node's bound
   ! Handler members. Declared here, not a standalone module, so their
   ! submodule implementation reaches invoke_callback_method/
   ! callback_method_binding_key by host association with no new `use`
   ! and no circularity.
   public :: CallbackMemberHandle
   public :: CallbackCollectionIterator
   public :: begin_callback_collection

   ! Shared multi-level qualified-path resolution, used by callback and
   ! ordinary connection resolution. Public for the same gfortran
   ! cross-submodule-linkage reason as is_self above.
   public :: resolve_qualified_component

   ! Same gfortran cross-submodule-linkage reason as is_self above:
   ! called from GraphBuilder_LifecycleHooks_smod.F90. graphbuilder_unresolved_import_node_ids
   ! is implemented in GraphBuilder_ConnectionMatching_smod.F90; the three
   ! run_*_hook procedures in GraphBuilder_ImportExportPropagation_smod.F90;
   ! graphbuilder_allocate_activated in
   ! GraphBuilder_StatePopulation_smod.F90.
   public :: UnresolvedImportEntry
   public :: graphbuilder_unresolved_import_node_ids
   public :: graphbuilder_run_propagate_hook
   public :: graphbuilder_run_export_propagate_hook
   public :: graphbuilder_run_reexport_hook
   public :: graphbuilder_allocate_activated
   public :: graphbuilder_realize_callback_states
   public :: graphbuilder_fill_callback_collections
   public :: add_member_at_path
   public :: check_callback_member_paths

   ! Stateless by design: every bound procedure still takes the
   ! OuterMetaComponent it operates on. All bindings are NOPASS, e.g.
   ! `gb = GraphBuilder(); call gb%run_advertise_hook(this)`.
   type :: GraphBuilder
   contains
      procedure, nopass :: advertise => graphbuilder_advertise
      procedure, nopass :: check_unsatisfied_imports => graphbuilder_check_unsatisfied_imports
      procedure, nopass :: resolve_connections => graphbuilder_resolve_connections
      procedure, nopass :: freeze => graphbuilder_freeze
      procedure, nopass :: build_label_map => graphbuilder_build_label_map
      procedure, nopass :: run_advertise_hook => graphbuilder_run_advertise_hook
      ! For each direct child, mirrors that child's still-unresolved
      ! imports into THIS component's import-port table under the
      ! child's own real NodeId (no search, no proxy, no composite
      ! wrapper). Called from initialize_advertise.F90 right after
      ! recurse() returns and before this component's run_activate_hook.
      procedure, nopass :: run_propagate_hook => graphbuilder_run_propagate_hook
      ! Export propagation, symmetric to run_propagate_hook but
      ! unconditional (no "already resolved" gate), matching legacy
      ! propagate_exports_subregistry. Called from initialize_advertise.F90
      ! where legacy calls registry%propagate_exports.
      procedure, nopass :: run_export_propagate_hook => graphbuilder_run_export_propagate_hook
      ! Gives each ReexportConnection of `this` an export port under the
      ! destination name, bound to the source's existing node. Called from
      ! initialize_advertise.F90 after run_advertise_hook and before the
      ! export propagation of this component's parent reads these ports.
      procedure, nopass :: run_reexport_hook => graphbuilder_run_reexport_hook
      ! Completes and allocates every ACTIVE item at REALIZE_ACCEPTED.
      procedure, nopass :: allocate_activated => &
           graphbuilder_allocate_activated
      procedure, nopass :: realize_callback_states => graphbuilder_realize_callback_states
      ! Fills each callback-interface IMPORT's matched collection with a
      ! named alias of every matched Handler's own composite ESMF_State,
      ! then aliases the collection into import_state. The IMPORT-side
      ! analog of realize_callback_states.
      procedure, nopass :: fill_callback_collections => graphbuilder_fill_callback_collections
      procedure, nopass :: run_activate_hook => graphbuilder_run_activate_hook
      procedure, nopass :: run_connect_hook => graphbuilder_run_connect_hook
      ! Resolves an EXPRESSION item's named variable references against
      ! already-advertised sibling exports and wires in its
      ! ExpressionTransform's TransformGraphNode. Idempotent
      ! (resource-index guard). Separate from resolve_one's pairwise loop
      ! and from ExtensionResolution's build_chain. Called from
      ! initialize_accept_transfer.F90 right after run_connect_hook, so
      ! every sibling export is already advertised.
      procedure, nopass :: run_expression_hook => graphbuilder_run_expression_hook
      ! Temporary SERVICE support (GraphBuilder_ServicePort_smod.F90).
      procedure, nopass :: service_port_connect => &
           graphbuilder_service_port_connect
      ! GENERIC_INIT_GRAPH_FREEZE entry point
      ! (OuterMetaComponent/initialize_graph_freeze.F90), called once on
      ! the hierarchy root only. Freezes every component's graph in one
      ! tree walk, then fails if any required import remains unresolved
      ! anywhere in the hierarchy.
      procedure, nopass :: run_graph_freeze_hook => graphbuilder_run_graph_freeze_hook
      ! In strict validation mode, fails if any pair in the subtree was left
      ! unwired as UNSUPPORTED; otherwise a no-op. Joins
      ! run_graph_freeze_hook once legacy no longer connects such pairs.
      procedure, nopass :: check_unsupported_pairs => graphbuilder_check_unsupported_pairs
      ! No-op when this%graph_mode() is GRAPH_MODE_REGISTRY.
      procedure, nopass :: run_geometry_hook => graphbuilder_run_geometry_hook
      ! Fills DEFERRED item characteristics from the component's default
      ! geom (GEOM_B) or from the geom the component put on the item
      ! (harvest, called at connect time).
      procedure, nopass :: resolve_deferred => graphbuilder_resolve_deferred
      procedure, nopass :: harvest_deferred => graphbuilder_harvest_deferred
      ! Graph-native equivalent of StateRegistry%add_to_states: inserts
      ! each resolved Field item into a real ESMF_State under its short
      ! name. A real producer only in GRAPH_MODE_GRAPH. rc-returning for
      ! direct tests; run_populate_state_hook is the real
      ! GENERIC_INIT_ACCEPT_TRANSFER entry.
      procedure, nopass :: populate_state => graphbuilder_populate_state
      procedure, nopass :: run_populate_state_hook => graphbuilder_run_populate_state_hook
      ! Fills the import/export States the PARENT sees (legacy
      ! add_to_states mode='outer') with the same Fields as the user
      ! states. GRAPH_MODE_GRAPH with this%graph_populates_user_states() only.
      procedure, nopass :: populate_outer_state => graphbuilder_populate_outer_state
      procedure, nopass :: run_populate_outer_hook => graphbuilder_run_populate_outer_hook
      ! Dormant: no lifecycle hook builds the run-phase node; see
      ! graphbuilder_build_run_phase_node for what reviving it needs.
      procedure, nopass :: build_run_phase_node => graphbuilder_build_run_phase_node
      ! Pulls the component's own imports through the forward network
      ! before its run (ComponentGraph%update() only, never a
      ! MethodGraphNode or a second driver%run()), and advances its own
      ! exports after a successful run. Called from run_user.F90. No-op
      ! outside GRAPH_MODE_GRAPH.
      procedure, nopass :: run_pull_hook => graphbuilder_run_pull_hook
      procedure, nopass :: run_advance_hook => graphbuilder_run_advance_hook
   end type GraphBuilder

   ! Matches StateRegistry_Hierarchy_smod's own SELF sentinel
   ! (superstructure/generic/registry/StateRegistry_Hierarchy_smod.F90):
   ! a ConnectionPt component_name of "<self>" always refers to the
   ! component the connection was declared on.
   character(*), parameter :: SELF_COMPONENT_NAME = '<self>'

   ! Reserved item name for a component's resolved horizontal geometry,
   ! indexed with item_key() like ordinary items but never inserted into
   ! ComponentSpec%var_specs, so it cannot reach add_to_states or a
   ! user-facing state.
   character(*), parameter :: GEOMETRY_ITEM_NAME = 'MAPL_Geometry'

   ! Per-match callback for for_each_matching_import(). Callers pass an
   ! internal procedure so it can host-associate its context (this,
   ! src_pt, unresolved, ...). The argument is a StateItemNode because
   ! for_each_matching_import iterates the destination graph's import
   ! ports, not var_specs.
   abstract interface
      subroutine I_match_op(node, rc)
         import StateItemNode
         class(StateItemNode), target, intent(in) :: node
         integer, optional, intent(out) :: rc
      end subroutine I_match_op
   end interface

   ! Per-connection callback for for_each_connection_pair(), called only for
   ! a MatchConnection or SimpleConnection. Setting done stops the iteration.
   abstract interface
      subroutine I_pair_op(conn, done, rc)
         import Connection
         class(Connection), target, intent(in) :: conn
         logical, intent(out) :: done
         integer, optional, intent(out) :: rc
      end subroutine I_pair_op
   end interface

   ! Per-component callbacks for for_each_child() and for_each_descendant().
   ! Callers pass an internal procedure that host-associates its context.
   ! Clearing descend skips meta's subtree in for_each_descendant().
   abstract interface
      subroutine I_child_op(child_name, child_meta, rc)
         import OuterMetaComponent
         character(*), intent(in) :: child_name
         class(OuterMetaComponent), target, intent(inout) :: child_meta
         integer, optional, intent(out) :: rc
      end subroutine I_child_op

      subroutine I_component_op(meta, descend, rc)
         import OuterMetaComponent
         class(OuterMetaComponent), target, intent(inout) :: meta
         logical, intent(out) :: descend
         integer, optional, intent(out) :: rc
      end subroutine I_component_op
   end interface

   ! One entry in the flattened qualified-export namespace
   ! (build_qualified_export_namespace). comp_path is '' for the
   ! namespace root's own export, else the '/'-joined descendant path
   ! (e.g. 'CHEM/DU'). Public, not opaque: matching and interface
   ! conformance need the VariableSpec, and resolving a match to a NodeId
   ! needs comp_path.
   type :: QualifiedExportEntry
      character(:), allocatable :: qualified_name
      character(:), allocatable :: comp_path
      type(VariableSpec) :: var_spec
   end type QualifiedExportEntry

   ! One entry in graphbuilder_unresolved_import_node_ids's scan result:
   ! a still-unresolved import, by short_name (for GraphResolutionEntry
   ! reporting) and its already-real node_id (what
   ! graphbuilder_run_propagate_hook mirrors, no copy).
   type :: UnresolvedImportEntry
      character(:), allocatable :: short_name
      type(NodeId) :: node_id
   end type UnresolvedImportEntry

   ! One matched Handler member, reached through
   ! CallbackCollectionIterator%current(): the member's own composite
   ! ESMF_State plus enough of the collection node's bound-method lookup
   ! to invoke one by name. Only valid immediately after the %current()
   ! call that produced it - see CallbackCollectionIterator's own doc
   ! comment on the advance-first loop idiom. %execute() runs the
   ! conformance check first when the State has not been checked yet;
   ! %check_conformance() requests it explicitly.
   type :: CallbackMemberHandle
      type(ComponentGraph), pointer :: graph => null()
      class(StateItemNode), pointer :: collection_node => null()
      character(:), allocatable :: member_qualified_name
      type(ESMF_State) :: member_state
      ! The interface the Invoker's import declares: what a later
      ! conformance check compares the handed State against.
      type(CallbackInterfaceId) :: interface_id
      ! Set when some argument is converted for this Invoker: the node of
      ! the Invoker's own State, which get_state hands out instead.
      type(NodeId) :: view_node_id
   contains
      procedure :: execute => callback_member_handle_execute
      procedure :: check_conformance => callback_member_handle_check_conformance
      procedure :: get_state => callback_member_handle_get_state
      procedure :: get_interface_id => callback_member_handle_get_interface_id
      procedure :: get_member_qualified_name => callback_member_handle_get_member_qualified_name
   end type CallbackMemberHandle

   ! An Invoker's walk over one callback collection's matched Handler
   ! members, in the order begin_callback_collection pre-collected them
   ! (StateItemMemberMap iteration order is not guaranteed to be
   ! declaration/resolution order). Advance-first, like a Fortran DO: a
   ! freshly built iterator sits "before first" - call %advance() once
   ! before trusting %done() or calling %current(). %current() called
   ! before any %advance(), or once %done() is true, is a caller-ordering
   ! bug and fails loudly rather than indexing past the collected name
   ! list. collection_node is a raw pointer into the hierarchy's
   ! ComponentGraph; callback execution only happens once the graph is
   ! frozen (ComponentGraph%register_node asserts not finalized/frozen),
   ! so no new node can appear while an iterator is alive and the
   ! pointer stays valid for its whole lifetime. %check_all() checks every
   ! member (once each) without moving the iterator.
   type :: CallbackCollectionIterator
      type(ComponentGraph), pointer :: graph => null()
      class(StateItemNode), pointer :: collection_node => null()
      ! Collected once at construction: the established idiom
      ! (GraphBuilder_CallbackRealization_smod.F90) for walking a
      ! StateItemMemberMap without holding a live map iterator across
      ! intervening calls.
      type(StringVector) :: member_names
      integer :: position = 0
      type(CallbackInterfaceId) :: interface_id
   contains
      procedure :: advance => callback_collection_iterator_advance
      procedure :: done => callback_collection_iterator_done
      procedure :: current => callback_collection_iterator_current
      procedure :: check_all => callback_collection_iterator_check_all
   end type CallbackCollectionIterator

   ! Upper bound on callback argument names stored in fixed-width arrays.
   integer, parameter :: MAX_CALLBACK_ARGUMENT_NAME_LEN = 128

   ! ---- Interface block: one declaration per procedure whose body is in
   ! a submodule ----

   interface

      ! Advertising procedures (GraphBuilder_Advertising_smod.F90)
   module subroutine graphbuilder_advertise(this, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      integer, optional, intent(out) :: rc

   end subroutine graphbuilder_advertise
   module subroutine advertise_one(graph, var_spec, create_fields, &
        create_passthrough, activate_all_imports, activate_all_exports, rc)
      type(ComponentGraph), target, intent(inout) :: graph
      type(VariableSpec), intent(in) :: var_spec
      logical, intent(in) :: create_fields
      logical, intent(in) :: create_passthrough
      logical, intent(in) :: activate_all_imports
      logical, intent(in) :: activate_all_exports
      integer, optional, intent(out) :: rc

   end subroutine advertise_one

      ! Temporary SERVICE support (GraphBuilder_ServicePort_smod.F90)
   module subroutine service_port_create_bundle(graph, node_id, name, rc)
      type(ComponentGraph), target, intent(inout) :: graph
      type(NodeId), intent(in) :: node_id
      character(*), intent(in) :: name
      integer, optional, intent(out) :: rc
   end subroutine service_port_create_bundle

   logical module function service_port_in_both_states(graph, node_id)
      type(ComponentGraph), target, intent(in) :: graph
      type(NodeId), intent(in) :: node_id
   end function service_port_in_both_states

   logical module function service_port_owns_pair(export_item, import_item)
      type(StateItemDescriptor), intent(in) :: export_item
      type(StateItemDescriptor), intent(in) :: import_item
   end function service_port_owns_pair

   module subroutine graphbuilder_service_port_connect(this, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      integer, optional, intent(out) :: rc
   end subroutine graphbuilder_service_port_connect

      ! Ordinary connection resolution procedures, split by concern:
      ! GraphBuilder_ConnectionMatching_smod.F90 (match-connection resolution,
      ! most procedures below), GraphBuilder_ImportExportPropagation_smod.F90
      ! (the run_propagate/run_export_propagate/run_reexport hooks),
      ! GraphBuilder_ConnectionDestinations_smod.F90 (resolve_inout_destination),
      ! and GraphBuilder_PayloadMaterialization_smod.F90 (try_alias_export_field).
      ! graphbuilder_allocate_activated and find_export_node_id
      ! are noted individually below; they are not part of this split.
   module subroutine graphbuilder_check_unsatisfied_imports(this, unusable, unresolved_imports, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      class(KE), optional, intent(in) :: unusable
      type(GraphResolutionEntryVector), optional, intent(out) :: unresolved_imports
      integer, optional, intent(out) :: rc

   end subroutine graphbuilder_check_unsatisfied_imports
   ! Imports in `child_meta`'s import-port table that are still unresolved
   ! at ADVERTISE time. "Resolved" cannot be read from dependency edges
   ! (none exist yet; they are added at ACCEPT_TRANSFER), nor from
   ! graphbuilder_check_unsatisfied_imports on the child alone (it only
   ! sees connections the child itself declares, missing a parent's
   ! connection naming the child, and mirroring an already-resolved
   ! import risks a two-producer violation in the forward network). An import is
   ! unresolved iff NEITHER (a) a Match/SimpleConnection declared on `child_meta`
   ! whose destination resolves back to it, NOR (b) one declared on
   ! `this_parent` whose destination resolves to `child_meta`, finds a
   ! matching source export (source_satisfies_import, as a positive match).
   ! `child_meta` MUST be a direct child of `this_parent`. Read-only.
   module function graphbuilder_unresolved_import_node_ids(this_parent, child_meta, rc) result(unresolved)
      class(OuterMetaComponent), target, intent(inout) :: this_parent
      class(OuterMetaComponent), target, intent(inout) :: child_meta
      integer, optional, intent(out) :: rc
      type(UnresolvedImportEntry), allocatable :: unresolved(:)

   end function graphbuilder_unresolved_import_node_ids
   ! For each direct child C of `this` (unconditionally), mirrors C's
   ! still-unresolved imports (graphbuilder_unresolved_import_node_ids)
   ! into `this`'s import-port table under C's own real NodeId; no new
   ! node. Called from initialize_advertise.F90 right after
   ! run_activate_hook, not before: like legacy's
   ! propagate_unsatisfied_imports, it needs the child's activate-time
   ! resolution done first, or already-resolved imports would be
   ! mirrored upward needlessly.
    module subroutine graphbuilder_run_propagate_hook(this)
       class(OuterMetaComponent), target, intent(inout) :: this

    end subroutine graphbuilder_run_propagate_hook
    ! For each direct child C of `this` (unconditionally), propagates C's
    ! export-port entries into `this`'s export-port table under C's own
    ! real NodeId, like run_propagate_hook. Unlike imports, the entry's
    ! effective name is qualified with C's name (C_name/short_name),
    ! following legacy propagate_exports_virtual_pt: an already-qualified
    ! name passes through unchanged at higher levels (export E of A is A/E
    ! in the parent and still A/E in the grandparent). The qualified name
    ! is never written to the node's short_name (that belongs to the
    ! advertising component); it lives only in the export-port table
    ! (ComponentGraph%add_export_port qualified_name), which
    ! find_export_node matches against.
    module subroutine graphbuilder_run_export_propagate_hook(this)
       class(OuterMetaComponent), target, intent(inout) :: this

    end subroutine graphbuilder_run_export_propagate_hook

    ! For each ReexportConnection of `this`, adds an export port named by the
    ! destination, bound to the source's existing NodeId (no new node; an
    ! INTERNAL source stays INTERNAL, only its visibility changes). The source
    ! is an own internal (found by resource index) or an exported item of any
    ! descendant (found by export-port name, so a propagated name resolves).
    ! Fails if the source does not exist or the destination name is already
    ! taken by a different node. Unlike its neighbours this hook propagates
    ! failure: a re-export that cannot resolve must not be silent.
    module subroutine graphbuilder_run_reexport_hook(this, rc)
       class(OuterMetaComponent), target, intent(inout) :: this
       integer, optional, intent(out) :: rc
    end subroutine graphbuilder_run_reexport_hook
   ! Implemented in GraphBuilder_StatePopulation_smod.F90; declared here
   ! only to sit with the other per-hook interfaces.
   module subroutine graphbuilder_allocate_activated(this, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      integer, optional, intent(out) :: rc
   end subroutine graphbuilder_allocate_activated
   module subroutine graphbuilder_realize_callback_states(this, export_state, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      type(ESMF_State), intent(inout) :: export_state
      integer, optional, intent(out) :: rc
   end subroutine graphbuilder_realize_callback_states
   module subroutine graphbuilder_fill_callback_collections(this, import_state, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      type(ESMF_State), intent(inout) :: import_state
      integer, optional, intent(out) :: rc
   end subroutine graphbuilder_fill_callback_collections
   module subroutine add_member_at_path(collection_state, path, member_state, rc)
      type(ESMF_State), intent(inout) :: collection_state
      character(*), intent(in) :: path
      type(ESMF_State), intent(in) :: member_state
      integer, optional, intent(out) :: rc
   end subroutine add_member_at_path
   module subroutine check_callback_member_paths(member_names, rc)
      type(StringVector), intent(in) :: member_names
      integer, optional, intent(out) :: rc
   end subroutine check_callback_member_paths
   module subroutine for_each_matching_import(dst_graph, dst_pt, op, rc)
      type(ComponentGraph), target, intent(in) :: dst_graph
      type(ConnectionPt), intent(in) :: dst_pt
      procedure(I_match_op) :: op
      integer, optional, intent(out) :: rc

   end subroutine for_each_matching_import
   module subroutine check_match_connection_unsatisfied(this, conn, unresolved, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      class(Connection), intent(in) :: conn
      type(GraphResolutionEntryVector), intent(inout) :: unresolved
      integer, optional, intent(out) :: rc

   end subroutine check_match_connection_unsatisfied
   module subroutine graphbuilder_activate_connected_items(this, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      integer, optional, intent(out) :: rc

   end subroutine graphbuilder_activate_connected_items
    module subroutine graphbuilder_resolve_connections(this, unusable, unresolved_imports, &
         unsupported_characteristics, connection_conflicts, connection_warnings, callback_failures, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      class(KE), optional, intent(in) :: unusable
      type(GraphResolutionEntryVector), optional, intent(out) :: unresolved_imports
      ! Matched pairs whose mismatch has no registered extension provider
      ! (mapl_ExtensionResolution_mod); distinct from unresolved_imports,
      ! which means "no export at all".
      type(GraphResolutionEntryVector), optional, intent(out) :: unsupported_characteristics
      ! Matched pairs that can never connect (a characteristic's build_transform
      ! reports them incompatible); the entry reason names the kind and both values.
      type(GraphResolutionEntryVector), optional, intent(out) :: connection_conflicts
      ! Wired pairs with a tolerated mismatch (StateItemCharacteristic%match_warning).
      type(GraphResolutionEntryVector), optional, intent(out) :: connection_warnings
      ! When present, a callback destination whose wiring fails is recorded
      ! here (reason = report text) and the pass continues, so the caller
      ! can fail the phase with every report. When absent, the failure is
      ! returned in rc.
      type(GraphResolutionEntryVector), optional, intent(out) :: callback_failures
      integer, optional, intent(out) :: rc

    end subroutine graphbuilder_resolve_connections
   module subroutine resolve_match_connection(this, conn, unresolved, unsupported, conflicts, warnings, callback_failures, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      class(Connection), intent(in) :: conn
      type(GraphResolutionEntryVector), intent(inout) :: unresolved
      type(GraphResolutionEntryVector), intent(inout) :: unsupported
      type(GraphResolutionEntryVector), intent(inout) :: conflicts
      type(GraphResolutionEntryVector), intent(inout) :: warnings
      type(GraphResolutionEntryVector), optional, intent(inout) :: callback_failures
      integer, optional, intent(out) :: rc

   end subroutine resolve_match_connection
   ! Shared helper, implemented in GraphBuilder_ConnectionResolution_smod.F90
   ! (grouped there with the other shared helpers below, not with the
   ! match-connection procedures above).
   logical module function find_export_node_id(this, comp_name, short_name, export_node_id, export_node, rc) result(found)
      class(OuterMetaComponent), target, intent(inout) :: this
      character(*), intent(in) :: comp_name
      character(*), intent(in) :: short_name
      type(NodeId), intent(out) :: export_node_id
      class(StateItemNode), pointer, intent(out) :: export_node
      integer, optional, intent(out) :: rc

   end function find_export_node_id
   module subroutine resolve_inout_destination(this, src_pt, dst_pt, dst_node, effective_src_name, unsupported, &
        conflicts, warnings, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      type(ConnectionPt), intent(in) :: src_pt
      type(ConnectionPt), intent(in) :: dst_pt
      class(StateItemNode), target, intent(in) :: dst_node
      character(*), intent(in) :: effective_src_name
      type(GraphResolutionEntryVector), intent(inout) :: unsupported
      type(GraphResolutionEntryVector), intent(inout) :: conflicts
      type(GraphResolutionEntryVector), intent(inout) :: warnings
      integer, optional, intent(out) :: rc

   end subroutine resolve_inout_destination
   module subroutine try_alias_export_field(this, export_comp_name, export_port_name, &
        graph, node_id, found, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      character(*), intent(in) :: export_comp_name
      character(*), intent(in) :: export_port_name
      type(ComponentGraph), target, intent(inout) :: graph
      type(NodeId), intent(in) :: node_id
      logical, intent(out) :: found
      integer, optional, intent(out) :: rc

   end subroutine try_alias_export_field

      ! Connection-resolution helpers shared across more than one of
      ! GraphBuilder_ConnectionResolution_smod.F90 (where each is implemented),
      ! GraphBuilder_ConnectionMatching_smod.F90, GraphBuilder_ConnectionDestinations_smod.F90,
      ! GraphBuilder_ImportExportPropagation_smod.F90, GraphBuilder_PayloadMaterialization_smod.F90
      ! and GraphBuilder_ExpressionResolution_smod.F90.
   module subroutine push_warnings(warnings, component_name, short_name, &
        messages, logger_names)
      type(GraphResolutionEntryVector), intent(inout) :: warnings
      character(*), intent(in) :: component_name
      character(*), intent(in) :: short_name
      type(StringVector), target, intent(in) :: messages
      type(StringVector), target, intent(in) :: logger_names

   end subroutine push_warnings
   module subroutine push_entry(entries, dst_pt, dst_node, reason)
      type(GraphResolutionEntryVector), intent(inout) :: entries
      type(ConnectionPt), intent(in) :: dst_pt
      class(StateItemNode), intent(in) :: dst_node
      character(*), optional, intent(in) :: reason

   end subroutine push_entry
   logical module function record_second_producer(graph, source_id, import_id, dst_pt, dst_node, conflicts)
      type(ComponentGraph), intent(in) :: graph
      type(NodeId), intent(in) :: source_id
      type(NodeId), intent(in) :: import_id
      type(ConnectionPt), intent(in) :: dst_pt
      class(StateItemNode), intent(in) :: dst_node
      type(GraphResolutionEntryVector), intent(inout) :: conflicts

   end function record_second_producer
   module function effective_source_name(conn, dst_node) result(name)
      class(Connection), intent(in) :: conn
      class(StateItemNode), intent(in) :: dst_node
      character(:), allocatable :: name

   end function effective_source_name
   logical module function is_wildcard_member_shape(entry)
      type(QualifiedExportEntry), intent(in) :: entry

   end function is_wildcard_member_shape
   module subroutine for_each_connection_pair(owner, op, rc)
      class(OuterMetaComponent), target, intent(inout) :: owner
      procedure(I_pair_op) :: op
      integer, optional, intent(out) :: rc

   end subroutine for_each_connection_pair
   logical module function source_satisfies_import(owner, conn, node, src_meta, rc) result(satisfied)
      class(OuterMetaComponent), target, intent(inout) :: owner
      class(Connection), intent(in) :: conn
      class(StateItemNode), target, intent(in) :: node
      class(OuterMetaComponent), target, optional, intent(inout) :: src_meta
      integer, optional, intent(out) :: rc

   end function source_satisfies_import
   module function find_export_node(src_meta, short_name) result(export_node)
      class(OuterMetaComponent), target, intent(inout) :: src_meta
      character(*), intent(in) :: short_name
      class(StateItemNode), pointer :: export_node

   end function find_export_node
   module function resolve_local_node_id(this, comp_name, state_intent, short_name, rc) result(node_id)
      class(OuterMetaComponent), target, intent(inout) :: this
      character(*), intent(in) :: comp_name
      type(ESMF_StateIntent_Flag), intent(in) :: state_intent
      character(*), intent(in) :: short_name
      integer, optional, intent(out) :: rc
      type(NodeId) :: node_id

   end function resolve_local_node_id
   logical module function is_ordinary_resolvable_import(node) result(is_ordinary)
      class(StateItemNode), target, intent(in) :: node

   end function is_ordinary_resolvable_import
   module function mutable_descriptor(graph, node_id, rc) result(descriptor)
      type(ComponentGraph), target, intent(in) :: graph
      type(NodeId), intent(in) :: node_id
      integer, optional, intent(out) :: rc
      type(StateItemDescriptor), pointer :: descriptor

   end function mutable_descriptor
      ! Destination-kind resolvers implemented in
      ! GraphBuilder_ConnectionDestinations_smod.F90, called from
      ! GraphBuilder_ConnectionMatching_smod.F90's resolve_match_connection.
   module subroutine resolve_callback_destination(this, src_pt, dst_pt, dst_short_name, expected_interface_id, rejected, failure_report, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      type(ConnectionPt), intent(in) :: src_pt
      type(ConnectionPt), intent(in) :: dst_pt
      character(*), intent(in) :: dst_short_name
      type(CallbackInterfaceId), intent(in) :: expected_interface_id
      type(StringVector), optional, intent(out) :: rejected
      character(:), allocatable, optional, intent(out) :: failure_report
      integer, optional, intent(out) :: rc

   end subroutine resolve_callback_destination
   module subroutine resolve_wildcard_destination(this, src_pt, dst_pt, dst_node, unresolved, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      type(ConnectionPt), intent(in) :: src_pt
      type(ConnectionPt), intent(in) :: dst_pt
      class(StateItemNode), target, intent(in) :: dst_node
      type(GraphResolutionEntryVector), intent(inout) :: unresolved
      integer, optional, intent(out) :: rc

   end subroutine resolve_wildcard_destination
      ! Payload-materialization procedures implemented in
      ! GraphBuilder_PayloadMaterialization_smod.F90, called from
      ! GraphBuilder_ConnectionMatching_smod.F90 and
      ! GraphBuilder_ExpressionResolution_smod.F90.
   module subroutine ensure_export_payload(this, alias_comp, alias_name, graph, node_id, export_item, import_item, &
        materialize_name, try_alias, failure, chain_input, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      character(*), intent(in) :: alias_comp
      character(*), intent(in) :: alias_name
      type(ComponentGraph), target, intent(inout) :: graph
      type(NodeId), intent(in) :: node_id
      type(StateItemDescriptor), intent(in) :: export_item
      type(StateItemDescriptor), intent(in) :: import_item
      character(*), intent(in) :: materialize_name
      logical, intent(in) :: try_alias
      character(:), allocatable, intent(out) :: failure
      class(StateItemNode), target, optional, intent(in) :: chain_input
      integer, optional, intent(out) :: rc

   end subroutine ensure_export_payload
   ! Materializes every entry of intermediate_node_ids (in order), each from
   ! that extension node's own descriptor - shared with callback argument
   ! wiring (GraphBuilder_CallbackWiring_smod.F90), not only ordinary
   ! connection resolution.
   module subroutine materialize_extension_chain(export_item, import_item, &
        intermediate_node_ids, graph, failure_reason, rc, name)
      type(StateItemDescriptor), intent(in) :: export_item
      type(StateItemDescriptor), intent(in) :: import_item
      type(NodeId), intent(in) :: intermediate_node_ids(:)
      type(ComponentGraph), target, intent(inout) :: graph
      character(:), allocatable, intent(out) :: failure_reason
      integer, optional, intent(out) :: rc
      character(*), optional, intent(in) :: name

   end subroutine materialize_extension_chain
      ! Expression-item evaluation builder implemented in
      ! GraphBuilder_ExpressionResolution_smod.F90, called from
      ! GraphBuilder_ConnectionMatching_smod.F90's resolve_match_connection.
   module subroutine build_expression_evaluation(this, graph, net_id, src_comp, &
        export_node, import_item, result_id, evaluated, problem, conflict, &
        waiting, strict, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      type(ComponentGraph), target, intent(inout) :: graph
      type(DependencyNetworkId), intent(in) :: net_id
      character(*), intent(in) :: src_comp
      class(StateItemNode), target, intent(in) :: export_node
      type(StateItemDescriptor), intent(in) :: import_item
      type(NodeId), intent(out) :: result_id
      logical, intent(out) :: evaluated
      character(:), allocatable, intent(out) :: problem
      character(:), allocatable, intent(out) :: conflict
      logical, intent(inout) :: waiting
      logical, intent(out) :: strict
      integer, optional, intent(out) :: rc

   end subroutine build_expression_evaluation

      ! Horizontal geometry procedures (GraphBuilder_Geometry_smod.F90)
   module subroutine graphbuilder_run_geometry_hook(this)
      class(OuterMetaComponent), target, intent(inout) :: this

   end subroutine graphbuilder_run_geometry_hook
   ! Implemented in GraphBuilder_ExpressionResolution_smod.F90; declared
   ! here only to sit with the other per-hook interfaces. unresolved
   ! (optional) reports an expression's referenced name with no matching
   ! sibling export; unsupported reports nested, self, and empty expressions.
   module subroutine graphbuilder_run_expression_hook(this, unusable, &
        unresolved, unsupported, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      class(KE), optional, intent(in) :: unusable
      type(GraphResolutionEntryVector), optional, intent(out) :: unresolved
      type(GraphResolutionEntryVector), optional, intent(out) :: unsupported
      integer, optional, intent(out) :: rc

   end subroutine graphbuilder_run_expression_hook
   module subroutine graphbuilder_resolve_deferred(this, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      integer, optional, intent(out) :: rc

   end subroutine graphbuilder_resolve_deferred
   module subroutine graphbuilder_harvest_deferred(this, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      integer, optional, intent(out) :: rc

   end subroutine graphbuilder_harvest_deferred
   module subroutine graphbuilder_advertise_geometry(this, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      integer, optional, intent(out) :: rc

   end subroutine graphbuilder_advertise_geometry
   module subroutine graphbuilder_resolve_geometry(this, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      integer, optional, intent(out) :: rc

   end subroutine graphbuilder_resolve_geometry
   module subroutine resolve_geometry_from_child(this, provider_name, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      character(*), intent(in) :: provider_name
      integer, optional, intent(out) :: rc

   end subroutine resolve_geometry_from_child
   module subroutine push_geometry_to_child(this, child_name, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      character(*), intent(in) :: child_name
      integer, optional, intent(out) :: rc

   end subroutine push_geometry_to_child

      ! Validate and freeze procedures (GraphBuilder_Freeze_smod.F90)
   module subroutine graphbuilder_freeze(this, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      integer, optional, intent(out) :: rc

   end subroutine graphbuilder_freeze
   module subroutine graphbuilder_run_graph_freeze_hook(this)
      class(OuterMetaComponent), target, intent(inout) :: this

   end subroutine graphbuilder_run_graph_freeze_hook
   module subroutine graphbuilder_check_unsupported_pairs(this, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      integer, optional, intent(out) :: rc
   end subroutine graphbuilder_check_unsupported_pairs

      ! Graph-native state population procedures (GraphBuilder_StatePopulation_smod.F90)
   module subroutine graphbuilder_populate_state(this, multi_state, rc, &
        own_only)
      class(OuterMetaComponent), target, intent(inout) :: this
      type(MultiState), intent(inout) :: multi_state
      integer, optional, intent(out) :: rc
      logical, optional, intent(in) :: own_only

   end subroutine graphbuilder_populate_state
   module subroutine graphbuilder_populate_outer_state(this, multi_state, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      type(MultiState), intent(inout) :: multi_state
      integer, optional, intent(out) :: rc

   end subroutine graphbuilder_populate_outer_state
   module subroutine populate_one(graph, net, multi_state, id_ptr, &
        state_intent, short_name, own_only, may_fallback, graph_owns_states, &
        rc)
      type(ComponentGraph), target, intent(in) :: graph
      type(DependencyNetwork), intent(in) :: net
      type(MultiState), intent(inout) :: multi_state
      type(NodeId), pointer, intent(in) :: id_ptr
      type(ESMF_StateIntent_Flag), intent(in) :: state_intent
      character(*), intent(in) :: short_name
      logical, intent(in) :: own_only
      logical, intent(in) :: may_fallback
      logical, intent(in) :: graph_owns_states
      integer, optional, intent(out) :: rc

   end subroutine populate_one
   module subroutine get_item_if_materialized(graph, node_id, field, bundle, &
        state, item_kind, found, rc)
      type(ComponentGraph), target, intent(in) :: graph
      type(NodeId), intent(in) :: node_id
      type(ESMF_Field), intent(out) :: field
      type(ESMF_FieldBundle), intent(out) :: bundle
      type(ESMF_State), intent(out) :: state
      type(ESMF_StateItem_Flag), intent(out) :: item_kind
      logical, intent(out) :: found
      integer, optional, intent(out) :: rc

   end subroutine get_item_if_materialized
   module function find_materialized_predecessor(graph, net, start_id, found) result(field_node_id)
      type(ComponentGraph), target, intent(in) :: graph
      type(DependencyNetwork), intent(in) :: net
      type(NodeId), intent(in) :: start_id
      logical, intent(out) :: found
      type(NodeId) :: field_node_id

   end function find_materialized_predecessor

      ! Re-propagation pull procedures (GraphBuilder_RunPhasePull_smod.F90)
   module subroutine graphbuilder_run_pull_hook(this, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      integer, optional, intent(out) :: rc

   end subroutine graphbuilder_run_pull_hook
   module subroutine graphbuilder_run_advance_hook(this, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      integer, optional, intent(out) :: rc

   end subroutine graphbuilder_run_advance_hook

      ! Visualization enrichment procedures (GraphBuilder_Visualization_smod.F90)
   module function graphbuilder_build_label_map(this, rc) result(label_map)
      class(OuterMetaComponent), target, intent(inout) :: this
      integer, optional, intent(out) :: rc
      type(NodeIdLabelMap) :: label_map

   end function graphbuilder_build_label_map

      ! Callback wiring procedures (GraphBuilder_CallbackWiring_smod.F90)
   module subroutine build_qualified_export_namespace(root, entries, rc)
      class(OuterMetaComponent), target, intent(inout) :: root
      type(QualifiedExportEntry), allocatable, intent(out) :: entries(:)
      integer, optional, intent(out) :: rc
   end subroutine build_qualified_export_namespace
   recursive module subroutine collect_qualified_exports(owner, path_prefix, entries, rc)
      class(OuterMetaComponent), target, intent(inout) :: owner
      character(*), intent(in) :: path_prefix
      type(QualifiedExportEntry), allocatable, intent(inout) :: entries(:)
      integer, optional, intent(out) :: rc

   end subroutine collect_qualified_exports
   module subroutine append_qualified_export(entries, entry)
      type(QualifiedExportEntry), allocatable, intent(inout) :: entries(:)
      type(QualifiedExportEntry), intent(in) :: entry
   end subroutine append_qualified_export
   module function resolve_descendant(root, comp_path, rc) result(meta)
      class(OuterMetaComponent), target, intent(inout) :: root
      character(*), intent(in) :: comp_path
      integer, optional, intent(out) :: rc
      type(OuterMetaComponent), pointer :: meta

   end function resolve_descendant
   module function resolve_qualified_export_node_id(this, src_component_name, entry, rc) result(node_id)
      class(OuterMetaComponent), target, intent(inout) :: this
      character(*), intent(in) :: src_component_name
      type(QualifiedExportEntry), intent(in) :: entry
      integer, optional, intent(out) :: rc
      type(NodeId) :: node_id

   end function resolve_qualified_export_node_id
   module function export_conforms_to_interface(var_spec, expected_iface, violations) result(conforms)
      type(VariableSpec), target, intent(in) :: var_spec
      type(CallbackInterface), target, intent(in) :: expected_iface
      type(CallbackContractViolation), allocatable, intent(out) :: violations(:)
      logical :: conforms

   end function export_conforms_to_interface
   module function materialize_callback_collection(this, src_pt, matches, rc) result(collection_id)
      class(OuterMetaComponent), target, intent(inout) :: this
      type(ConnectionPt), intent(in) :: src_pt
      type(QualifiedExportEntry), intent(in) :: matches(:)
      integer, optional, intent(out) :: rc
      type(NodeId) :: collection_id

   end function materialize_callback_collection
   module subroutine extend_callback_collection(this, collection_id, src_pt, matches, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      type(NodeId), intent(in) :: collection_id
      type(ConnectionPt), intent(in) :: src_pt
      type(QualifiedExportEntry), intent(in) :: matches(:)
      integer, optional, intent(out) :: rc

   end subroutine extend_callback_collection
   module function build_callback_state_binding(this, src_component_name, entry, expected_interface_id, &
        expected_iface, rc) result(binding)
      class(OuterMetaComponent), target, intent(inout) :: this
      character(*), intent(in) :: src_component_name
      type(QualifiedExportEntry), intent(in) :: entry
      type(CallbackInterfaceId), intent(in) :: expected_interface_id
      type(CallbackInterface), intent(in) :: expected_iface
      integer, optional, intent(out) :: rc
      type(CallbackStateBinding) :: binding

   end function build_callback_state_binding
   module function build_callback_method_binding(this, iface, method_name, state_binding, rc) result(binding)
      class(OuterMetaComponent), target, intent(inout) :: this
      type(CallbackInterface), intent(in) :: iface
      character(*), intent(in) :: method_name
      type(CallbackStateBinding), target, intent(in) :: state_binding
      integer, optional, intent(out) :: rc
      type(CallbackMethodBinding) :: binding

   end function build_callback_method_binding
   module subroutine build_callback_bindings_for_match(this, src_component_name, caller_component_name, entry, &
        expected_interface_id, iface, collection_node, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      character(*), intent(in) :: src_component_name
      character(*), intent(in) :: caller_component_name
      type(QualifiedExportEntry), intent(in) :: entry
      type(CallbackInterfaceId), intent(in) :: expected_interface_id
      type(CallbackInterface), intent(in) :: iface
      class(StateItemNode), intent(inout) :: collection_node
      integer, optional, intent(out) :: rc

   end subroutine build_callback_bindings_for_match
   module subroutine invoke_callback_method(graph, binding, rc)
      class(ComponentGraph), target, intent(inout) :: graph
      type(CallbackMethodBinding), target, intent(in) :: binding
      integer, optional, intent(out) :: rc

   end subroutine invoke_callback_method

      ! Callback execution procedures (GraphBuilder_CallbackExecution_smod.F90)
   module function begin_callback_collection(this, import_short_name, rc) result(iter)
      class(OuterMetaComponent), target, intent(inout) :: this
      character(*), intent(in) :: import_short_name
      integer, optional, intent(out) :: rc
      type(CallbackCollectionIterator) :: iter

   end function begin_callback_collection
   module subroutine callback_collection_iterator_advance(this)
      class(CallbackCollectionIterator), intent(inout) :: this

   end subroutine callback_collection_iterator_advance
   module function callback_collection_iterator_done(this) result(is_done)
      class(CallbackCollectionIterator), intent(in) :: this
      logical :: is_done

   end function callback_collection_iterator_done
   module function callback_collection_iterator_current(this, rc) result(handle)
      class(CallbackCollectionIterator), intent(in) :: this
      integer, optional, intent(out) :: rc
      type(CallbackMemberHandle) :: handle

   end function callback_collection_iterator_current
   module subroutine callback_collection_iterator_check_all(this, rc)
      class(CallbackCollectionIterator), intent(in) :: this
      integer, optional, intent(out) :: rc

   end subroutine callback_collection_iterator_check_all
   module subroutine callback_member_handle_check_conformance(this, rc)
      class(CallbackMemberHandle), intent(in) :: this
      integer, optional, intent(out) :: rc

   end subroutine callback_member_handle_check_conformance
   module subroutine callback_member_handle_execute(this, method, rc)
      class(CallbackMemberHandle), intent(in) :: this
      character(*), intent(in) :: method
      integer, optional, intent(out) :: rc

   end subroutine callback_member_handle_execute
   module function callback_member_handle_get_state(this, rc) result(state)
      class(CallbackMemberHandle), intent(in) :: this
      integer, optional, intent(out) :: rc
      type(ESMF_State) :: state

   end function callback_member_handle_get_state
   module function callback_member_handle_get_member_qualified_name(this) result(name)
      class(CallbackMemberHandle), intent(in) :: this
      character(:), allocatable :: name

   end function callback_member_handle_get_member_qualified_name
   module function callback_member_handle_get_interface_id(this) result(interface_id)
      class(CallbackMemberHandle), intent(in) :: this
      type(CallbackInterfaceId) :: interface_id

   end function callback_member_handle_get_interface_id

      ! Ordinary-phase MethodGraphNode construction procedures (GraphBuilder_RunPhaseNode_smod.F90)
   module subroutine graphbuilder_build_run_phase_node(this, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      integer, optional, intent(out) :: rc

   end subroutine graphbuilder_build_run_phase_node

      ! Lifecycle-hook wrapper procedures (GraphBuilder_LifecycleHooks_smod.F90)
   module subroutine graphbuilder_run_advertise_hook(this)
      class(OuterMetaComponent), target, intent(inout) :: this

   end subroutine graphbuilder_run_advertise_hook
   module subroutine graphbuilder_run_activate_hook(this)
      class(OuterMetaComponent), target, intent(inout) :: this

   end subroutine graphbuilder_run_activate_hook
   module subroutine graphbuilder_run_connect_hook(this, fallback_warnings, callback_failures)
      class(OuterMetaComponent), target, intent(inout) :: this
      type(GraphResolutionEntryVector), optional, intent(out) :: &
           fallback_warnings
      type(GraphResolutionEntryVector), optional, intent(out) :: &
           callback_failures

   end subroutine graphbuilder_run_connect_hook
   module subroutine graphbuilder_fallback_unsupplied_deferred(this, &
        warnings, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      type(GraphResolutionEntryVector), intent(inout) :: warnings
      integer, optional, intent(out) :: rc

   end subroutine graphbuilder_fallback_unsupplied_deferred
   module subroutine graphbuilder_run_populate_state_hook(this, &
        multi_state, own_only)
      class(OuterMetaComponent), target, intent(inout) :: this
      type(MultiState), intent(inout) :: multi_state
      logical, optional, intent(in) :: own_only

   end subroutine graphbuilder_run_populate_state_hook
   module subroutine graphbuilder_run_populate_outer_hook(this, multi_state)
      class(OuterMetaComponent), target, intent(inout) :: this
      type(MultiState), intent(inout) :: multi_state

   end subroutine graphbuilder_run_populate_outer_hook
   module subroutine assert_converged(unresolved, rc)
      type(GraphResolutionEntryVector), intent(in) :: unresolved
      integer, optional, intent(out) :: rc

   end subroutine assert_converged
   module subroutine report_if_failed(this, step_name, status)
      class(OuterMetaComponent), target, intent(inout) :: this
      character(*), intent(in) :: step_name
      integer, intent(in) :: status

   end subroutine report_if_failed

   end interface

   ! ---- Shared helpers, used across more than one submodule ----
   ! Each is called from more than one GraphBuilder_*_smod.F90, so it is
   ! CONTAINS-ed here and seen by every submodule via host association.

contains

   ! Every already-advertised INTERNAL item in graph whose own short name
   ! matches pattern, via VirtualConnectionPt%matches' existing wildcard-
   ! matching regex (the same mechanism already used for import names) -
   ! reused here rather than a second regex path. Used by both
   ! advertise_one's template expansion (builds the real nodes) and
   ! collect_qualified_exports' (builds matching namespace entries for
   ! connection/re-export lookup).
   function matching_internal_item_names(graph, pattern) result(matched)
      type(ComponentGraph), target, intent(in) :: graph
      character(*), intent(in) :: pattern
      type(StringVector) :: matched

      type(StringVector) :: internal_names
      type(VirtualConnectionPt) :: pattern_pt, candidate_pt
      integer :: i

      internal_names = graph%get_internal_item_names()
      pattern_pt = VirtualConnectionPt(state_intent='internal', &
           short_name=pattern)
      do i = 1, internal_names%size()
         candidate_pt = VirtualConnectionPt(state_intent='internal', &
              short_name=internal_names%of(i))
         if (pattern_pt%matches(candidate_pt)) then
            call matched%push_back(internal_names%of(i))
         end if
      end do
   end function matching_internal_item_names

   ! Advertised-item identity key: state intent + short name, unique
   ! within one component. Also the per-item lookup key when a component's
   ! items are read from a different component's ComponentGraph.
   function item_key(state_intent, short_name) result(key)
      type(ESMF_StateIntent_Flag), intent(in) :: state_intent
      character(*), intent(in) :: short_name
      character(:), allocatable :: key

      if (state_intent == ESMF_STATEINTENT_IMPORT) then
         key = 'IMPORT:' // short_name
      else if (state_intent == ESMF_STATEINTENT_EXPORT) then
         key = 'EXPORT:' // short_name
      else
         key = INTERNAL_ITEM_KEY_PREFIX // short_name
      end if
   end function item_key

   ! Compound key for a callback collection node's CallbackMethodBindingMap
   ! (StateItemNode%add_callback_method_binding/get_callback_method_binding):
   ! one CallbackMethodBinding per (matched member, declared method) pair,
   ! member identified by its callback_member_key (unique within one
   ! collection), rather than a map-of-maps.
   function callback_method_binding_key(member_qualified_name, method_name) result(key)
      character(*), intent(in) :: member_qualified_name
      character(*), intent(in) :: method_name
      character(:), allocatable :: key

      key = member_qualified_name // '::' // method_name
   end function callback_method_binding_key

   ! Reuse-index key of the Invoker's own State for one matched member of a
   ! collection; absent when the Invoker uses the member in place.
   function callback_view_key(collection_id, member_qualified_name) result(key)
      type(NodeId), intent(in) :: collection_id
      character(*), intent(in) :: member_qualified_name
      character(:), allocatable :: key

      key = 'CALLBACK_VIEW:' // collection_id%to_string() // '|' // &
           member_qualified_name
   end function callback_view_key

   ! Reuse key of the snapshot of one Invoker copy, so realize can give the
   ! snapshot its Field next to the copy's.
   function callback_snapshot_key(copy_id) result(key)
      type(NodeId), intent(in) :: copy_id
      character(:), allocatable :: key

      key = 'CALLBACK_SNAPSHOT:' // copy_id%to_string()
   end function callback_snapshot_key

   ! Name under which one matched Handler sits in its Invoker import's
   ! collection (and the name its method bindings are keyed by). A Handler
   ! found through another component carries that component's name in front,
   ! so Handlers of the same name in different source components stay
   ! distinct, and one collection can take several connections.
   function callback_member_key(this, src_component_name, entry) result(key)
      class(OuterMetaComponent), intent(in) :: this
      character(*), intent(in) :: src_component_name
      type(QualifiedExportEntry), intent(in) :: entry
      character(:), allocatable :: key

      if (is_self(this, src_component_name)) then
         key = entry%qualified_name
      else
         key = src_component_name // '/' // entry%qualified_name
      end if
   end function callback_member_key

   logical function is_self(this, comp_name) result(self_ref)
      class(OuterMetaComponent), intent(in) :: this
      character(*), intent(in) :: comp_name

      self_ref = (comp_name == SELF_COMPONENT_NAME) .or. (comp_name == this%get_name())
   end function is_self

   ! Walks path's '/'-separated segments via get_child_outer_meta, one
   ! hop per segment, from root to the component the last segment names,
   ! at any depth. The first segment is checked against
   ! is_self(root, segment) first, so a single-segment path equal to
   ! root's name (or "<self>") resolves to root rather than a child
   ! lookup. path MUST be non-empty: root itself is reached by that
   ! is_self short-circuit, not by an empty path.
   function resolve_qualified_component(root, path, rc) result(meta)
      class(OuterMetaComponent), target, intent(inout) :: root
      character(*), intent(in) :: path
      integer, optional, intent(out) :: rc
      type(OuterMetaComponent), pointer :: meta

      integer :: status
      character(:), allocatable :: remaining, segment
      integer :: slash_pos

      remaining = path

      slash_pos = index(remaining, '/')
      if (slash_pos == 0) then
         segment = remaining
         remaining = ''
      else
         segment = remaining(1:slash_pos - 1)
         remaining = remaining(slash_pos + 1:)
      end if

      if (is_self(root, segment)) then
         meta => root
      else
         meta => root%get_child_outer_meta(segment, _RC)
      end if

      do while (len(remaining) > 0)
         slash_pos = index(remaining, '/')
         if (slash_pos == 0) then
            segment = remaining
            remaining = ''
         else
            segment = remaining(1:slash_pos - 1)
            remaining = remaining(slash_pos + 1:)
         end if
         meta => meta%get_child_outer_meta(segment, _RC)
      end do

      _RETURN(_SUCCESS)
   end function resolve_qualified_component

   ! Every NodeId registered under a port named `name` in graph's own
   ! export-port table: 0 (name not exported), 1 (an ordinary export or a
   ! single re-export), or more than 1 (a merged callback name - see
   ! reexport_one). Read-only scan, mirrors find_export_node's loop but
   ! collects every match instead of returning the first.
   function find_export_port_node_ids(graph, name) result(node_ids)
      type(ComponentGraph), target, intent(in) :: graph
      character(*), intent(in) :: name
      type(NodeId), allocatable :: node_ids(:)

      type(PortIdNodeIdMap), target :: export_ports
      type(PortIdNodeIdMapIterator) :: iter
      type(NodeId), allocatable :: grown(:)
      type(NodeId) :: candidate_id
      class(GraphNode), pointer :: candidate_node
      integer :: n

      allocate(node_ids(0))
      export_ports = graph%get_export_ports()
      associate (e => export_ports%ftn_end())
         iter = export_ports%ftn_begin()
         do while (iter /= e)
            call iter%next()
            if (graph%get_export_port_name(iter%first()) == name) then
               candidate_id = iter%second()
               ! Same StateItemNode filter find_export_node uses: a
               ! non-StateItemNode port entry is not an export candidate.
               candidate_node => graph%get_node(candidate_id)
               if (.not. associated(candidate_node)) cycle
               select type (candidate_node)
               class is (StateItemNode)
                  ! Grow via move_alloc; see append_qualified_export.
                  n = size(node_ids)
                  allocate(grown(n + 1))
                  if (n > 0) grown(1:n) = node_ids
                  grown(n + 1) = candidate_id
                  call move_alloc(grown, node_ids)
               class default
                  ! Not a StateItemNode: not an export candidate; skip.
               end select
            end if
         end do
      end associate
   end function find_export_port_node_ids

   ! Same resolution as resolve_qualified_export_node_id, but found is
   ! .false. (rather than a build-failing assertion) for an export not yet
   ! advertised. resolve_callback_import's candidate search calls this on
   ! every namespace entry while a merge is possible, including ones that
   ! may not be this import's match and may not be advertised yet; only
   ! resolve_qualified_export_node_id's own callers, downstream of an
   ! already-decided match, need the hard failure.
   function try_resolve_export_node_id(this, src_component_name, entry, node_id) result(found)
      class(OuterMetaComponent), target, intent(inout) :: this
      character(*), intent(in) :: src_component_name
      type(QualifiedExportEntry), intent(in) :: entry
      type(NodeId), intent(out) :: node_id
      logical :: found

      integer :: status
      character(:), allocatable :: full_path
      type(ComponentGraph), pointer :: owner_graph
      type(NodeId), pointer :: owner_item_id
      type(OuterMetaComponent), pointer :: owner_meta

      found = .false.

      ! allocate(source=) rather than `=`: see resolve_qualified_export_node_id.
      if (is_self(this, src_component_name)) then
         allocate(full_path, source=entry%comp_path)
      else if (len(entry%comp_path) == 0) then
         allocate(full_path, source=src_component_name)
      else
         allocate(full_path, source=src_component_name // '/' // entry%comp_path)
      end if

      if (len(full_path) == 0) then
         owner_meta => this
      else
         owner_meta => resolve_descendant(this, full_path, status)
         if (status /= 0) return
      end if
      owner_graph => owner_meta%get_component_graph()
      owner_item_id => owner_graph%get_resource_index(item_key(ESMF_STATEINTENT_EXPORT, entry%var_spec%short_name))
      if (.not. associated(owner_item_id)) return

      node_id = owner_item_id
      found = .true.
   end function try_resolve_export_node_id

   ! Human-readable item-class name for unsupported-item-class failure
   ! messages; mirrors VariableSpec.F90's %itemType%ot select-case.
   function itemtype_name(item_type) result(name)
      type(ESMF_StateItem_Flag), intent(in) :: item_type
      character(:), allocatable :: name

      select case (item_type%ot)
      case (MAPL_STATEITEM_FIELD%ot)
         name = 'FIELD'
      case (MAPL_STATEITEM_FIELDBUNDLE%ot)
         name = 'FIELDBUNDLE'
      case (MAPL_STATEITEM_VECTOR%ot)
         name = 'VECTOR'
      case (MAPL_STATEITEM_VECTORBRACKET%ot)
         name = 'VECTORBRACKET'
      case (MAPL_STATEITEM_BRACKET%ot)
         name = 'BRACKET'
      case (MAPL_STATEITEM_STATE%ot)
         name = 'STATE'
      case (MAPL_STATEITEM_SERVICE%ot)
         name = 'SERVICE'
      case (MAPL_STATEITEM_EXPRESSION%ot)
         name = 'EXPRESSION'
      case default
         name = 'UNKNOWN'
      end select
   end function itemtype_name

   ! Expands the connection's source pattern (src_pt%v_pt)
   ! against the flattened qualified-export namespace rooted at
   ! src_pt%component_name, keeping only matches that implement the
   ! CallbackInterface for expected_interface_id. A literal (non-regex)
   ! src_name matches:
   !  - an export whose full qualified name equals src_name exactly (an
   !    explicit path works at any depth; an unqualified src_name only
   !    ever matches one of src_comp's own direct exports, since a
   !    descendant's qualified_name always carries a comp_path prefix);
   !  - one of src_comp's own direct exports whose declared callback name
   !    (get_callback_declared_name) equals src_name, even when its
   !    short_name differs;
   !  - any export, at any depth, whose real NodeId is registered under a
   !    port named src_name in src_comp's own export-port table - i.e.
   !    every source merged under that name by a re-export
   !    (reexport_one). There is no search of src_comp's descendants by
   !    bare name: a descendant's export reaches a plain src_name only via
   !    an explicit re-export.
   ! A regex src_name matches only the exact-match case above, applied as
   ! an anchored regex over the full subtree. rejected
   ! (optional) collects a reason string per rejected candidate: a joined-
   ! violation-codes string for an undeclared export that does not
   ! conform, or 'declares_other_interface:<name>' for an export that
   ! declares a *different* callback interface as its own
   ! callback_interface_id - that export is never even checked against
   ! expected_iface, since matching its shape by coincidence would not
   ! make it a Handler of this interface. A match whose VariableSpec
   ! declares expected_interface_id itself but does not conform is a
   ! wiring error, not a rejected candidate: the Handler claimed this
   ! interface, so a mismatch is reported in full
   ! (callback_declaration_report) and fails the build rather than being
   ! silently skipped. Read-only (never mutates a ComponentGraph), so
   ! safe from both the activate-time check and connect-time resolution.
   subroutine resolve_callback_import(this, src_pt, expected_interface_id, &
        matches, rejected, failure_report, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      type(ConnectionPt), intent(in) :: src_pt
      type(CallbackInterfaceId), intent(in) :: expected_interface_id
      type(QualifiedExportEntry), allocatable, intent(out) :: matches(:)
      type(StringVector), optional, intent(out) :: rejected
      ! Set to the full contract-violation report when a declared Handler
      ! does not conform (the same text the failure raises).
      character(:), allocatable, optional, intent(out) :: failure_report
      integer, optional, intent(out) :: rc

      integer :: status
      class(OuterMetaComponent), pointer :: root_meta
      type(QualifiedExportEntry), allocatable :: namespace(:)
      type(VirtualConnectionPt) :: candidate_v_pt
      type(CallbackInterface) :: expected_iface
      type(StringVector) :: reject_reasons
      integer :: i, j
      logical :: conforms
      type(CallbackInterfaceId) :: declared_id
      character(:), allocatable :: declared_name
      type(CallbackContractViolation), allocatable :: violations(:)
      character(:), allocatable :: reason
      character(:), allocatable :: report_message
      logical :: is_candidate
      logical :: is_own_declared_name_match
      logical :: is_merged_under_src_name
      type(NodeId), allocatable :: merged_node_ids(:)
      type(NodeId) :: candidate_node_id

      allocate(matches(0))

      root_meta => resolve_qualified_component(this, src_pt%component_name, _RC)
      call build_qualified_export_namespace(root_meta, namespace, _RC)
      expected_iface = get_callback_interface(expected_interface_id, _RC)

      if (src_pt%v_pt%is_literal()) then
         ! Every node src_comp itself exports under this literal name,
         ! including every source a re-export merged under it. Looked up
         ! once; namespace entries below are checked against it by NodeId.
         merged_node_ids = find_export_port_node_ids(root_meta%get_component_graph(), src_pt%v_pt%get_full_name())
      end if

      do i = 1, size(namespace)
         candidate_v_pt = VirtualConnectionPt(ESMF_STATEINTENT_EXPORT, namespace(i)%qualified_name)
         declared_id = namespace(i)%var_spec%callback_interface_id

         if (src_pt%v_pt%is_literal()) then
            ! Not gated on declares_expected: an own export whose declared
            ! name matches but whose declared_id names a different
            ! interface must still reach the declares_other_interface
            ! rejection below, not fall through to an empty collection.
            is_own_declared_name_match = (len(namespace(i)%comp_path) == 0) .and. &
                 (namespace(i)%var_spec%get_callback_declared_name() == src_pt%v_pt%get_full_name())

            is_merged_under_src_name = .false.
            if (size(merged_node_ids) > 0) then
               if (try_resolve_export_node_id(this, src_pt%component_name, namespace(i), candidate_node_id)) then
                  do j = 1, size(merged_node_ids)
                     if (merged_node_ids(j) == candidate_node_id) then
                        is_merged_under_src_name = .true.
                        exit
                     end if
                  end do
               end if
            end if

            is_candidate = src_pt%v_pt%matches(candidate_v_pt) .or. is_own_declared_name_match .or. is_merged_under_src_name
         else
            is_candidate = src_pt%v_pt%matches(candidate_v_pt)
         end if
         if (.not. is_candidate) cycle

         if (declared_id%is_valid() .and. .not. (declared_id == expected_interface_id)) then
            ! declared_id is valid, so it came from lookup_callback_interface_id,
            ! which already fails the build if it cannot find a registered name
            ! for the id - this lookup cannot fail for a valid id.
            declared_name = get_callback_interface_name(declared_id, _RC)
            call reject_reasons%push_back(namespace(i)%qualified_name // &
                 ':declares_other_interface:' // declared_name)
            cycle
         end if

         conforms = export_conforms_to_interface(namespace(i)%var_spec, expected_iface, violations)
         if (.not. conforms) then
            ! declared_id%is_valid() here implies declared_id ==
            ! expected_interface_id, since the mismatched-declaration
            ! case above already cycled past any other value.
            if (declared_id%is_valid()) then
               report_message = callback_declaration_report(expected_interface_id, expected_iface, &
                    root_meta, namespace(i), violations, _RC)
               if (present(failure_report)) failure_report = report_message
               _FAIL(report_message)
            end if
            reason = join_violation_codes(violations)
            call reject_reasons%push_back(namespace(i)%qualified_name // ':' // reason)
            cycle
         end if

         call append_qualified_export(matches, namespace(i))
      end do

      if (present(rejected)) rejected = reject_reasons

      _RETURN(_SUCCESS)
   end subroutine resolve_callback_import

   ! Calls op on each of parent's children, in child order. A failed child
   ! lookup fails the walk, unless report_label is given (reported on
   ! parent as '<report_label>:get_child_name' etc., child skipped) or
   ! skip_failed is .true. (child skipped silently). A failing op always
   ! stops the walk.
   recursive subroutine for_each_child(parent, op, report_label, skip_failed, rc)
      class(OuterMetaComponent), target, intent(inout) :: parent
      procedure(I_child_op) :: op
      character(*), optional, intent(in) :: report_label
      logical, optional, intent(in) :: skip_failed
      integer, optional, intent(out) :: rc

      integer :: status, i
      logical :: skip
      character(:), allocatable :: child_name
      type(OuterMetaComponent), pointer :: child_meta

      skip = present(report_label)
      if (present(skip_failed)) skip = skip .or. skip_failed

      do i = 1, parent%get_num_children()
         child_name = parent%get_child_name(i, status)
         if (present(report_label)) call report_if_failed(parent, report_label // ':get_child_name', status)
         if (skip .and. status /= 0) cycle
         _VERIFY(status)

         child_meta => parent%get_child_outer_meta(child_name, status)
         if (present(report_label)) call report_if_failed(parent, report_label // ':get_child_outer_meta', status)
         if (skip .and. status /= 0) cycle
         _VERIFY(status)

         call op(child_name, child_meta, _RC)
      end do

      _RETURN(_SUCCESS)
   end subroutine for_each_child

   ! Pre-order walk: op on meta, then (unless op clears descend) on each
   ! child's subtree in child order. report_label and skip_failed apply to
   ! child lookups at every level, as in for_each_child.
   recursive subroutine for_each_descendant(meta, op, report_label, skip_failed, rc)
      class(OuterMetaComponent), target, intent(inout) :: meta
      procedure(I_component_op) :: op
      character(*), optional, intent(in) :: report_label
      logical, optional, intent(in) :: skip_failed
      integer, optional, intent(out) :: rc

      integer :: status
      logical :: descend

      call op(meta, descend, _RC)
      _RETURN_UNLESS(descend)

      call for_each_child(meta, visit_subtree, report_label, skip_failed, _RC)

      _RETURN(_SUCCESS)
   contains

      recursive subroutine visit_subtree(child_name, child_meta, rc)
         character(*), intent(in) :: child_name
         class(OuterMetaComponent), target, intent(inout) :: child_meta
         integer, optional, intent(out) :: rc

         integer :: status

         call for_each_descendant(child_meta, op, report_label, skip_failed, _RC)

         _RETURN(_SUCCESS)
         _UNUSED_DUMMY(child_name)
      end subroutine visit_subtree

   end subroutine for_each_descendant

   ! Semicolon-joins every violation's short code (e.g.
   ! "missing_member:tracers"), preserving each code as a substring for
   ! callers (and tests) that search the combined reason string for one
   ! of them.
   function join_violation_codes(violations) result(joined)
      type(CallbackContractViolation), intent(in) :: violations(:)
      character(:), allocatable :: joined

      integer :: i

      joined = ''
      do i = 1, size(violations)
         if (i > 1) joined = joined // '; '
         joined = joined // violations(i)%get_code()
      end do
   end function join_violation_codes

   ! Full declaration-level hard-error report: resolves the Handler's own
   ! name (the export's owning component, found the same way
   ! resolve_qualified_export_node_id finds it) and the interface's
   ! registered name, then hands both plus entry's short name and
   ! violations to format_callback_contract_report.
   function callback_declaration_report(interface_id, iface, root_meta, entry, violations, rc) result(message)
      type(CallbackInterfaceId), intent(in) :: interface_id
      type(CallbackInterface), intent(in) :: iface
      class(OuterMetaComponent), target, intent(inout) :: root_meta
      type(QualifiedExportEntry), intent(in) :: entry
      type(CallbackContractViolation), intent(in) :: violations(:)
      integer, optional, intent(out) :: rc
      character(:), allocatable :: message

      integer :: status
      character(:), allocatable :: interface_name
      class(OuterMetaComponent), pointer :: owner_meta
      character(:), allocatable :: handler_name

      message = ''
      interface_name = get_callback_interface_name(interface_id, _RC)

      if (len(entry%comp_path) == 0) then
         owner_meta => root_meta
      else
         owner_meta => resolve_qualified_component(root_meta, entry%comp_path, _RC)
      end if
      handler_name = owner_meta%get_name(_RC)

      message = format_callback_contract_report(interface_name, iface%get_version(), handler_name, &
           entry%var_spec%short_name, violations)

      _RETURN(_SUCCESS)
   end function callback_declaration_report

end module mapl_GraphBuilder_mod

# Transforms (graph/transforms/)

Part of skill `graph-architecture` (`.opencode/skills/graph-architecture/SKILL.md`).
Old `docs/graph/ARCHITECTURE.md` section 1.1 text, split from the former `characteristics-and-transforms.md` (now an index). Which characteristic builds which Transform: `build-transform-coverage.md`; per-kind rules: `characteristic-details.md`.

`TransformBase`, `Transform` (abstract; `Transform` adds the compute
interface over named ports), `TransformGraphNode` (`get_transformer()`
returns the held `Transform` read-only),
and eight concrete transforms: `UnitsConverterTransform`,
`TypeKindConverterTransform` (both also convert a VECTOR bundle member by
member), `BracketTimeInterpolationTransform` (built by
`ItemShapeCharacteristic%build_transform`), `ExpressionTransform` (built
by the connect-time expression path in `GraphBuilder_ConnectionResolution_smod.F90`, not by a characteristic),
`HorizontalRegridTransform` (Field; built by
`GeometryCharacteristic%build_transform_for_item`),
`HorizontalBundleRegridTransform` (VECTOR and BRACKET bundles; built by the
same method), and the two vertical Transforms below. The horizontal regrid Transform gets its regridder from
`RegridderManager` at the first `compute`, from the bound fields' geoms and
typekinds, and gets a new one when a geom or typekind changes.
`HorizontalBundleRegridTransform` regrids a bundle with one
`Regridder%regrid(fb_in, fb_out)` call, so the two vector components go
through one rotated regrid. It creates the output members at compute (a
clone of each input member on the output geom) and again when the input
member count changes. A regridded VECTOR takes the input `vector_basis_kind`.
A BRACKET is regridded when `bracket_updated` is true, and on the first
compute or after a regridder, geom, typekind or member-set change whatever
the flag says; it also copies the input interpolation weights to the output.
`BundleMemberSupport.F90` (`ensure_output_members`,
`ensure_vertical_output_members`, `copy_bundle_attributes`,
`copy_vector_basis`, `copy_interpolation_weights`) holds the member code the
bundle regrid, the units and typekind converters and the vertical Transforms
share. The horizontal, units and typekind callers use `ensure_output_members`:
they create the output members at compute, one clone of each input member on
the output bundle's geom and typekind, and again when the input member count
differs; a created member takes the output bundle's typekind and units, and
is created on `get_unowned_geom` of the output bundle's geom (normally the
factory geom: removing the old members can free the bundle's own geom, and a
member on a wrapper would be reallocated by a later `MAPL_FieldBundleSet` of
the factory geom, since `ESMF_Geom` equality is handle identity). The
vertical callers use `ensure_vertical_output_members`: a member is also
recreated when its level count, vertical grid, stagger or alignment is not the
output bundle's (a graph-owned VECTOR export has members from connect, and a
reused chain link keeps the members an earlier compute made), and a created
member takes the output bundle's level count, vertical grid, stagger and
alignment instead of the input member's. The chain
links they fill are memberless bundles made by `materialize_extension_chain`
(`graphbuilder-integration.md`, "Resolution coverage by item class"). A units or typekind step never sees a BRACKET: its chain order
(`BRACKET_ORDER`) has neither kind.
`EsmfRegridderParam%to_string` (a deferred `RegridderParam` method; compact
JSON of `make_info`) is what the Geometry
signature, and so the chain key, carries.

`VerticalColumnRegridTransform` (Field or VECTOR bundle, R4 and R8, linear only; copy or
flip when the two grids match (it flips only if both grids carry a direction; a Basic grid does not), otherwise weights between the grids'
column coordinates at level centers, rebuilt when a grid, stagger or
alignment or typekind changes; the transform keeps a single-precision and a double-precision matrix and only the one for the typekind it was built for is current) is built by `VerticalGridCharacteristic%build_transform`,
and `VerticalFlipTransform` (Field or VECTOR bundle, R4 and R8; index reversal for an
orientation-only mismatch) by `VerticalOrientationCharacteristic%build_transform`
(`build-transform-coverage.md`; rules in `characteristic-details.md`). Both have a bundle branch, taken when the input port is bound
to a FieldBundle (`port_is_bundle`, `get_vertical_port_bundle`, both public
in `VerticalFlipTransform.F90`): it ensures the output members
(`ensure_vertical_output_members`), copies the bundle attributes and vector
basis, and runs the Field compute over the member pairs. The regrid builds its
weights once per bundle and reuses them for the other members.

Each side's level values are put in that field's own storage
order, so the weights map stored data to stored data. Import levels outside
the export's range take the end value with one logged warning per weight
build (`build_weights`, `VerticalColumnRegridTransform.F90`). An R8 field
gets R8 weights (`compute_linear_map` is a generic in
`infrastructure/vertical/vertical/VerticalLinearMap.F90` with an R4 and an
R8 overload; the level values are widened to R8). The Transform needs both
fields to have the same typekind and fails a mixed R4/R8 pair at compute,
which is reachable only when the Transform is driven directly: through the
graph the vertical step runs before the typekind step and its output link
keeps the export typekind. A vertical step is
not built for a model grid (no level values the graph can read), a
non-center stagger, or an item class other than FIELD and VECTOR
(a BRACKET reaches the vertical step as a Field; see `known-limitations.md`). A
geometry mismatch on a FIELDBUNDLE, VECTORBRACKET, SERVICE, STATE or
WILDCARD item is likewise unsupported.

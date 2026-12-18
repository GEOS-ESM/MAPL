# vector_bracket_same_grid

`comp_src` (`libproto_vector_bracket_gc`) exports a VECTORBRACKET `uv` of four
members, ordered (u0, v0, u1, v1) and holding the constants 1 to 4; the
weights are [0, 1, 0.5]. `comp_dst` imports a VECTOR `uv` in `m s-1` on the
same 12x13 lat-lon grid. The only mismatch is the item shape, so the chain is
one `VectorBracketTimeInterpolationTransform` step (`item_shape`).

Expected: u = (1+3)/2 = 2 and v = (2+4)/2 = 3. A wrong member order gives
u = (1+2)/2 = 1.5 or similar and fails the value check.

The regrid path (a grid difference) is not covered here; see the grid-difference
scenario when it exists. Graph structure is checked through the `graph:` key.

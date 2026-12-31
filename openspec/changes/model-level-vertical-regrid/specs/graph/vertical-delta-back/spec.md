## ADDED Requirements

### Requirement: A weighted change on other levels is returned to the owner column-conservatively
Given, on one horizontal geometry, an Invoker result `c` and snapshot `c0`
with Invoker weight `mT` on the Invoker's levels, and an owner field `X`
with owner weight `mO` on the owner's levels, the vertical delta-back
SHALL add to `X` a change `dX` such that in every column the sum over the
owner's layers of `mO dX` equals the sum over the Invoker's layers of
`mT (c - c0)` within round-off. Each side's layers SHALL be placed by the
running sum of its own weight from the top of its column, the top found
from that side's vertical orientation, with the Invoker's running sum
scaled to the owner's column total. Each Invoker layer's change SHALL be
spread over the owner layers it overlaps in proportion to the overlap.
R4 and R8 SHALL be supported; all ports SHALL share one typekind.

#### Scenario: Budget closes from 91 to 72 levels
- **WHEN** an Invoker on 91 levels changes `c` in a column, and the owner
  is on 72 levels on the same geometry
- **THEN** the owner's column total `sum mO X` changes by exactly
  `sum mT (c - c0)` within round-off

#### Scenario: No change
- **WHEN** `c` equals `c0` everywhere
- **THEN** `X` is unchanged

#### Scenario: Opposite orientations
- **WHEN** the Invoker stores its levels upward and the owner downward
- **THEN** a change in the Invoker's bottom layer reaches the owner's
  bottom layers, not its top

#### Scenario: Equal levels reduce to the same-grid operator
- **WHEN** both sides have the same levels and weights
- **THEN** the result equals `X + mT (c - c0) / mO` layer by layer

### Requirement: Undefined and invalid input to the vertical delta-back is handled by name
An undefined `c` or `c0` cell SHALL contribute no change; an undefined
owner cell SHALL stay undefined. A column whose weight total on either
side is not positive SHALL be an error naming the column, leaving the
owner unchanged. Differing level counts without weights, and differing
horizontal geometries, SHALL be errors naming the cause.

#### Scenario: Undefined snapshot cell
- **WHEN** one Invoker layer's `c0` is undefined
- **THEN** that layer contributes nothing and the rest of the column is
  returned

#### Scenario: Zero weight column
- **WHEN** one column's owner weights sum to zero
- **THEN** the operator fails naming that column, and `X` is unchanged

#### Scenario: Different horizontal geometries
- **WHEN** the Invoker and owner fields are on different horizontal
  geometries
- **THEN** the operator fails with a message saying that a combined
  horizontal and vertical delta-back is not supported

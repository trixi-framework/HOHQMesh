# Boundary Meshing

HOHQMesh starts from a background grid of quadrilaterals that does not know about the curves of the
model. This page describes how the elements along the curves are made, the one option the control
file offers for it, and what happens when the preferred method does not work. The details of the
algorithms are in [Boundary Paving and Interface Algorithms](interface-meshing.md).

There are three kinds of curves (see [The Model](the-model.md)):

- the **outer boundary**: the elements outside of it are removed,
- the **inner boundaries**: the elements inside of them are removed, which makes holes,
- the **interface boundaries**: neither side is cut out of the mesh. Both sides are meshed, and element
  edges lie along the curve. Interfaces separate materials in the
  [ISM-MM format](TheISMMeshFileFormats.md#BaseMaterialDefinition), or simply align the mesh with a curve.

## At a glance

Every chain is [paved](#paving-the-outer-and-inner-boundaries). There is nothing to switch on. If
paving fails for a chain, that chain alone is meshed with a fallback, so one mesh can contain paved and fallback curves:

| Curves | If paving fails |
|---|---|
| Outer boundary | [projection](#fallback-for-boundaries-projection) |
| Inner boundaries | [projection](#fallback-for-boundaries-projection) |
| Interfaces | [moving grid nodes onto the curve](#fallback-for-interfaces-moving-grid-nodes-onto-the-curve) |

Each fallback is reported with a warning that names the chain and says why paving failed, e.g.

	Paving failed for Square: the gap between the first row and the rest of the mesh could not be
	filled, e.g. near the edge of the background grid. Its nodes were moved onto the curve instead.

If the finished mesh has inverted elements, a warning gives their number and the chains they are next to,
marking the chains that were not paved. A refinement region or a smaller background grid size there
usually helps.


## Paving the outer and inner boundaries

The elements of the background grid in a band along the boundary are removed, and
the band is meshed again from the curve into the domain ("paving"):

1. Nodes are put on the curve, one at every joint of the chain, so the corners stay sharp. In
   between, their spacing follows the curve: smaller where it bends sharply, where it comes close to
   itself (e.g. across a thin part) or close to another curve, and never larger than the background
   grid there.
2. One row of elements is built along the curve, aligned with it. A sharp convex corner gets a single
   element, and a reflex (concave) corner gets a fan of three or four elements.
3. The gap between this row and the remaining background elements is filled with quadrilaterals.

The result is a row of well-shaped elements along the boundary, whose spacing is computed from the
geometry of the curve at each point rather than taken from the cells of the background grid. It is
then smoothed with the rest of the mesh.

Paving puts at least four elements across the smaller extent of every curve. Around a small or thin
body, e.g. an airfoil in a coarse far field, the background grid is refined toward the curve to
match, so that the elements grow gradually from the boundary out to the background size. For a
finer mesh elsewhere, e.g. in the wake of an airfoil, use
[refinement regions](the-control-input.md#RefinementRegions).

### Fallback for boundaries: projection

If paving fails for an outer or inner boundary, the alternative "cookie cutter"
approach is used: the background elements outside of the domain or too close to the boundary are
removed, and the ragged edges that are left are projected onto the curve to make a new layer of
boundary elements. The nodes on the curve then come from the background grid. Its cells are refined
toward the curve, e.g. by the curvature, the distance to other curves, the
[error-controlled sizes](error-controlled-adaptive-meshing.md) and refinement regions, but their sizes
change in steps of two, and the nodes fall wherever the grid meets the curve, so the spacing along
the curve is less even than with paving.

## Interfaces

An interface is meshed on both sides, and both sides must share the nodes on the curve so that the
mesh stays conforming. Projection, which only builds elements on one side, cannot do that.

### Interface paving

A band around the interface is removed and paved from the curve outward on
**both** sides, with the same nodes on the curve. The node spacing follows the curvature of the
curve and its distance to itself and to other curves, and every joint of the chain gets a node.
Interfaces are paved after the outer and inner boundaries, so their bands keep clear of the boundary elements.

### Fallback for interfaces: moving grid nodes onto the curve

If paving fails for an interface chain, no new elements are paved. Instead, a
closed path of existing edges of the background grid near the curve is chosen, its nodes are moved
onto the curve, and the elements next to the curve are split with templates so that they have
reasonable shapes on both sides. As with projection, the nodes on the curve are nodes of the
background grid, which is refined toward the curve but in steps of two. Acute corners are not handled
well and the elements near them can be poorly shaped or even folded without being flagged in the
statistics, so check such meshes visually.

### The two fallbacks compared

| | Outer and inner boundaries | Interfaces |
|---|---|---|
| Fallback | projection ("cookie cutter") | moving grid nodes onto the curve |
| Elements on | one side | both sides |
| What happens | background elements are removed, the ragged edge is projected onto the curve | a path of grid edges is moved onto the curve, and the elements next to it are split with templates |
| Nodes on the curve | from the background grid, refined toward the curve | from the background grid, refined toward the curve |

## Tips

- **Chains must be closed** and must not cross other curves. Crossings are only roughly checked
  (see [Assumptions and Algorithms](assumptions-and-algorithms.md)).
- **Put corners at joints.** A corner between two curves of a `CHAIN` gets a node and stays sharp. A
  sharp bend inside a single curve, e.g. a spline through a corner, is only treated as strong
  curvature: it gets small elements, and the corner is rounded. Split such a curve at the corner.
- **Resolve small features.** A thin tip or a narrow gap between two curves should span a few
  elements. Paving sizes the elements along the curve from its geometry, but the background grid
  (with `REFINEMENT_REGIONS` where needed) must still be fine enough around the curve, and
  especially so for the fallbacks.
- **Embedded interfaces** must be listed after the interfaces that contain them. This only matters
  for the material names (see [The Model](the-model.md)).
- **Check the warnings** for chains that were not paved, and look at the mesh near sharp corners of
  interfaces.
- The finer settings of paving (band widths, angles for the corner elements, the turning allowed
  per element) are constants in `ProgramGlobals.f90`, not control file keys. They are listed in
  [Boundary Paving and Interface Algorithms](interface-meshing.md#settings).

# Boundary Paving and Interface Algorithms

This page describes, for developers, how the elements along the outer, inner and interface boundary
curves are made. For what the `paving` options do and when to use them, see
[Boundary Meshing](boundary-meshing.md).

## Overview

HOHQMesh has three types of boundary curves, each defined as a closed chain of curves:

- **Outer boundary**: all elements outside of this curve are removed.
- **Inner boundaries**: all elements inside any of these curves are removed, which creates holes.
- **Crack boundaries**: open curves, but the model turns them into closed chains of the outer and inner boundaries before meshing, see [Cracks](#cracks).
- **Interface boundaries**: no elements are removed. Instead, the mesh is made to conform to the curve,
  so that element edges lie along it, and both sides of the curve are meshed. Interfaces are
  used to separate materials (see the [ISM-MM format](TheISMMeshFileFormats.md#BaseMaterialDefinition)),
  that are labeled with a material name.
  Such meshes are suitable for spectral element approximations of problems like wave
  scattering and heat transfer, where aligning material discontinuities with curved element
  boundaries preserves high-order accuracy.

### The steps

The elements along the curves are made in `GenerateQuadMeshFromGrid` (`MeshGeneratorMethods.f90`),
after the background grid has been turned into elements:

| Step | What is done | Main routines | See |
|------|--------------|---------------|-----|
| 1 | Size the background grid, also for both sides of each interface | `Sizer.f90` | [Sizing](#sizing) |
| 2 | Remove the elements outside of the domain or too close to an outer or inner boundary, and mark the elements along each interface | `MarkExteriorElements`, `MarkInterfaceElements` | [Marking](#marking-interface-elements) |
| 3 | Collect the ragged boundary edges of the outer and inner boundaries, and choose a path of edges along each interface | `CollectBoundaryEdges`, `CollectInterfaceEdgesFromElementSides` | [Interface path](#choosing-the-interface-path) |
| 4 | Find the locations of the path nodes on the curves, and move the interface nodes there | `LocateEdgeImagesOnBoundaries`, `MoveInterfaceNodesToBoundary` | [Moving the nodes](#moving-the-nodes-onto-the-curve) |
| 5 | Pin a node to each joint of every chain | `FlagEndNodes`, `SpreadCollapsedBoundaryLocations` | [Joints](#joints-pinning-nodes-and-deciding-ties) |
| 6 | Pave the outer and inner boundaries from one side, then the interfaces on both sides | `PaveInterface` | [Paving](#paving) |
| 7 | Outer and inner boundaries that are not paved: project onto the curve | `GenerateBoundaryElements` | [Projection](#fallback-for-outer-and-inner-boundaries-projection) |
| 8 | Interfaces that are not paved: keep the path on the curve, split the elements next to it later | `MoveInterfaceNodesToImages`, `SplitInterfaceElements` | [Interface fallback](#fallback-for-interfaces-moving-grid-nodes-onto-the-curve) |
| 9 | Clean up and smooth the whole mesh, untangle, assign the materials | `PerformTopologyCleanup`, `UntangleInvertedElements`, `SetMaterialProperties` | [Cleanup](#cleanup-smoothing-and-materials) |

Steps 1 to 5 [prepare](#preparing-the-curves) every chain, paved or not. Paving (step 6) then
removes a band of elements along the chain and meshes it again from the curve, keeping only the nodes
pinned to the joints. A chain for which paving fails, or is switched off with `paving = OFF`, keeps
the result of the preparation and goes on with its fallback. So a mesh can contain paved and
fallback curves.

### The two fallbacks

The fallbacks differ for the two kinds of curves:

- **Outer and inner boundaries: [projection](#fallback-for-outer-and-inner-boundaries-projection)**
  ("cookie cutter"). The elements outside of the domain or too close to the boundary have been
  removed, and the ragged boundary edges that are left are projected onto the curve to create a new
  layer of boundary elements.
- **Interfaces: [moving grid nodes onto the curve](#fallback-for-interfaces-moving-grid-nodes-onto-the-curve)**.
  Projection does not work for an interface, because both sides must share the nodes on the curve
  for the mesh to stay conforming. Instead, the closed path of existing edges of the background grid
  chosen in step 3 stays on the curve, and the elements next to it are split with templates so that
  they have reasonable shapes on both sides.

## Assumptions

- Every interface is a closed chain, oriented counter-clockwise, and does not cross any other
  boundary or interface curve. As for other boundaries, crossings are only roughly checked
  (see [Assumptions and Algorithms](assumptions-and-algorithms.md)).
- The background grid (possibly together with targeted `REFINEMENT_REGIONS`) is fine enough to resolve the curve.
  For example, small features, like a thin tip or a narrow gap between two curves, must span a few elements.
  The sizer uses the distance across the inside and the outside of an interface to make sure of this.
  A curve segment that is smaller than the local element size cannot be resolved, which can lead to poor meshes or failure.
  For the template (fallback) methodology this is especially important.
  Paving sizes the elements along an interface from the curve itself and its local behavior (see [Paving](#paving)).
- With the [interface fallback](#fallback-for-interfaces-moving-grid-nodes-onto-the-curve), acute corners of an interface
  (below about 75°, i.e. a reflex angle above about 285° on the other side)
  are not handled well. The elements near the tip or such corners in the domain can be poorly shaped or folded, and folds there are not
  always caught by the Jacobian and area checks in the statistics, so check such meshes visually.
- Interfaces that are embedded in other interfaces are defined after the interfaces that contain
  them. Only the material assignment depends on this ("painter's algorithm").
- In the chain parameter $t\in[0,1]$, each of the $n$ curves of a chain gets an equal interval,
  so the joints are at $t = k/n$. The parameter is not proportional to arc length.
- At a joint, the chain is either smooth or has a corner. Corners are found from the angle
  between the curves at the joint (`JointClassification`), see the following table, with the
  interior angle $\alpha$ measured on the side of the elements:

    | Joint type | Interior angle |
    |---|---|
    | `ROW_END` | $\alpha \le 120^\circ$ |
    | `ROW_SIDE` (smooth) | $120^\circ < \alpha < 207^\circ$ |
    | `ROW_CORNER` | $207^\circ \le \alpha \le 300^\circ$ |
    | `ROW_REVERSAL` | $\alpha > 300^\circ$ |

    An interface curve has elements on both sides, so the angle is $\alpha$ on one side
    and $360^\circ - \alpha$ on the other.
    The joint type only describes one side, so the interface code decides from the actual
    angle between the edges where it matters (e.g. for the corner constraints in the smoother).
- Corners of an interface are expected at the joints of its chain. Paving always puts a node at each
  joint, but a sharp bend inside a single curve (e.g. a spline through a corner) is only treated as
  strong curvature, which gives small elements there, not as a corner.

## Preparing the curves

These steps run for every chain before paving (steps 1 to 5 above). For the outer and inner
boundaries, they are the long-standing cookie cutter steps: the elements outside of the domain or too
close to a boundary are removed (`MarkExteriorElements`, see [How HOHQMesh Works](how-hohqmesh-works.md)),
which leaves a ragged boundary of element edges. An interface removes no elements, so its path has to
be chosen, as described here.

### Sizing

The sizer refines the background grid so that there are sufficient elements between curves that face
each other and across thin parts of an interface curve. As an interface is meshed on both sides, the
distance from an interface curve to itself counts interior as well as across its exterior, depending
on the concavity of the curve (`Sizer.f90`).
The distances are found by searches over the points of the segmented curves, which
are copied into plain arrays and filtered with bounding boxes to keep large models (with many curve
segments or with many points) computationally efficient.

### Marking interface elements

`MarkInterfaceElements` (`MeshGeneratorMethods.f90`) loops over the interface curves and the
elements of the background grid mesh. The four corners of each element are classified with the
winding number of the segmented curve, as `INSIDE` ($|w| > 0.6$) or `OUTSIDE` ($w = 0$). An element
with corners on both sides straddles the curve. An element whose corners are all on one side is
still marked if a point of the curve, or a point interpolated along a curve segment, lies inside
the element. The nodes of a marked element get the chain ID of the curve (`bCurveChainID`).

### Choosing the interface path

The edges that will be moved onto the interface curve are chosen in
`CollectInterfaceEdgesFromElementSides` (`MeshBoundaryMethods.f90`). The idea is to classify
whole elements, not nodes, as inside or outside of the curve. The interface path is then the set
of edges between an inside and an outside element:

1. Each element is classified by its centroid. If the centroid is within a quarter of the
   element size of the curve, the fraction of the element's area inside the curve decides
   (inside if more than one half, `elementInsideFraction`).

2. Only the largest connected inside region and the largest connected outside region are kept.
   All other regions are switched to the other side (`MergeDisconnectedRegions`), so that a single
   loop separates them.

3. An element with three or more interface edges is a one element wide bump or notch. For
   example, the "bump" inside element `B` below has outside neighbors on three of its sides, where the
   interface edges are marked by `‖` and `=`:

    ```text
       outside   outside   outside
      +--------+=========+--------+
      | outside‖    B    ‖ outside|
      +========+---------+========+
       inside    inside    inside
    ```

    The interface path would wrap around `B` along three of its edges, which touch all four of its
    nodes. All four nodes would then be moved onto a short, nearly straight piece of the curve,
    which flattens `B` into a sliver or folds it. Switching `B` to the other side straightens the
    path, so that only one of its edges lies on the interface:

    ```text
      +--------+---------+--------+
      | outside|    B    | outside|
      +========+=========+========+
       inside    inside    inside
    ```

    Now only two nodes of the "bump" element `B` are moved onto the curve and it keeps a regular quadrilateral
    shape. The interface curve passes close to `B`, so the cost is only that those two nodes move a
    little farther to reach it. A notch, i.e. an outside element that reaches one element deep
    into an inside region, is treated similarly.

4. An element whose two interface edges meet at a node would have three nodes on the curve:
   the shared node and the two nodes at the other ends of the edges. If the curve between the two end nodes has a
   corner that points toward the element, as at a reflex corner, the element would wrap around that corner
   and fold once its nodes are moved onto the curve. It is
   switched (once) so that the path runs through its fourth node, which then takes the corner
   (`flipCornerWrappingElements`, `FindCornerTowardPoint`). The switch is skipped if a
   neighboring node already takes the corner.

5. A node with more than two interface edges is a "pinch". The least certain element touching
   it, i.e. the one with an inside fraction closest to one half, is switched. One pinch is
   removed at a time.

Steps 2 to 5 are repeated until no pinch elements remain, at most 100 times. If pinches remain, a
warning is posted. Finally, `PruneInterfaceEdges` removes dangling
edges and chords that are left at thin features, so that every node of the path has exactly two
interface edges. The nodes of the path are marked `INSIDE`, which here means "on the interface",
and their edges get the type `ON_INTERFACE`.

### Moving the nodes onto the curve

Unlike for outer and inner boundaries, no boundary elements are generated for an interface.
The nodes of the path are associated with the nearest location on the interface curve
(`LocateEdgeImagesOnBoundaries`, `AssociateBoundaryEdgesToCurve`) and moved there
(`MoveInterfaceNodesToBoundary`). The nearest location on an interface curve is found by sampling the
curve parameter in a window around the previous guess before refining with `fmin`
(`ParametrizationAtPointNear`). This avoids finding a point on the wrong side of a thin
region of the domain, where the distance has more than one local minimum.

### Joints: pinning nodes and deciding ties

After the nodes are on the interface curve, each joint of the chain gets one node pinned to it in `FlagEndNodes` (`MeshGeneratorMethods.f90`).
This is what keeps corners of the interface sharp.

- **Interior joints** ($t = k/n$, $k = 1,\dots,n-1$): the node whose chain parameter
  `gWhereOnBoundary` is closest to $k/n$ is pinned. The comparison is a strict over the nodes
  in the order of the boundary path, so if two nodes are equally close, the first one in the
  path wins. The distance is measured in the chain parameter, not in arc length.
- **The start/end joint** ($t = 0 \equiv 1$): the node with the smallest parameter $t_0$ and the
  node with the largest parameter $t_1$ are compared. If $t_0 < 1 - t_1$ the first one is
  pinned to $t = 0$, otherwise (including a tie) the second one is pinned to $t = 1$.
- **Row reversals**: all nodes within the minimization tolerance of the reversal point are
  pinned to it, since more than one node can be closest to it.

A pinned node gets `whereOnBoundary = 0` (or `1`) on its curve and the joint classification as its
node type. There is no check that the same node is the closest node to two joints. If a curve of
the chain is shorter than the local element size, the later joint takes the node.

After this, the nodes in between are spread out (`SpreadCollapsedBoundaryLocations`). A node that is not
pinned is moved to the parametric midpoint of its neighbors provided its location is not ahead of its
neighbor along the curve, or if the distance to a neighbor on the curve is less than `0.4` times the
length of the original grid edge. For an interface that is not paved, `MoveInterfaceNodesToImages`
then puts the nodes at their new locations (see the
[interface fallback](#fallback-for-interfaces-moving-grid-nodes-onto-the-curve)). Paving keeps only
the pinned nodes.

Later, whenever the nodes are put back on the curve (`FindCurveLocationsforNodes`), a node that
is not pinned and runs into the end of its curve stays where it was instead of collapsing onto the
pinned node at the joint. Pinned nodes are kept fixed during smoothing (`SetNodeActiveStatus`).
All other interface nodes slide along the curve where the smoother removes the normal component of
their acceleration. This matches the strategy used for nodes on a physical boundary.

## Paving

Paving, or advancing front meshing, is an approach where the
elements are built from the boundary geometry, one row at a time.
In HOHQMesh it is used locally, in a band along each curve: on one side of an outer or inner
boundary, and on both sides of an interface.
The rest of the domain keeps the elements of the
background grid and applies the algorithm of Schneiders that uses templates.
Compared with the fallbacks, projection and moving grid nodes onto the curve, paving offers three advantages:

- The element size along the curve comes from its geometry, i.e. curvature,
  its length between joints, and its distance to itself and to other curves, rather than from the
  background grid.
- Every joint of the chain gets a node, so the corners of the interface are kept sharp.
- The first row of elements on each side of an interface is aligned with the respective curve
  from the start, so no elements need to be split.

The routines are in `MeshGeneratorMethods.f90`. The steps are described below for an interface,
which is paved on both sides. The outer and inner boundaries are paved on one side only. How that,
and graded paving, differs from the steps is described first, in
[Paving the outer and inner boundaries](#paving-the-outer-and-inner-boundaries).
The main steps for one chain are:

| Step | What is done | Main routines |
|------|--------------|---------------|
| 1 | Sample the curve and find the element sizes along it | `SampleInterfaceChain`, `InterfaceCurveSizes` |
| 2 | Choose the band of elements to remove, keeping elements on the edge of the mesh and making the band edge one simple loop on each side of the curve | `PaveInterfaceWithBand` |
| 3 | Place the nodes on the curve | `PaveInterfaceWithBand` |
| 4 | Pave one row of elements on each side of the curve | `PaveRow` |
| 5 | Fill the gap between each new row and the edge of the band | `FillBetweenLoops`, `SplitFill`, `RemoveDoublets` |
| 6 | Try three band widths (of increasing size), apply the best result | `PaveInterface`, `worstQuadQuality`, `CommitPavePlan` |

Steps 2 through 5 work on a copy of the local geometry. They compute the list of elements to
remove, the positions of the new nodes on the curve and in the band, the new quads, and the quality
of the worst one, but they do not change the mesh. This result, the *plan*, is applied in step 6
only for the best band width.
After this choice, the band elements are removed, the new nodes are created, and the
new quads are added.

The plan for a particular band width is discarded, and the next width is tried, if

- the edge of the band does not form exactly one loop on the outside AND at most one loop on the inside of the curve (step 2)
- the edge of the band forms more than 32 loops (step 2)
- there would be fewer than four nodes on the curve (step 3)
- no valid row of elements can be paved along the curve (step 4)
- the gap between the new row and the edge of the band cannot be filled with quads (step 5)
- the band is one of the two wider ones and it contains a node of another curve (step 6)

If the plans for all three widths are discarded, the mesh is unchanged and the chain is meshed with
its fallback.

### Paving the outer and inner boundaries

The outer and inner boundaries are paved by the same steps, before the interfaces, so that the
interface bands keep clear of their new nodes. Paving is switched on or off for the outer boundary with
`paving = ON` or `OFF` at the top of the `OUTER_BOUNDARY` block, and for all inner boundaries with the
same key in the `INNER_BOUNDARIES` block (default `ON` for both, see [The Model](the-model.md)).
The differences are:

- The mesh is on one side of the curve only: the side of most of the nodes of the ragged boundary edges
  of the chain. Only that side gets a band edge loop, a paving row and a fill. The band may not reach the
  other side, since there are no elements there.
- The element size along the curve ([step 1](#1-sizes-along-the-curve)) is also at most the size of the cell of the quadtree grid at
  the curve. The sizer refined the grid for the curvature of the boundary curves and the distances
  between them, so the paving follows the same sizes as the elements it replaces. The curvature size
  uses `paveBoundaryMaxTurn` (30°), but it never makes an element smaller than
  `paveBoundaryMinSizeFraction` of the cell size. It refines only where a tight bend falls
  inside one cell, e.g., the nose of an airfoil, which would otherwise be wrapped by one or two element
  sides. Without the lower limit, the curvature next to a sharp joint gives rings of tiny elements.
  An interface keeps the full curvature size: where curves are close, the grid is finer than the curve
  itself needs, which would give many more elements along the interface.
- The new nodes on the chords of the fill ([step 5](#5-filling-the-gap)) are spaced like the edges at the ends of the chord
  and grow from there to the size of the grid cell inside: at a distance $s$ from an end with edges of
  length $h_e$, the size is at most $h_e + s/2$ (`chordSpacing`), and the nodes are placed at equal steps
  of the number of elements along the chord. This matters where the band removes all elements of a
  region, e.g. across a narrow channel: spacing the chord like its ends alone would keep the size at the
  curve across the whole region, where the grid grows away from the curve.
- The grid itself is released before paving. Its cell sizes are kept in a `QuadTreeSizes` copy of
  plain arrays, which `quadTreeSizeAt` searches.
- A boundary for which paving fails, or is switched off, is meshed by
  [projection](#fallback-for-outer-and-inner-boundaries-projection). With
  `-verbose`, a failure is reported as `Boundary paving failed for <chain name>`.

#### Graded paving

With `paving = GRADED` in the `OUTER_BOUNDARY` or `INNER_BOUNDARIES` block (`GRADED` is not available
for interfaces), the elements grow gradually from the spacing along the boundary to the size of the
quadtree cells. It is meant for an isolated boundary that is much finer than the background mesh, e.g.
an airfoil in a coarse far field. With one row, the fill has to make that jump within a narrow band, so
the elements behind the trailing edge of an airfoil change size abruptly. Two things change:

- The band is `paveGradedBandFactor` (11) times wider. Most of the grading is done by the fill
  (FillBetweenLoops), which then has room to grow the elements out to the cell size over a longer
  distance, in nearly radial lines around the boundary. If no band width can be paved that way, e.g.
  because the wider band reaches another curve, the normal band is used.
- A second row is paved on the front of the first one (`PaveSecondRow`), `paveRowGrowth` (1.4) times
  as high. It absorbs the first jump in size away from the curve. Without it, the fill starts right
  at the curve spacing and makes sharper elements next to the first row.

The second row does not have to go all the way around the boundary. Each edge of the front is
checked on its own, and gets an element only if, at both of its ends,

- the front is still finer than the quadtree cells, so there is still a size difference to grade, and
- at least two row heights are left before the edge of the band, so the fill still has room.

Neighboring edges that pass form a run along the front. Runs of fewer than three edges are dropped,
so that no single elements stick out of the front. At each end of a run, the new front steps back to
the old front along the side of the run's last element, so the front stays one closed loop.

- Along a nearly straight front (turning less than 30° at a node), three front edges that are together
  shorter than 1.2 cells become one edge of the new front, with four elements (a 3-to-1 transition).
- The row height may change by at most a factor of 1.25 from one front node to the next. The height
  follows the local spacing, so without the limit the row would race ahead at a transition, where the
  front is coarser, and leave a step in the front next to its finer neighbors. The fill then has to turn sharply around that step.
- The height is at most the size of the quadtree cell.
- After the row is paved, its new front nodes are checked against the band edge. If a node is closer
  to it than the local spacing, the front edges within two spacings of that node are switched off and
  the row is paved again, up to eight times. If it still does not fit, the boundary keeps one row.

Graded paving helps **only** where the boundary is much finer than the background mesh. When the
background is already about as fine (e.g. several airfoils close together, or a domain meshed mostly
by the regular background grid), the wider band replaces regular background elements with a less
regular fill. Therefore `paving = ON` is the default.

#### Cracks

A crack is a slit of zero width: the mesh is on both sides of it, but the two sides share no edges.
For the input, see [The Model](the-model.md). Meshing does not see the open curves of the `CRACK_BOUNDARIES` block.
`ConstructCrackNetworks` (`SMModel.f90`) turns them into closed chains of
the outer and inner boundaries, and from then on a crack is paved like a one-sided boundary, with the differences listed below.

**The chains.** The cracks are cut where an end lies on another crack or on the outer boundary (within `CRACK_JOIN_FRACTION`, 1% of the length of the shortest crack;
the end is moved onto the other curve), and where two curves cross.
Parts of a crack outside of the domain are dropped.
The pieces between the cuts are the edges of a graph.
Each piece of a crack gets two half edges, one
along each face: forward, named `<name>_1`, and backward, `<name>_2`. A piece of the outer boundary gets one, with the domain on its left.
A walk follows the half edges with the domain on its left;
at each graph node it takes the next half edge clockwise from the one it came along, which at a crack tip is the way back.
Each walk becomes a chain:

- A walk around cracks that do not touch the outer boundary encloses no area. It becomes an inner
  boundary chain, marked `isCrack`. Its curve goes out along one face and back along the other.
- The walks that contain pieces of the outer boundary go around the parts into which the cracks cut
  the domain. The first one replaces the outer boundary. Without an `OUTER_BOUNDARY` it replaces
  the box of the background grid (`outerBoundaryFromBox`), which gets the names `Bottom`, `Right`,
  `Top` and `Left`. Every other walk becomes an inner chain marked `isRegion`, with the mesh *inside*, like the outer boundary.
- A walk of crack pieces that encloses area (cracks forming a closed loop) is an error, as this should be made an **interface boundary**.

Each curve of these chains records where it came from via `crackPiece` (+p or -p for piece p forward or
backward, 0 for the outer boundary), `crackMirror` (the curve of the other face of the same piece
in the same chain, 0 if there is none), and `crackJunction` (the junction of cracks at its start, if the chain passes there more than once).
These are copied to the segmented chains of the sizer.

**Sizing.** The two faces of a crack lie on top of each other. For the proximity sizes they are not
two curves close together, which would refine the grid down to nothing. In the sizer
(`SetCrackMirrors`, `isAcrossCrack`) and in the paving sizes (`InterfaceCurveSizes`), a point and
the point of the other face at the same place (its mirror, at the fraction $1-f$ of the other
curve) are not counted. Neither are two points near the same junction of cracks, which are close in
the network although far apart along the chain. The size that fits elements across the inside of
the curve (`minNumberOfElementsInsideArea`) does not apply, since a crack has no inside. The two
faces then get the same sizes, the smaller of each sample and its mirror, so that their nodes are at
the same places. Where the faces of a piece are on two chains (a crack cutting the domain), the
chains are paved one after the other. All of their curves are therefore sampled first with the same
number of samples per curve, and the smallest sizes of each piece are gathered
(`MatchCrackFaceSizes`); both chains are then paved with them.
The total number of edges on a chain must be even (the fill needs an even number).
When the count is rounded up to make it so, the edge
is added on a piece of the outer boundary, so both faces keep the same number.

**The band.** A chain of an interior crack encloses no area, so its orientation cannot come from the sign of its area.
So, the walk has the mesh on its left.
The elements across a crack are removed by the band like any others.
When the cracks cut the domain into parts, `MarkExteriorElements` also
removes the elements that the outer chain or an `isRegion` chain passes through, and those with
nodes in two parts, so that no element bridges a crack.

**The row.** Along a crack, the front doubles back on itself (`isCrack` in `PaveRow`):

- At a tip, both neighbors of the node lie in the same direction (cosine above `CRACK_TIP_COSINE`,
  0.999). The angle, 0° or 360°, would be decided by roundoff, so it is set to 360°, and the tip gets a fan of four (`paveFan4Angle`).
- The nodes of the other face lie on the front itself, not ahead of the row,
  so they do not limit its height.
  A node limits the height of the row at another only if it is ahead of it,
  at a cosine above `CRACK_AHEAD_COSINE` (0.1) to the row direction and
  further ahead than `CRACK_FRONT_TOLERANCE` (1e-6) times the front spacing.
  A node of the other face at the same place differs by roundoff only, in any direction.

The paved row then has separate nodes on the two faces, at the same positions, and shares the node at each tip.
Where cracks meet, each region between them gets its own node at the junction.

**No fallback.** Projection cannot mesh a crack, so a crack is always paved, whatever the `paving` key of the inner boundaries says.
If paving fails, `GenerateQuadMeshFromGrid` returns
`CRACK_PAVING_ERROR_CODE`, and the mesh is generated again with half the background grid size (as for any failure there).
If that fails too, the program stops.

**Smoothing.** At a crack tip the two sides of the corner are the same line. The rays for the fan
(see [Topology cleanup and the first smoothing](#topology-cleanup-and-the-first-smoothing)) built
from each side of the corner would coincide, so the ray from the second side
is the mirror image of the one from the first in the bisector.

### 1. Sizes along the curve

Each chain is sampled at equal steps of its parameter, 2,000 samples per curve, or fewer for
a chain of many curves so that the total number of samples stays near 40,000 (at least 200 per curve).
`InterfaceCurveSizes` then sets the element size $h$ at each sample to be the smallest of:

- the **control size** of the sizer (the base size and the refinement regions), limited so that
  at least `minNumberOfElementsInsideArea` elements fit across the extent of the curve,
- the **curvature size**, at which an element spans at most `paveMaxTurn` (30°) of turning of the
  curve (`paveBoundaryMaxTurn` for an outer or inner boundary, see below). The turning is summed over a window one size long, which is found iteratively, and it is
  not summed across a joint, so a corner of the chain does not make the elements next to it small,
- the **proximity size**, either
    - the distance divided by 2 to a part of the same curve that is near in space but at least three
      times as far along the curve, e.g. across a thin strip, a slot or a narrow channel. A strip
      then gets about two elements across. The two parts are left out if exactly one joint lies between
      them: they are then the two sides of one corner, which come arbitrarily close near its tip, or
    - the distance divided by `closeCurveFactor` (3.25) to a node of another curve that is still in the mesh.

The sizes are then graded so that they grow by at most half the distance along the curve. The
sizes used for the band (`hBand`) end here. The sizes used to place the nodes on the curve (`hs`)
are, in addition, at most the length of the piece of the chain between two joints, so that every
curve of the chain gets at least one edge, and graded again.

### 2. The band

All elements with a node closer to the curve than `paveBandWidth` (1.5) times `hBand` at the nearest
point of the curve are removed, together with all elements that touch a node of the interface path.
Elements with a node on another curve stay out of the band, unless they also touch a node of this
curve. Paving would otherwise move those nodes off their own curve, whose boundary edges have already
been gathered.
The band is then made "simple", so that its edge forms clean loops:

- An element with three or more sides on the band is added to it.
- At a node where the edge of the band touches itself, all elements around the node are added to the band.
  If one of them has a node on another curve, paving fails for this band width.
- Elements with a side on the edge of the mesh, i.e. at an outer or inner boundary, are kept. A band
  can therefore reach the boundary, but it does not remove the elements there, and the boundary
  elements are generated later as usual.

The edge of the band **must** then be one loop outside of the curve and at most one loop inside of it.
No loop inside means that the entire inside of the curve is in the band. If there are more loops, the
band has cut the elements on one side of the curve into separate islands, e.g. where the curve passes
close to a boundary. The largest group of connected elements on each side of the curve is kept. The
other islands are added to the band and paved over, also an island with a node on another curve,
since that curve is paved later from its geometry. The [fill step](#5-filling-the-gap) spaces its
new nodes like the edges around them, so an island paved over is meshed again at about the size
of its own elements.

The band is then made "simple" again, where its loops are checked. This is done up to four times
for one band width before paving fails for this band width.

### 3. Nodes on the curve

A node is put at each joint of the chain. Between two joints, the number of edges is the
integral of $1/h$ along the curve, rounded, and the nodes are placed at equal steps of that integral,
so that the edges follow the sizes `hs`. The node pinned to a joint in
[the preparation](#joints-pinning-nodes-and-deciding-ties) is reused at that joint, so the joint keeps its node type.
The other nodes on the curve are new.

A region that is filled with quadrilaterals must have an even number of edges on its boundary. The
loop of the band edge inside the curve is the edge of a region of quadrilaterals, so it always has an even number of edges.
The loop outside of the curve need not be, since the region outside of it can also be
bounded by other curves. The number of nodes on the curve is therefore chosen with the same parity as
the outside loop, by adding one edge to the piece whose rounding lost the most. Both sides share the
nodes on the curve.

### 4. First row of paved elements

`PaveRow` adds one row of elements on each side of the curve, along the polygon of the curve nodes.
A new node is placed off the curve, along the bisector of the angle $\theta$ at each curve node.
Its distance from the curve node is normally 0.8 times the mean length of the two curve edges at
that node. In a thin part of the region, the row could run into the other side. So, the distance is
also limited to 0.45 times the distance to the nearest other node of the curve or of the band edge.
A curve node behind the node being paved, on the other side of the curve, does not count, since the
row grows away from it. Otherwise the thickness of a thin body, e.g. near the trailing edge of an
airfoil, would pinch the row. Along a crack, the nodes of the other face do not count either (see
[Cracks](#cracks)).
How many elements a curve node gets depends on $\theta$, the angle on the side being paved:

| Angle at the curve node | Elements at the node | Purpose |
|---|---|---|
| $\theta <$ `paveWedgeAngle` (120°) | one, a "wedge" | the node is a corner of a single element, which closes the row at an acute corner |
| $\theta >$ `paveFanAngle` (240°) | three, a "fan" | the reflex angle is split into three angles of about 90° |
| $\theta >$ `paveFan4Angle` (300°) | four | at a very sharp corner, e.g. the trailing edge of an airfoil, three elements would have angles well above 90° and a kite in the middle that points along the wake. Four elements put an edge along the bisector |
| otherwise | two | a regular row |

At a wedge, the two neighbors of the corner node do not get nodes of their own.
The wedge element is completed by the node opposite to the corner, at the fourth corner of a parallelogram.
Two wedges are not put next to each other.
A wedge assumes that the front goes on straight past both neighbors of the corner. If the front turns
sharply again one short edge later, the element next to the wedge folds whatever the distance from the curve.
The row is then paved again without a wedge at that corner, so that its neighbor gets the wedge if
its angle is small enough.

The new row is rejected if one of its elements is folded, or if the new front crosses itself or the
band edge.
In that case the row is tried again with half the distance from the curve, down to a tenth of it, before paving fails for this band width.

### 5. Filling the gap

The region between the new front and the band edge is filled with quadrilaterals in `FillBetweenLoops`:

- If there is no band edge on this side (the whole inside of a curve is in the band), the front
  itself is the polygon to fill.
- Otherwise, two chords connect the front to the band edge, roughly opposite to each other, which cuts the
  region into two polygons. The chords are tried from the shortest pairs of nodes, and a chord must not
  cross either loop. New nodes are placed along each chord, about as far apart as the edges of the front and of the band edge at the
  two ends of the chord, with the parity that gives both polygons an even number of nodes.

Each polygon is then split into quadrilaterals by `SplitFill`. It cuts the polygon recursively along
the chord that best splits the angles at its two ends. The new nodes along the chord are spaced like
the polygon edges at its ends, and a chord whose length is close to a whole number of those spacings
is preferred. Nodes that already end a chord are penalized, which keeps the valence low. A four-sided polygon is an element. Finally, `RemoveDoublets` merges the two elements at
a new node that has only two elements, since its angles would be near 180° in both and
smoothing cannot fix that.

### 6. Band widths and the choice

The best width of the band depends on the curve and its neighbors. A wider band leaves more room to
grade from the size along the curve to the size of the background grid, but it can run into other curves.
`PaveInterface`, thus, plans the paving for three widths: 1, 4/3 and 3/2 times `paveBandWidth`. A
wider band is rejected if it would remove an element with a node on another curve, since the paved
regions of two nearby curves would then meet in the gap between them and squeeze the elements there.

Each successful plan is scored by `worstQuadQuality` in three steps:

1. A copy of the plan's new interior nodes is smoothed with 20 Laplace passes, which is a cheap
   prediction of how the smoother would move the nodes later.
2. The quality of each new element is computed. The smallest sine of the angles of each element times the ratio of
   its shortest to its longest side. Both flat and stretched elements therefore score low. The angles
   at the nodes of the band edge are left out, since the smoother moves those nodes later as well.
3. The score of the plan is the mean quality of the worst tenth of the new elements.

The plan with the highest score is applied. `CommitPavePlan` applies the winning plan where
it removes the elements of the band and adds the new nodes and elements,
and the chain is marked as paved (`chainWasPaved`).

### After paving

The paved elements then go through the same cleanup and smoothing as the rest of the mesh.
The nodes on a paved curve keep the spacing that paving gave them, and the first row of elements
is left as it is, since it is already aligned with the curve.
During smoothing, the nodes on the curve slide along it and the nodes at the joints stay fixed.
An edge between two nodes of a paved curve may not get shorter than 3/4 of its length at the start of each smoothing (`MIN_PAVED_EDGE_FRACTION` in `SpringMeshSmoother.f90`).
Otherwise the springs of squeezed elements, e.g. at the tip of a narrow wedge,
can pull a node along the curve almost onto its neighbor and leave a sliver there.

### Limitations

- Paving is not guaranteed to succeed. A chain for which all three band widths fail (see the
  [list of failure cases](#paving)) is meshed with its fallback. Its mesh then has
  the quality of the fallback, not of paving. A crack has no fallback (see [Cracks](#cracks)).
- A crack cannot yet touch an inner or interface boundary, and cracks that meet at a sharp angle (below about 40°) tend to give elements with small angles.
- Where the band of a chain cuts part of the mesh off from the rest, e.g. between a curve and the
  outer boundary, that part is [paved over](#2-the-band). It is meshed again at about the size of its
  own elements, but its shape can change.

### Settings

Paving is switched on or off for all interfaces with the `paving = ON` or `OFF` key at the top of the
`INTERFACE_BOUNDARIES` block (default `ON`). It sets `interfacePaving` of the model (`SMModel`).
The same key in the `OUTER_BOUNDARY` and `INNER_BOUNDARIES` blocks sets `outerPaving` and
`innerPaving`, see [Paving the outer and inner boundaries](#paving-the-outer-and-inner-boundaries).
The remaining settings are in `ProgramGlobals.f90` only, not in the control file:

| Setting | Default | Meaning |
|---|---|---|
| `paveBandWidth` | 1.5 | width of the band on each side of the curve, in local element sizes |
| `paveWedgeAngle` | 120° | below this angle, a curve node gets one element |
| `paveFanAngle` | 240° | above this angle, a curve node gets three elements |
| `paveFan4Angle` | 300° | above this angle, a curve node gets four elements |
| `paveRowGrowth` | 1.4 | with `paving = GRADED`, the height of the second row relative to the first |
| `paveGradedBandFactor` | 11 | with `paving = GRADED`, the band of a boundary is this many times wider |
| `paveMaxTurn` | 30° | the most turning of the curve along one element |
| `paveBoundaryMaxTurn` | 30° | the same for the outer and inner boundaries |
| `paveBoundaryMinSizeFraction` | 0.6 | the turning limit of a boundary does not make elements smaller than this fraction of the quadtree size |
| `paveSamplesPerCurve` | 0 | samples of each curve; 0 chooses them from the number of curves in the chain |

## Fallback for outer and inner boundaries: projection

For an outer or inner boundary that is not paved, `GenerateBoundaryElements`
(`MeshGeneratorMethods.f90`) builds one new layer of elements between the ragged boundary and the
curve. Each ragged edge gets a new node on the curve, at the location found for its nodes in
[step 4](#moving-the-nodes-onto-the-curve), and the edge and its image on the curve span a new
element. At a joint of the chain, a template for the joint type (see the table in
[Assumptions](#assumptions)) makes the elements at the corner instead. The size and spacing of the
elements along the curve therefore come from the background grid.

## Fallback for interfaces: moving grid nodes onto the curve

This is the strategy for an interface chain that is not paved, either because paving failed for it or
because paving is switched off with `paving = OFF`. The [preparation](#preparing-the-curves) has
already chosen a closed path of edges of the background grid along the curve, moved its nodes
**onto** the curve and pinned the joints. Instead of new elements, the fallback keeps that path:

| Step | What is done | Main routines |
|------|--------------|---------------|
| 1 | Put the nodes of the path at their spread-out locations on the curve | `MoveInterfaceNodesToImages` |
| 2 | First smoothing, with constraints at the corners of the interface | `SetInterfaceCornerConstraints`, see [Cleanup](#topology-cleanup-and-the-first-smoothing) |
| 3 | Split the elements touching the interface with templates | `SplitInterfaceElements` |
| 4 | Reduce high valences on the interface | `ReduceNodeValences(nodesOnInterfaces = .TRUE.)` |

### Templates for the elements at the interface

After the nodes are on the interface curve, the elements on both sides of it can be triangles (three nodes
on the curve), wedges (one node on the curve) or regular quads (two nodes, one edge on the curve).
In the final cleanup, `SplitInterfaceElements` (`InterfaceElementMethods.f90`) splits every
element that has a node on an interface. Elements at a paved chain are skipped. The rule that keeps the mesh conforming is simple:

> **Every edge with exactly one node on the interface is split at its midpoint.**

Whether an edge is split only depends on the edge itself, so the two elements that share it
always agree. The midpoint node is stored on the edge (`auxiliaryNode`) so that both elements use
the same one. The templates are chosen by the number of nodes of the element on the interface
(`*` marks an interface node, `C` a new center node, `m` a new edge midpoint):

**Two adjacent nodes** (one edge on the interface): split into two elements, which halves the
element normal to the interface.

```
  4 ------- 3          4 ------- 3
  |         |          |         |
  |         |   -->    m ------- m
  |         |          |         |
  1*-------*2          1*-------*2
```

**One node**, or **three nodes**: split into three elements. The node opposite to the split
corner is shared by two of them. For one interface node the interface node is the split corner
`f`. For three interface nodes the free node is the split corner, and the middle interface node is
opposite to it.

```
  4 ------- 3          4 ------- 3
  |         |          |       / |
  |         |   -->    m --- C   |
  |         |          |     |   |
  f ------- 2          f --- m - 2
```

**Two opposite nodes**: all four edges are split, plus a center node, into four elements.

```
  4*------- 3          4*--- m --- 3
  |         |          |     |     |
  |         |   -->    m --- C --- m
  |         |          |     |     |
  1 -------*2          1 --- m ---*2
```

**Zero or four nodes**: the element is kept as is.

#### Corner elements

The three-way split cuts the angle at the middle interface node in two. That is fine where the
curve is smooth, but at a sharp corner of the interface it yields two thin elements.
If the middle interface node is pinned at a joint (its node type is not `ROW_SIDE`) and the element's
angle at that node is less than 135° (`MAX_CORNER_ANGLE`), the element is split into two instead
(`SplitCornerElementIntoTwo`). The two edges at the free node `f` are split at their midpoints
`P` and `M` as for the three-way split, so the neighbors still conform. The resulting hexagon
`f, P, f+1, f+2, f+3, M` is cut into two quads by one of the diagonals `P`–`(f+3)` or
`M`–`(f+1)`. The diagonal whose worse element has the larger minimum scaled Jacobian is chosen
(`quadMinScaledJacobian`); a tie goes to `P`–`(f+3)`. The corner node then belongs to one element
only and keeps its full angle.

### Valences on the interface

Splitting an element with three nodes on the curve adds an element at its middle node. Where the
interface path turns, this leaves a fan of thin elements around a node of valence 7 on the curve.
After splitting, `ReduceNodeValences` is called again, but now only for nodes on interface curves.
The valence is reduced by `CleanUp7ValenceNode_InMesh`, which inserts a new off-curve node and
a diamond element, while the node itself stays on the curve. Nodes at or next to a joint are left
alone, since more elements on one side of a corner are expected there and these elements are
constrained by the smoother.

## Cleanup, smoothing and materials

These steps run for the whole mesh, along paved and fallback curves alike.

### Topology cleanup and the first smoothing

The interior topology cleanup (`PerformTopologyCleanup`) reduces valence 7 nodes and removes
diamond elements away from the curves. The nodes on the boundary and interface curves are left
alone at this stage.

During the first smoothing, the elements at a sharp corner of an interface get extra help
(`SetInterfaceCornerConstraints`, `SpringMeshSmoother.f90`). The candidates are the interface
nodes pinned at a joint, and the angle between the two interface edges at the node decides
whether there is a corner:

- If the reflex side of the corner is shared by three elements, the two edges from the corner
  into that region should continue the two sides of the corner, so that all three elements have
  angles of about 90° at the corner. The springs only balance edge lengths and would pull these
  edges together. The nodes at the ends of those edges are therefore moved onto the extensions of
  the sides and constrained to move along them.
- If the reflex side is shared by two elements, the edge between them is put on the bisector of
  the reflex angle and constrained to it (e.g. 135° + 135° at a 90° corner).
- At a sharp corner of a paved outer or inner boundary, the reflex side is shared by the fan of
  elements that paving put there. A fan of three elements has two edges from the corner into the
  region (the other two edges at the corner lie along the boundary). They are put on the rays that
  split the reflex angle into three equal angles. A fan of four (`paveFan4Angle`) has three such
  edges. They are put on the rays at a quarter, half and three quarters of the reflex angle.
  Unlike the constraints at an interface, these are kept in every smoothing: the elements along
  a fallback interface are split in the final cleanup, but the elements along an outer or
  inner boundary are not.
- Constrained nodes are kept a minimum distance from the corner.

Corners where the mesh does not have one of these layouts are left alone. The constraints to the
side extensions only apply in the first smoothing. In the second smoothing the elements at the
corner of a fallback interface have been split ([templates](#templates-for-the-elements-at-the-interface)), and holding the new nodes on those lines would squeeze the
elements between them into slivers.

### Untangling and opening flat elements

After the final smoothing, `UntangleInvertedElements` (`MeshCleaner.f90`) repairs the elements
that the smoother could not fix. It uses the **corner Jacobian** of an element: at each corner it
is the cross product of the two edges that meet there. It is positive at a convex corner of a
counter-clockwise element, zero where the corner is flat (180°) and negative where the element is
folded over at that corner. The two steps are:

1. **Untangle inverted elements.** An element where any corner Jacobian is zero or negative is
   folded (tangled), including one that is turned over completely, with all four corner Jacobians
   negative. The corner Jacobians that involve a given node are linear in the position of that
   node. Each of them can be written as the signed distance of the node from
   a line, so the positions where all corners around the node are positive form a convex polygon,
   the "kernel" of the node. Each node of a tangled element that is **not** on a boundary or interface
   curve is moved toward the point where the smallest of these distances is as large as possible,
   i.e. the point deepest inside the kernel (`MoveNodeIntoItsKernel`). The node moves only far
   enough to cover half of the possible improvement of the smallest distance, and it is kept within
   the box spanned by the surrounding elements, so that its neighbors are not disturbed too much.
   Moving one node changes the kernels of its neighbors, so this is repeated, up to 10 times, until
   no tangled elements remain. Nodes on curves are never moved, so an element whose nodes are all
   on curves cannot be untangled.

2. **Open up nearly flat elements.** An element with an angle above 165° is valid but nearly
   degenerate. An element with a maximum angle of 180° it is really a triangle with an extra node on one side.
   The springs cannot always open such an angle, because they only balance edge lengths. A typical case
   is a node `N` of valence 3 where two of its three edges lie on a straight line:

    ```text
      +------+------+
      |  A   |  B   |
      +------N------+      N has three edges: left, right and up
      |      C      |
      |             |      C has an angle of 180° at N
      +-------------+
    ```

    The springs along the line pull equally in opposite directions, and nothing pushes `N` off the
    line into `C`, so `N` is in equilibrium although `C` is flat at `N`. For each element that is
    not tangled but has an angle above 165°, its nodes that are not on a curve are moved with the
    same kernel step as in step 1. In the example, `N` moves down into `C`, so that the angle of
    `C` at `N` drops below 180° and the angles of `A` and `B` at `N` open up. This is done once.

These steps apply to all elements, not only those at interfaces. These clean-up steps are needed
mostly where curves come close to each other or meet at a corner.

### Material assignment

For the ISM-MM format, `SetMaterialProperties` assigns the material IDs after all changes to the
mesh are done. The IDs themselves are set up before meshing, from the `material name` of each
interface chain (or its name if there is none), see the
[ISM-MM](TheISMMeshFileFormats.md#BaseMaterialDefinition). For each interface curve in the order
of definition, an element is given the curve's material ID if more of its nodes are inside the curve
than outside. The nodes that were moved onto this curve are not counted, since a node on the curve
can be on either side of the polygon through the curve points. If the remaining nodes do not
decide, the centroid of the element decides. Since later curves overwrite earlier ones, an element
gets the material of the innermost curve that contains it, provided embedded curves are defined
after the curves containing them.

<!--
## Open questions and known limitations

- The order of embedded interface curves matters for the material assignment. It could be
  determined automatically by testing whether one curve lies inside another.
- Joints are matched to nodes by the chain parameter, not by arc length. For chains whose curves
  have very different lengths, the closest node in parameter may not be the closest one in space.
- A curve of a chain that is shorter than the local element size cannot get its own nodes, and
  two joints can compete for the same node.
- Several thresholds are empirical: the winding number threshold of 0.6, the 0.4 ratio for spreading
  nodes, the corner angle of 135° for the two-way corner split, and the 165° limit for opening flat
  elements.
-->

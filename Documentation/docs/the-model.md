# The Model
At the present time, HOHQMesh is designed to generate quadrilateral meshes in general two dimensional geometries like those shown below in Fig. 15, and extrusions thereof to get three dimensional hex meshes.

![Meshables](https://user-images.githubusercontent.com/3637659/121807852-3302b000-cc56-11eb-93a9-e9c2e1b4ede8.png)
<p align = "center"> Fig. 15. Meshable regions</p>

## Boundaries<a name="Boundaries"></a>


The two dimensional domain to be meshed can be bounded by at most one exterior boundary curve (which can be composed of a chain of curves), as in 15(a) and 15(b), above, and any number of interior boundary curves that either create holes or interfaces along which element edges are forced to lie. For purely external problems, a rectangular outer boundary can be implicitly included, as shown in 15(c).

If no model block is included at all, then a purely Cartesian mesh will be created using parameters set in the control file.

As an example, the model in Fig. 16 has one outer boundary - the outer triangle - and four inner boundaries whose interiors are exterior to the mesh.

![AllFeatures](https://github.com/user-attachments/assets/2f12ca1c-8a20-4c7d-98e6-9d619562a34d)
<p align = "center"> Fig. 16. A mesh whose model uses all curve types. Three <code>END_POINTS_LINE</code>s for the outer triangle. A <code>SPLINE_CURVE</code> for the free-form inner boundary, circles defined by a <code>PARAMETRIC_EQUATION_CURVE</code> and by a <code>CIRCULAR_ARC</code> curve, and an ellipse defined by an <code>ELLIPTIC_ARC</code> curve. (<em>Examples/2D/AllFeatures</em>).</p>

### Internal Boundaries<a name="Interfaces"></a>

It is also possible to include interface boundaries whose interiors are also meshed. This allows one to force element boundaries along curves and to assign different material properties to each region bounded by them. The property is named by the innermost boundary in which an element lies. An example of a domain with two interface boundaries is shown in Fig. 17 (materials appear in different colors). **Right now, interface curves must be defined in the model definition from outer to inner to properly assign material names**. Thus, the innermost circle in Fig. 17 is defined after its enclosing circle. This restriction can be removed by adding code to test whether a given curve lies within another.

![B&M](https://github.com/trixi-framework/HOHQMesh_examples/blob/c4ff208f6f0b2c3782df2356d377dc4be2cc64a8/gallery/embedded-boundaries-small.png?raw=true)
<p align = "center"> Fig. 17. Mesh with interior interfaces bounded by circles.</p>

### Symmetric Meshes<a name="Symmetry"></a>

The mesh generator generates unstructured meshes, and there is no reason in general why a mesh must be symmetric if the model is symmetric. Since symmetry can be a desirable feature, HOHQMesh allows one to define a symmetry boundary about which the mesh will be symmetric by setting boundary names as ":symmetry" (with a colon, so as not to interfere with some other use of the name). The symmetry boundary must be a straight line (no matter how that is defined, see below) and multiple symmetry boundaries must be co-linear. What HOHQMesh does is take a model and mesh it. Then, if one or more of the outer boundary curves are named ":symmetry", that mesh will be reflected about the symmetry line and the result will be a perfectly symmetric mesh, to within rounding error. An example is shown in Fig. 18. If the curve designated as ":symmetry" is not straight, or if any of multiple lines so designated are not co-linear, then an error is posted and the mesh will not be reflected.

![NotREFL](https://github.com/trixi-framework/HOHQMesh/assets/25242486/5e145806-1acb-43c4-b712-ea6eeb703c64)
<p align = "center"> Fig. 18. A mesh (left) reflected about the red boundary line (right).</p>

## Boundary Curves<a name="BoundaryCurves"></a>


Boundaries include the outer boundary, any number of inner boundaries, and interface boundaries that mark material or other separations. No boundary can cross another boundary. Boundary curves are constructed as closed chains of parameterized curves, with the parameter in the interval [0,1], oriented counter-clockwise. The chains can have one or more segments as seen in Fig. 15. In Fig. 15a the outer boundary is constructed from six curves, whereas in Fig. 15b it is bounded by a single one. The inner boundaries in Fig. 15a are a single circle and a square constructed by a chain of four lines. In Fig. 16, the outer triangle is constructed as a chain of straight lines defined as `END_POINTS_LINE`s.

A curve is defined by a block

	\begin{curve_type}
		...
	\end{curve_type}

It is given a name so that boundary conditions can be applied segment-by-segment to a chain.

Currently there are five types of curves that can be defined:

*  Curves defined by equation components.
*  Cubic spline interpolants of a set of nodal points.
*  Straight lines between two points.
*  Circular arcs.
*  Elliptic arcs.

Fig. 16 is an example that uses all four curve-type definitions (<em>Examples/2D/AllFeatures</em>).

The architecture is designed for developers to easily add curve definitions in the future by creating subclasses of the SMCurveClass.

### The Parametric Equation Curve Definition.<a name="ParametricEqn"></a>

Curves can be defined by strings that define the equations for the (x,y,z) components of the curve using the `PARAMETRIC_EQUATION_CURVE` type. An example block for this kind of curve is

	\begin{PARAMETRIC_EQUATION_CURVE}
		name = circle
		xEqn = x(t) = 14.0*cos(2*pi*t)
		yEqn = y(t) = 14.0*sin(2*pi*t)
		zEqn = z(t) = 0.0
	\end{PARAMETRIC_EQUATION_CURVE}

The first line defines the name, followed by the x- , y- and z- equation definitions. **Right now, only two-dimensional meshes in the x-y plane can be generated, so the z=0 equation must be set this way**. The example block defines a closed circular curve of radius 14 named “circle”. The indenting is optional, as is the ordering of the keys within the block. The keywords are “name”, “xEqn”, etc. and must be spelled correctly or an error will be posted when the model is read in. The zEqn keyword line is optional and can be left out.

The equations can be any legal representations of an equation as is standard in most computer languages. The first part, before the equals sign defines the parameter variable, in this case, *t*. On the right hand side is the formula that defines the curve. Exponentiation is defined as in BASIC, like *t^2*. For convenience, the constant **pi** is defined. Like BASIC, number literals are defined as double precision values. There are no integer quantities. Standard functions like sin, cos, tan, atan, log, log10, exp, etc. are also available for use.

### The Spline Curve Definition<a name="Spline"></a>
The second type of curve is the `SPLINE_CURVE` type, which fits a cubic spline to a set of knots at given parameter values. The parameterization does not have to be uniform. An example of a spline-defined curve is

	\begin{SPLINE_CURVE}
		name = SplineBoundaryCurve
		nKnots = 9
		\begin{SPLINE_DATA}
			0.000000000000000 -3.50000000000000  3.50000000000000 0.0
			3.846153846153846E-002 -3.20000000000000  5.00000000000 0.0
			7.692307692307693E-002 -2.00000000000000  6.00000000000 0.0
			0.769230769230769  0.000000000000000 -1.00000000000000 0.0
			0.807692307692308 -1.00000000000000 -1.00000000000000 0.0
			0.846153846153846 -2.00000000000000 -0.800000000000000 0.0
			0.884615384615385 -2.50000000000000  0.000000000000000 0.0
			0.923076923076923 -3.00000000000000  1.00000000000000 0.0
			1.00000000000000 -3.50000000000000  3.50000000000000 0.0
		\end{SPLINE_DATA}
	\end{SPLINE_CURVE}

As before, the first line after the \begin is the name of the curve. It is followed by the number of nodes in the spline. The data columns that follow are the nodes given by t<sub>j</sub>,x<sub>j</sub>,y<sub>j</sub>,z<sub>j</sub>. This particular spline is closed, so the location of the last node is the same as the first. Again, the z<sub>j</sub> values must currently be zero to ensure that curves are in the x-y plane.

The spline data can get rather large, so there is an option to read it from an external file. To read from a file, the `SPLINE_CURVE` block is

	\begin{SPLINE_CURVE}
		name = SplineBoundaryCurve
		file = `pathToFile`
	\end{SPLINE_CURVE}

The data file will have the number of nodes as the first line, followed by the data, e.g.

		9
		0.000000000000000 -3.50000000000000  3.50000000000000 0.0
		3.846153846153846E-002 -3.20000000000000  5.00000000000 0.0
		7.692307692307693E-002 -2.00000000000000  6.00000000000 0.0
		0.769230769230769  0.000000000000000 -1.00000000000000 0.0
		0.807692307692308 -1.00000000000000 -1.00000000000000 0.0
		0.846153846153846 -2.00000000000000 -0.800000000000000 0.0
		0.884615384615385 -2.50000000000000  0.000000000000000 0.0
		0.923076923076923 -3.00000000000000  1.00000000000000 0.0
		1.00000000000000 -3.50000000000000  3.50000000000000 0.0

An example where the curve data is read from a file can be found in Examples/2D/EastCoastUS.

### Endpoints Line Definition<a name="EndPointsLine"></a>
The next type of curve is the `END_POINTS_LINE` type that takes two end points and puts a straight line between them. An example is

	\begin{END_POINTS_LINE}
		name   = B1
		xStart = [0.0,1.0,0.0]
		xEnd   = [2.0,1.0,0.0]
	\end{END_POINTS_LINE}

where the x,y,z values of the point are specified in the array denoted as [x,y,z]. For now, the z component must be 0.0.

### Circular Arc Curve<a name="CircularArc"></a>

Another type of curve defines a circular arc. The angles can be defined either in terms of degrees or radians. If the (optional) *units* keyword is not included, the default is radians.

	\begin{CIRCULAR_ARC}
		name        = circle
		units       = degrees
		center      = [0.0,0.0,0.0]
		radius      = 4.0
		start angle = 0.0
		end angle   = 180.0
	\end{CIRCULAR_ARC}

### Elliptic Arc Curve<a name="EllipticArc"></a>

The final type of curve defines an elliptic arc. The angles can be defined either in terms of degrees or radians. If the (optional) *units* keyword is not included, the default is radians. The x and y radii are specified separately, and the (optional) *rotation* keyword may be passed to rotate the ellipse counterclockwise.

	\begin{ELLIPTIC_ARC}
		name        = ellipse
		units       = degrees
		center      = [0.0,0.0,0.0]
		xRadius     = 4.0
		yRadius     = 2.0
		start angle = 0.0
		end angle   = 180.0
		rotation    = 45.0
	\end{ELLIPTIC_ARC}

## Boundary Chains<a name="Chains"></a>

To allow complex boundary curves and to allow different portions of a boundary to have different boundary conditions applied, curves can be chained together into a closed curve. A chain is defined by curves specified (in order) within a

	\begin{CHAIN}
	...
	\end{CHAIN}

block. Any number of curves can be chained together. The chain itself is also given a name. An example of a chain that defines the boundary of a unit square is

	\begin{CHAIN}
		name = UnitSquare
		\begin{PARAMETRIC_EQUATION_CURVE}
			name = bottom
			xEqn = f(t) = t
			yEqn = f(t) = 0
			zEqn = f(t) = 0
		\end{PARAMETRIC_EQUATION_CURVE}

		\begin{PARAMETRIC_EQUATION_CURVE}
			name = right
			xEqn = f(t) = 1
			yEqn = f(t) = t
			zEqn = f(t) = 0
		\end{PARAMETRIC_EQUATION_CURVE}

		\begin{PARAMETRIC_EQUATION_CURVE}
			name = top
			xEqn = f(t) = 1-t
			yEqn = f(t) = 1
			zEqn = f(t) = 0
		\end{PARAMETRIC_EQUATION_CURVE}

		\begin{PARAMETRIC_EQUATION_CURVE}
			name = bottom
			xEqn = f(t) = 0
			yEqn = f(t) = 1-t
			zEqn = f(t) = 0
		\end{PARAMETRIC_EQUATION_CURVE}
	\end{CHAIN}

Again, the indentation is for readability only, as is the line spacing between the blocks. (Blank lines and lines starting with “%” are ignored.) Also remember that the chain is defined counter-clockwise, and the curves within the chain must be ordered and oriented properly. Chains cannot be chained together. Rem: The use of `PARAMETRIC_EQUATION_CURVE`s in this example predates the addition of the `END_POINTS_LINE` curves, which would be simpler to use here.

## Bottom Topography

A bottom topography can also be added to the model. The most obvious use is when generating three dimensional meshes, where the bottom follows a given profile. But topography can also be used to size the mesh, which is useful for the solution of two-dimensional shallow water flows.

A bottom topography can be defined in one of two ways:

* By supplying a functional form, f(x,y)
* By supplying gridded data in a file

### Topography from a Functional Form
The simplest way to define the bottom topography is with an equation in a `TOPOGRAPHY` block, e.g.,

        \begin{TOPOGRAPHY}
           eqn = h(x,y) = x^2 + y^2
           sizing = ON \or\ OFF (Optional)
        \end{TOPOGRAPHY}

The height function takes two arguments, which are the physical x-y coordinates, unlike the parametric coordinates that define boundary curves. The `sizing` key is optional, with the default being `OFF`.

### Topography from Data

Alternatively, the bottom topography data can be read in from a file, e.g.,

        \begin{TOPOGRAPHY}
           data file = path/to/bottom_data.txt
           sizing = ON \or\ OFF (Optional)
        \end{TOPOGRAPHY}

 The `sizing` key is optional, with the default being `OFF`.

From this data, a bicubic interpolation is used to compute the bottom topography information.
Currently this strategy of bottom topography extrusion relies on *gridded data*. The data file is assumed to come as separate lists of the x coordinate points, with length $n$, the
y coordinate points, with length $m$, and the z coordinate points where the grid data is ordered slice-by-slice in the y direction, with size $m \times n$. Below a small example is provided to clarify the
data file format

     ! Header with the number of points in the x and y direction
      75 50
     ! x node values
     x1
     ...
     x75
     ! y node values
     y1
     ...
     y50
     ! z node values
     z1,1
     z2,1
     ...
     z50,1
     z1,2
     ...
     z50,2
     ...
     z1,75
     ...
     z50,75

### Sizing the Mesh with Bottom Topography<a name="SizingTopography"></a>

When

		sizing = ON

in a TOPOGRAPHY block, e.g.

        \begin{TOPOGRAPHY}
           eqn    = h(x,y) = x^2 + y^2
           sizing = ON
        \end{TOPOGRAPHY}

a two-dimensional mesh is sized according to the curvature of the topography, but does not change the z values of the mesh. For an example, see the top portion of [Fig. 26](three-dimensional-hexahedral-meshes.md#SizingTopography).

## The Model Definition<a name="TheModel"></a>
The model (there is at most one) defines the region that is to be meshed. It is marked by

	\begin{MODEL}
	...
	\end{MODEL}

If the control file does not contain a model block, a Cartesian mesh will be generated.

The model contains at most one outer boundary chain and any number of inner boundary chains. The outer boundary chain (if there is one) is defined by

	\begin{OUTER_BOUNDARY}
		paving = ON **or** OFF **or** GRADED (Optional)
	...
	\end{OUTER_BOUNDARY}

Within the `OUTER_BOUNDARY` block is a list of boundary curves that form a chain. There is no need to explicitly chain (by way of `\begin{CHAIN}`...`\end{CHAIN}`) the curves for the outer boundary, as that is implied.

The optional `paving` key selects how the elements along the outer boundary are made. With `paving = ON`, the default, the elements in a band inside the boundary are removed and the band is [paved](boundary-meshing.md#paving-the-outer-and-inner-boundaries) again from the curve inward. If paving fails, or with `paving = OFF`, the elements next to the boundary are made by [projecting](boundary-meshing.md#fallback-for-boundaries-projection) the nearby mesh edges onto the curve. The key must come before the first curve in the block.

With `paving = GRADED`, the boundary is paved with a [graded band](boundary-meshing.md#graded-paving): a second row of elements and a much wider band, so that the elements grow gradually from the size along the boundary to the size of the background mesh. It is meant for an isolated boundary that is much finer than the background mesh around it, such as an airfoil in a coarse far field. Where the background mesh is already about as fine as the boundary, or other curves are close by, it replaces a regular background mesh with a less regular fill and adds elements, so use `ON` there.

Inner boundaries (if any) are defined within the block

	\begin{INNER_BOUNDARIES}
		paving = ON **or** OFF **or** GRADED (Optional)
	...
	\end{INNER_BOUNDARIES}

Within this block one defines as many curves or `CHAIN`s as there are inner boundaries. The order in which the `CHAIN`s or curves are defined is not important. Use a CHAIN if you want to chain multiple curves together to create a single inner boundary. Outside of a chain, a curve will define a single inner boundary by itself. Note that a standalone curve must close on itself.

The optional `paving` key works as for the outer boundary, for all of the inner boundaries in the block: with `paving = ON`, the default, they are paved from the curve outward, and with `paving = OFF` the elements next to them are made by projection. With `paving = GRADED`, they are paved with a graded band, as described for the outer boundary. It must come before the first `CHAIN` or curve in the block.

Interior interface boundary curves are defined inside the `INTERFACE_BOUNDARIES` block, as if they are interior boundaries,

	\begin{INTERFACE_BOUNDARIES}
		paving = ON **or** OFF (Optional)
	...
	\end{INTERFACE_BOUNDARIES}

The optional `paving` key selects how all of the interface curves in the block are [meshed](boundary-meshing.md#interfaces). With `paving = ON`, the default, the elements in a band around each interface chain are removed and the band is [paved](boundary-meshing.md#interface-paving) again from the curve outward. A chain for which paving fails is meshed with the [fallback strategy](boundary-meshing.md#fallback-for-interfaces-moving-grid-nodes-onto-the-curve), which moves nodes of the background grid onto the curve. With `paving = OFF`, every interface chain is meshed with the fallback strategy. Like the `name` of a `CHAIN`, the key must come before the first `CHAIN` or curve in the block.

Interface boundaries, unlike interior boundaries, do not create holes in model domain or the mesh. _Interface boundaries that are contained (embedded) in other interface boundaries must be defined within the block in order from outer to inner to properly define the material names_. The ordering of interface boundaries that are not embedded in another is not important. (Additions to HOHQMesh to remove this restriction will require code to determine whether or not a given curve is embedded within another, and has not yet been implemented. HOHQMesh essentially uses a painters algorithm to specify the material names.) If interface curves are not being used to delineate material boundaries (i.e. for mesh alignment alone and not with the ISM-MM mesh file format), then the ordering is unimportant.

Cracks (slits of zero width inside the mesh) are defined within the block

	\begin{CRACK_BOUNDARIES}
	...
	\end{CRACK_BOUNDARIES}

Within this block one defines as many curves or `CHAIN`s as there are cracks. Unlike an inner boundary, a crack is an open curve. A `CHAIN` of one or more curves that join end to end, or a single curve, from one tip of the crack to the other. For example,

	\begin{CRACK_BOUNDARIES}
		\begin{CHAIN}
			name = crack
			\begin{END_POINTS_LINE}
				name   = face
				xStart = [4.6, 1.45, 0.0]
				xEnd   = [7.9, 4.9, 0.0]
			\end{END_POINTS_LINE}
		\end{CHAIN}
	\end{CRACK_BOUNDARIES}

The mesh is paved on both sides of the crack, with a fan of four elements around each tip (see `paveFan4Angle` in [Interface meshing](interface-meshing.md)). The two faces of the crack are separate boundaries: each curve `<name>` gives the boundary names `<name>_1` on its left side, going along the curve, and `<name>_2` on its right side. The nodes on the two faces are separate nodes at the same positions, except at the tips, where they are shared, so the duplicate node check reports the pairs on the faces.

Cracks can meet. A crack may end on another crack (a T junction), two cracks may share an end, and two cracks may cross. An end that is closer to another crack than 1% of the length of the shortest crack is moved onto it, so an end does not have to lie exactly on the other curve. Where cracks meet, the mesh has a separate node for each of the regions between them. Cracks that together enclose a region (a closed loop) are **not supported**; a closed curve that splits the mesh is an `INTERFACE_BOUNDARY`. Junctions with very sharp angles between the cracks, below about 40 degrees, give elements with small angles.

A crack can also start on the outer boundary (an edge crack) either on the `OUTER_BOUNDARY` curve or, without one, on the box of the `BACKGROUND_GRID` given by `x0`, `dx` and `N`. As with other cracks, an end that is within 1% of the length of the shortest crack of the boundary is moved onto it, and the part of a crack that lies outside the domain is dropped. Without an outer boundary curve, the box then becomes the outer boundary, with the boundary names `Bottom`, `Right`, `Top` and `Left`, and the background grid is extended by two cells on each side. A crack that runs from the outer boundary to the outer boundary cuts the domain into parts. Each part is meshed separately, and the nodes on the two faces of the crack are at the same positions. Where a crack meets the outer boundary at a sharp angle, the sizer refines the wedge as it does for any sharp corner. Below about 20 degrees this can need more subdivisions than allowed by default (see `-sLimit`), and below about 45 degrees the elements in the wedge have small angles. Where the geometry allows, let a crack meet the boundary at 45 degrees or more.

A crack is **always** paved. If paving fails, it is tried again with half the background grid size, and if that also fails the program stops with an error. A crack must be longer than a background grid cell and should be at least two cells away from the curves it does not touch. A crack **cannot** yet touch an inner or interface boundary.

A crack `CHAIN` can be [optimized](error-controlled-adaptive-meshing.md) with the `optimize`, `continuity` and `tolerance` keys, like an inner boundary, as long as it **does not** reach the outer boundary. A crack that reaches the outer boundary is not optimized, and neither is the outer boundary it reaches, since the domain is then meshed in parts whose boundaries mix pieces of both. A warning is given if either asks for optimization.

The boundary errors are reported by curve, as for the other boundaries. A crack is listed by its `CHAIN` name, with the errors on both of its faces, and the outer boundary with the errors over all of the parts. The sides of the box of the background grid are not listed.

Bottom topography, if any, is defined in the `MODEL` inside a `TOPOGRAPHY` block, for either 2D (for sizing purposes) or 3D (to vary the bottom elevation) meshes,

	\begin{TOPOGRAPHY}
	...
	\end{TOPOGRAPHY}

Two types of blocks are relevant only to three-dimensional meshes. They are the

	\begin{SWEEP_CURVE}
		...
	\end{SWEEP_CURVE}

which defines the curve along which a 3D sweep is made. The second is  a scale factor

	\begin{SWEEP_SCALE_FACTOR}
		...
	\end{SWEEP_SCALE_FACTOR}

which allows the size of the mesh to vary along a sweep curve. Details on what these blocks do can be found in the [3D Meshing](three-dimensional-hexahedral-meshes.md) section.

### Example

As an example, the following defines a model that has a single circular outer boundary and three inner circular boundaries. Two of the curves are defined within a CHAIN (even though there is only a single curve within each). One of them is standalone. Note that *between* the blocks, comments can be inserted starting with “%”. As usual, indentation is for the reader’s eyes only.
Rem: This example also predates the addition of the `CIRCULAR_ARC` curve definition, which could be used to define the circles instead.

	\begin{MODEL}
		\begin{OUTER_BOUNDARY}
			\begin{PARAMETRIC_EQUATION_CURVE}
				name = outer
				xEqn = x(t) = 14.0*cos(2*pi*t)
				yEqn = y(t) = 14.0*sin(2*pi*t)
				zEqn = z(t) = 0.0
			\end{PARAMETRIC_EQUATION_CURVE}
		\end{OUTER_BOUNDARY}
	%
	%	Inner boundaries, if any, are any number of chains
	%	of curves. Each inner boundary is defined within a CHAIN.
	%
		\begin{INNER_BOUNDARIES}
			\begin{CHAIN}
				name = Boundary 1
				\begin{PARAMETRIC_EQUATION_CURVE}
					name = Circle1
					xEqn = f(t) = -10.25 + 0.2*cos(2*pi*t)
					yEqn = f(t) = 3.0 + 0.2*sin(2*pi*t)
					zEqn = z(t) = 0.0
				\end{PARAMETRIC_EQUATION_CURVE}
			\end{CHAIN}

 			\begin{PARAMETRIC_EQUATION_CURVE}
				name = Circle2
				xEqn = f(t) = -5.1 + 1.0*cos(2*pi*t)
				yEqn = f(t) = 1.0*sin(2*pi*t) - 4.1
				zEqn = z(t) = 0.0
			\end{PARAMETRIC_EQUATION_CURVE}

		   \begin{CHAIN}
		     name = Boundary 3
	            \begin{PARAMETRIC_EQUATION_CURVE}
				name = Circle3
				xEqn = f(t) = -12.0 + 0.5*cos(2*pi*t)
				yEqn = f(t) = 0.5*sin(2*pi*t) - 0.5
				zEqn = z(t) = 0.0
		      \end{PARAMETRIC_EQUATION_CURVE}
	   		\end{CHAIN}
		\end{INNER_BOUNDARIES}
	\end{MODEL}

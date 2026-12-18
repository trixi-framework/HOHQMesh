! MIT License
!
! Copyright (c) 2010-present David A. Kopriva and other contributors: AUTHORS.md
!
! Permission is hereby granted, free of charge, to any person obtaining a copy
! of this software and associated documentation files (the "Software"), to deal
! in the Software without restriction, including without limitation the rights
! to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
! copies of the Software, and to permit persons to whom the Software is
! furnished to do so, subject to the following conditions:
!
! The above copyright notice and this permission notice shall be included in all
! copies or substantial portions of the Software.
!
! THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
! IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
! FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
! AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
! LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
! OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
! SOFTWARE.
!
! --- End License
!
!////////////////////////////////////////////////////////////////////////
!
!      Sizer.f90
!      Created: August 15, 2013 1:01 PM
!      By: David Kopriva
!
!////////////////////////////////////////////////////////////////////////
!
      MODULE MeshSizerClass
      USE SMConstants
      USE ChainedSegmentedCurveClass
      USE ProgramGlobals
      USE Geometry
      USE FTLinkedListClass
      USE FTLinkedListIteratorClass
      USE SizerControls
      USE SMTopographyClass

      IMPLICIT NONE
!
!     ------------------------------------------------------------------
!     The points of a segmented curve chain copied into plain arrays, so
!     that the loops over all points do not go through the object
!     accessors. pointIndex/segmentIndex map back to the chain, and box
!     = [xMin, xMax, yMin, yMax] bounds the points.
!     ------------------------------------------------------------------
!
      TYPE ChainPoints
         INTEGER                                    :: count
         CLASS(ChainedSegmentedCurve), POINTER      :: chain => NULL()
         REAL(KIND=RP)                              :: box(4)
         REAL(KIND=RP), DIMENSION(:,:), ALLOCATABLE :: x, nHat
         REAL(KIND=RP), DIMENSION(:)  , ALLOCATABLE :: invScale
         INTEGER      , DIMENSION(:)  , ALLOCATABLE :: segmentIndex, pointIndex
         REAL(KIND=RP), DIMENSION(:)  , ALLOCATABLE :: mirrorArc     ! On a crack: arcLength of the same point on the other face, else -1
         REAL(KIND=RP), DIMENSION(:)  , ALLOCATABLE :: mirrorSlack   ! Two point spacings of the curve of the point
         REAL(KIND=RP), DIMENSION(:,:), ALLOCATABLE :: junctionDist  ! (k,n): along the chain from point n to junction k
         REAL(KIND=RP), DIMENSION(:)  , ALLOCATABLE :: arcLength     ! Along the chain from its first point
         REAL(KIND=RP)                              :: totalLength   ! Of the closed chain
         REAL(KIND=RP), DIMENSION(:)  , ALLOCATABLE :: kinkArcLength ! Of the sharp corners (see cornerKinkDot)
         REAL(KIND=RP), DIMENSION(:,:,:), ALLOCATABLE :: kinkNormals ! (:,1:2,k): of the sides before and after kink k
      END TYPE ChainPoints
!
!     ------------------------------------------------------------------
!     Sharp corners and the self-distance size
!
!     The self-distance test (nearestFacingPoint with selfIndex)
!     looks for two points of the same curve that face each other across
!     a narrow gap, and sets the local mesh size from their distance. At
!     a corner sharper than about 46 degrees, the points on the two sides
!     next to the apex also face each other, but there is no gap.
!     Their distance is proportional to the point spacing along the
!     curve. ResizeSegmentedCurves (MeshProject.f90) refines the curve points
!     to fit that size, which halves the distance again, so the predicted
!     size never converges. So a facing pair that sits on the two
!     sides of a sharp corner is skipped (isAcrossCorner); the corner is
!     then sized by the other criteria, such as curvature and nearby curves.
!
!     A facing pair i, j counts as across a corner, not across a gap,
!     when all three of the following hold:
!       1. The shorter way along the curve from i to j is at most
!          cornerPathRatio (6) times their straight distance. Across a
!          real gap the curve goes a long way round between them.
!       2. That shorter way passes a kink: a point where the normal turns
!          by more than ACOS(cornerKinkDot) (≈110 degrees) from the point
!          before. Where two segments of a chain meet, each has its own
!          point with its own normal, so a corner's whole turn is between
!          those two points. Rounded notches and channels turn gradually,
!          and the 90 degree corners at the ends of a square slot are
!          below the limit, so they remain gaps.
!       3. The normals at i and j are within ACOS(cornerSideDot)
!          (≈20 degrees) of the normals of the two sides that meet at that
!          kink, one point on each side. This keeps a curved cove next to
!          a sharp edge (for example the slat cove of an airfoil) a gap.
!     Without conditions 2 and 3 rounded notches could be treated as
!     corners, and so lost their gap sizing.
!     ------------------------------------------------------------------
!
      REAL(KIND=RP), PARAMETER, PRIVATE :: cornerPathRatio = 6.0_RP
      REAL(KIND=RP), PARAMETER, PRIVATE :: cornerKinkDot   = -0.342_RP
      REAL(KIND=RP), PARAMETER, PRIVATE :: cornerSideDot   = 0.94_RP
!
!     ------------------------------------------------------------------
!     A binary tree over runs of consecutive points of a ChainPoints, to
!     find the points in a box, or the nearest point that faces a given
!     one (the normals are used only for the latter). Node k holds points
!     first(k):last(k), their bounding box = [xMin, xMax, yMin, yMax],
!     the mean direction of their normals, nMean, and the largest angle
!     of a normal from it, spread (PI if the normals do not lie in a
!     cone). left(k) = 0 for a leaf.
!     ------------------------------------------------------------------
!
      TYPE ChainPointTree
         INTEGER                                    :: nNodes
         INTEGER      , DIMENSION(:)  , ALLOCATABLE :: first, last, left, right
         REAL(KIND=RP), DIMENSION(:,:), ALLOCATABLE :: box, nMean
         REAL(KIND=RP), DIMENSION(:)  , ALLOCATABLE :: spread
      END TYPE ChainPointTree
!
!     ----------------------------------------------------------------
!     The refinement centers and lines in arrays for controlSize. A
!     center only needs to be evaluated closer than the distance where
!     its size reaches the base size, cutoffSquared, see
!     BuildControlEntries.
!     ----------------------------------------------------------------
!
      TYPE SizerCenterEntry
         TYPE(SizerCenterControl), POINTER :: center => NULL()
         REAL(KIND=RP)                     :: cutoffSquared
      END TYPE SizerCenterEntry

      TYPE SizerLineEntry
         TYPE(SizerLineControl), POINTER :: line => NULL()
      END TYPE SizerLineEntry
!
!     ---------------------
!     Class type definition
!     ---------------------
!
      TYPE, EXTENDS(FTObject) :: MeshSizer
         INTEGER                                   :: noOfInnerBoundaries
         INTEGER                                   :: noOfInterfaceBoundaries
         REAL(KIND=RP)                             :: baseSize
         REAL(KIND=RP)                             :: xMin(3), xMax(3)
         CLASS(FTLinkedList)         , POINTER     :: controlsList            => NULL()
         CLASS(ChainedSegmentedCurve), POINTER     :: outerBoundary           => NULL()
         CLASS(FTLinkedList)         , POINTER     :: innerBoundariesList     => NULL()
         CLASS(FTLinkedList)         , POINTER     :: interfaceBoundariesList => NULL()
         CLASS(SMTopography)         , POINTER     :: topography              => NULL()
!
!        ------------------------------------------------------------
!        Positions of the points of all the boundary curves, and a tree
!        over each, used to find the curve sizes in a box. Built on
!        first use and cleared when the boundary curves change.
!        ------------------------------------------------------------
!
         TYPE(ChainPoints)   , DIMENSION(:), ALLOCATABLE :: boxSearchPoints
         TYPE(ChainPointTree), DIMENSION(:), ALLOCATABLE :: boxSearchTrees
!
!        ---------------------------------------------------------------
!        Refinement controls for controlSize and sizeFunctionMinimumOnBox,
!        built on first use for the base size controlsBaseSize (see
!        EnsureControlEntries) and cleared when controls are added
!        ---------------------------------------------------------------
!
         TYPE(SizerCenterEntry), DIMENSION(:), ALLOCATABLE :: centerEntries
         TYPE(SizerLineEntry)  , DIMENSION(:), ALLOCATABLE :: lineEntries
         REAL(KIND=RP)                                     :: controlsBaseSize = -1.0_RP
!
!        ========
         CONTAINS
!        ========
!
         PROCEDURE :: initWithProperties => initMeshSizer
         FINAL     :: destructMeshSizer
         PROCEDURE :: printDescription   => printSizerDescription
         PROCEDURE :: addSizerCenterControl
         PROCEDURE :: addSizerLineControl
         PROCEDURE :: addBoundaryCurve
         PROCEDURE :: sizeFunctionMinimumOnBox
         PROCEDURE :: setBaseSize
         PROCEDURE :: setBottomTopography
         PROCEDURE :: sizeRatio

      END TYPE MeshSizer

      TYPE SizerCurvePtr
         CLASS(ChainedSegmentedCurve), POINTER :: curve => NULL()
      END TYPE SizerCurvePtr

!
!     ========
      CONTAINS
!     ========
!
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE initMeshSizer( self, baseSize, xMin, xMax )
         IMPLICIT NONE
         CLASS(MeshSizer) :: self
         REAL(KIND=RP)    :: baseSize(3), xMin(3), xMax(3)

         CALL self % FTObject % init()

         CALL self % setBaseSize(MAXVAL(baseSize))

         self % noOfInnerBoundaries     = 0
         self % noOfInterfaceBoundaries = 0
         self % xMin                    = xMin
         self % xMax                    = xMax

         self % outerBoundary           => NULL()
         self % innerBoundariesList     => NULL()
         self % interfaceBoundariesList => NULL()
         self % topography              => NULL()

         ALLOCATE(self % controlsList)
         CALL self % controlsList % init()

      END SUBROUTINE initMeshSizer
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE destructMeshSizer(self)
         IMPLICIT NONE
         TYPE(MeshSizer) :: self
         CLASS(FTObject), POINTER  :: obj

         IF ( ASSOCIATED(self % controlsList) )     THEN
            obj => self % controlsList
            CALL release(obj)
         END IF

         IF ( ASSOCIATED(self % innerBoundariesList) )     THEN
            obj => self % innerBoundariesList
            CALL release(obj)
         END IF

         IF ( ASSOCIATED(self % interfaceBoundariesList) )     THEN
            obj => self % interfaceBoundariesList
            CALL release(obj)
         END IF

         IF ( ASSOCIATED(self % outerBoundary) )     THEN
            obj => self % outerBoundary
            CALL release(obj)
         END IF

         IF ( ASSOCIATED(self % topography) )     THEN
            obj => self % topography
            CALL release(obj)
         END IF

      END SUBROUTINE destructMeshSizer
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE releaseSizer(self)
         IMPLICIT NONE
         TYPE (MeshSizer), POINTER :: self
         CLASS(FTObject) , POINTER :: obj

         IF(.NOT. ASSOCIATED(self)) RETURN

         obj => self
         CALL releaseFTObject(self = obj)
         IF ( .NOT. ASSOCIATED(obj) )     THEN
            self => NULL()
         END IF
      END SUBROUTINE releaseSizer
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE clearBoundaryCurves( self )
         IMPLICIT NONE
         TYPE (MeshSizer) :: self
         CLASS(FTObject), POINTER  :: obj

         IF ( ASSOCIATED(self % innerBoundariesList) )     THEN
            obj => self % innerBoundariesList
            CALL release(obj)
         END IF

         IF ( ASSOCIATED(self % interfaceBoundariesList) )     THEN
            obj => self % interfaceBoundariesList
            CALL release(obj)
         END IF

         IF ( ASSOCIATED(self % outerBoundary) )     THEN
            obj => self % outerBoundary
            CALL release(obj)
         END IF

         NULLIFY(self % outerBoundary)
         NULLIFY(self % interfaceBoundariesList)
         NULLIFY(self % innerBoundariesList)

         self % noOfInnerBoundaries     = 0
         self % noOfInterfaceBoundaries = 0

         IF ( ALLOCATED(self % boxSearchPoints) )     DEALLOCATE(self % boxSearchPoints, self % boxSearchTrees)

      END SUBROUTINE clearBoundaryCurves
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE setBaseSize(self, baseSize)
         IMPLICIT NONE
         CLASS(MeshSizer) :: self
         REAL(KIND=RP)    :: baseSize
         self % baseSize = baseSize
      END SUBROUTINE setBaseSize
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE addSizerCenterControl(self,center)
         IMPLICIT NONE
         CLASS(MeshSizer)                   :: self
         CLASS(SizerCenterControl), POINTER :: center
         CLASS(FTObject)          , POINTER :: obj => NULL()

         IF ( .NOT.ASSOCIATED(self % controlsList) )     THEN
            ALLOCATE(self % controlsList)
            CALL self % controlsList % init()
         END IF

         obj => center
         CALL self % controlsList % add(obj)

         IF ( ALLOCATED(self % centerEntries) )     DEALLOCATE(self % centerEntries, self % lineEntries)

      END SUBROUTINE addSizerCenterControl
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE addSizerLineControl(self,line)
         IMPLICIT NONE
         CLASS(MeshSizer)                 :: self
         CLASS(SizerLineControl), POINTER :: line
         CLASS(FTObject)        , POINTER :: obj => NULL()

         IF ( .NOT.ASSOCIATED(self % controlsList) )     THEN
            ALLOCATE(self % controlsList)
            CALL self % controlsList % init()
         END IF

         obj => line
         CALL self % controlsList % add(obj)

         IF ( ALLOCATED(self % centerEntries) )     DEALLOCATE(self % centerEntries, self % lineEntries)

      END SUBROUTINE addSizerLineControl
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE addBoundaryCurve( self, segmentedCurve, curveType )
         IMPLICIT NONE
         CLASS(MeshSizer)                      :: self
         CLASS(ChainedSegmentedCurve), POINTER :: segmentedCurve
         INTEGER                               :: curveType ! = INNER, OUTER, INTERIOR_INTERFACE
         CLASS(FTObject), POINTER              :: obj => NULL()

         IF ( ALLOCATED(self % boxSearchPoints) )     DEALLOCATE(self % boxSearchPoints, self % boxSearchTrees)

         SELECT CASE ( curveType )

            CASE( INNER )

               IF ( .NOT.ASSOCIATED(self % innerBoundariesList) )     THEN
                  ALLOCATE(self % innerBoundariesList)
                  CALL self %  innerBoundariesList % init()
               END IF

               obj => segmentedCurve
               CALL self %  innerBoundariesList % add(obj)
               self % noOfInnerBoundaries = self % noOfInnerBoundaries + 1

            CASE( INTERIOR_INTERFACE )

               IF ( .NOT.ASSOCIATED(self % interfaceBoundariesList) )     THEN
                  ALLOCATE(self % interfaceBoundariesList)
                  CALL self %  interfaceBoundariesList % init()
               END IF

               obj => segmentedCurve
               CALL self %  interfaceBoundariesList % add(obj)
               self % noOfInterfaceBoundaries = self % noOfInterfaceBoundaries + 1

            CASE( OUTER )

               self % outerBoundary => segmentedCurve
               CALL self % outerBoundary % retain()
            CASE DEFAULT
         END SELECT

      END SUBROUTINE addBoundaryCurve
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE setBottomTopography(self, topography)
         IMPLICIT NONE
         CLASS(MeshSizer)             :: self
         CLASS(SMTopography), POINTER :: topography

         self % topography => topography
         CALL self % topography % retain()

      END SUBROUTINE setBottomTopography
!
!////////////////////////////////////////////////////////////////////////
!
      FUNCTION sizeFunctionMinimumOnBox( sizer, xMin, xMax ) RESULT(hMin)
         USE IntervalSearchModule
         !TODO: Should switch to a good minimization algorithm. Use linear search for now.
         IMPLICIT NONE
!
!        ---------
!        Arguments
!        ---------
!
         CLASS(MeshSizer) :: sizer
         REAL(KIND=RP)    :: xMin(3), xMax(3)
         REAL(KIND=RP)    :: hMin
!
!        ---------------
!        local variables
!        ---------------
!
         REAL(KIND=RP)                      :: dX(3)
         REAL(KIND=RP)                      :: x(3), boundingBox(6)
         REAL(KIND=RP)                      :: cSize, aSize
         REAL(KIND=RP)                      :: cHeight, cWidth, cDim
         REAL(KIND=RP)                      :: kappa
         INTEGER                            :: i,j, nX(3) = [10,10,0]
         REAL(KIND=RP), PARAMETER           :: SIZE_FACTOR = 0.9_RP
         INTEGER, DIMENSION(:), ALLOCATABLE :: nearCenters
         INTEGER                            :: nNear

         TYPE (FTLinkedListIterator) , POINTER :: iterator            => NULL()
         CLASS(FTObject)             , POINTER :: obj                 => NULL()
         CLASS(ChainedSegmentedCurve), POINTER :: segmentedCurveChain => NULL()
!
!        -----------------------------------------
!        Sizes determined by centers/line controls
!        -----------------------------------------
!
         hMin = HUGE(hMin)
         x(3) = 0.0_RP ! The sample points below set only x(1:2)

         IF ( ASSOCIATED(sizer % controlsList) )     THEN
            CALL EnsureControlEntries( sizer )
            CALL CentersNearBox( sizer, xMin, xMax, nearCenters, nNear )
            dX(1:2) = (xMax(1:2) - xMin(1:2))/nX(1:2)
            dX(3)   = 0.0_RP ! The box is sampled in x and y only (nX(3) = 0)
            DO j = 0, nX(2)
               x(2) = xMin(2) + j*dx(2)
               DO i = 0, nX(1)
                  x(1) = xMin(1) + i*dx(1)
                  hMin = MIN( hMin, controlSizeWithCenters(sizer, x, nearCenters, nNear) )
              END DO
            END DO
         END IF
!
!        -----------------------------------------
!        Sizes determined by the bottom topography
!        -----------------------------------------
!
         IF ( ASSOCIATED(sizer % topography) )     THEN
            dX(1:2) = (xMax(1:2) - xMin(1:2))/nX(1:2)
            dX(3)   = 0.0_RP ! The box is sampled in x and y only (nX(3) = 0)
            TLoop : DO j = 0, nX(2)
               x(2) = xMin(2) + j*dx(2)
               DO i = 0, nX(1)
                  x(1) = xMin(1) + i*dx(1)
                  kappa = sizer % topography % principalCurvatureAt(x)
                  IF ( kappa > 0.0_RP )     hMin = MIN( hMin, 1.0_RP/SQRT(kappa) ) ! No size limit where flat
                  IF(hMin < SIZE_FACTOR*dX(1)) EXIT TLoop
               END DO
            END DO TLoop
         END IF
!
!        ------------------------------------
!        Sizes given by curves in the domain.
!        ------------------------------------
!
         cSize = TINY(cSize)
         IF ( .NOT.ALLOCATED(sizer % boxSearchPoints) )     CALL BuildBoxSearchPoints(sizer)
         DO i = 1, SIZE(sizer % boxSearchPoints)
            cSize = MAX( cSize, invCurveSizeForBox(sizer % boxSearchPoints(i), sizer % boxSearchTrees(i), xMin, xMax ) )
         END DO
         cSize = 1.0_RP/cSize
!
!        ------------------------------------------------------
!        Sizes given by areas of the outer and interface curves
!        ------------------------------------------------------
!
         aSize = HUGE(aSize)
         IF( ASSOCIATED(sizer % outerBoundary) )     THEN
            boundingBox = sizer % outerBoundary % boundingBox
            IF(Point_IsInsideBox(xMin, boundingBox) .OR. &
               Point_IsInsideBox(xMax, boundingBox)) THEN

               cHeight = Height( sizer % outerBoundary )
               cWidth  = Width ( sizer % outerBoundary )
               cDim    = MIN(cHeight,cWidth)
               aSize   = cDim/minNumberOfElementsInsideArea
            END IF
         END IF

         IF ( ASSOCIATED(sizer % interfaceBoundariesList) )     THEN
            ALLOCATE(iterator)
            CALL iterator % initwithFTLinkedListClass(sizer % interfaceBoundariesList)
            CALL iterator % setToStart
            DO WHILE (.NOT.iterator % isAtEnd())
               obj => iterator % object()
               CALL castToChainedSegmentedCurve(obj,segmentedCurveChain)

               IF(Point_IsInsideBox(xMin,segmentedCurveChain % boundingBox) .OR. &
                  Point_IsInsideBox(xMax,segmentedCurveChain % boundingBox)) THEN

                  cHeight = Height( segmentedCurveChain )
                  cWidth  = Width ( segmentedCurveChain )
                  cDim    = MIN(cHeight,cWidth)
                  aSize   = MIN(cDim/minNumberOfElementsInsideArea,aSize)
               END IF

               CALL iterator % moveToNext()
            END DO
            obj => iterator
            CALL release(obj)
         END IF
!
!        -------------------------
!        Final choice for the size
!        -------------------------
!
         hMin = MIN( hMin, cSize, sizer % baseSize, aSize )

      END FUNCTION sizeFunctionMinimumOnBox

!
!////////////////////////////////////////////////////////////////////////
!
      REAL(KIND=RP) FUNCTION controlSize( self, x )

         IMPLICIT NONE
!
!        ---------
!        Arguments
!        ---------
!
         CLASS(MeshSizer) :: self
         REAL(KIND=RP)    :: x(3)
!
!        ---------------
!        Local variables
!        ---------------
!
         INTEGER, DIMENSION(:), ALLOCATABLE :: allCenters
         INTEGER                            :: k

         IF ( ASSOCIATED(self % controlsList) )     THEN
            CALL EnsureControlEntries( self )
            allCenters = [(k, k = 1, SIZE(self % centerEntries))]
            controlSize = controlSizeWithCenters( self, x, allCenters, SIZE(allCenters) )
         ELSE
            controlSize = 1.0_RP/(1.0_RP/self % baseSize) ! As with no centers, bit for bit
         END IF

      END FUNCTION controlSize
!
!////////////////////////////////////////////////////////////////////////
!
      REAL(KIND=RP) FUNCTION controlSizeWithCenters( self, x, centers, nCenters )
!
!     ----------------------------------------------------------------
!     The size at x given by the refinement controls, looking only at
!     the center entries centers(1:nCenters), which must include every
!     center whose cutoff reaches x. The entries must be built.
!     ----------------------------------------------------------------
!
         IMPLICIT NONE
!
!        ---------
!        Arguments
!        ---------
!
         CLASS(MeshSizer) :: self
         REAL(KIND=RP)    :: x(3)
         INTEGER          :: centers(:), nCenters
!
!        ---------------
!        Local variables
!        ---------------
!
         TYPE(SizerCenterControl), POINTER :: center => NULL()
         REAL(KIND=RP)                     :: hFunInv, dSquared
         INTEGER                           :: k, n

         hFunInv = 1.0_RP/self % baseSize
!
!        --------------------------------
!        Sizes given by centers and lines
!        --------------------------------
!
         DO n = 1, nCenters
            k        =  centers(n)
            center   => self % centerEntries(k) % center
            dSquared =  (x(1) - center % center(1))**2 + (x(2) - center % center(2))**2
            IF ( dSquared >= self % centerEntries(k) % cutoffSquared )     CYCLE
            hFunInv = MAX(hFunInv , hInvForCenter( center, x ) )
         END DO

         DO k = 1, SIZE(self % lineEntries)
            hFunInv = MAX(hFunInv , hInvForLineControl( self % lineEntries(k) % line, x ) )
         END DO
!
!        -------------------------
!        Compute the size function
!        -------------------------
!
         controlSizeWithCenters = 1.0_RP/hFunInv

      END FUNCTION controlSizeWithCenters
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE CentersNearBox( self, xMin, xMax, nearCenters, nNear )
!
!     ---------------------------------------------------------------
!     The center entries, nearCenters(1:nNear), whose cutoff reaches
!     the box. A center is left out only if its distance to the box,
!     enlarged by a margin well above the rounding of the points that
!     are evaluated in it, is beyond its cutoff by more than rounding.
!     ---------------------------------------------------------------
!
         IMPLICIT NONE
         CLASS(MeshSizer)                   :: self
         REAL(KIND=RP)                      :: xMin(3), xMax(3)
         INTEGER, DIMENSION(:), ALLOCATABLE :: nearCenters
         INTEGER                            :: nNear

         INTEGER       :: k
         REAL(KIND=RP) :: margin, dx, dy, c(2)

         IF ( .NOT.ALLOCATED(nearCenters) )     ALLOCATE(nearCenters(SIZE(self % centerEntries)))
         margin = 1.0E-6_RP*MAX(xMax(1) - xMin(1), xMax(2) - xMin(2)) + 8.0_RP*SPACING(MAXVAL(ABS([xMin, xMax])))
         nNear  = 0
         DO k = 1, SIZE(self % centerEntries)
            IF ( self % centerEntries(k) % cutoffSquared < 0.0_RP )     CYCLE
            c  = self % centerEntries(k) % center % center(1:2)
            dx = MAX(xMin(1) - margin - c(1), c(1) - xMax(1) - margin, 0.0_RP)
            dy = MAX(xMin(2) - margin - c(2), c(2) - xMax(2) - margin, 0.0_RP)
            IF ( (dx**2 + dy**2)*(1.0_RP - 1.0E-9_RP) >= self % centerEntries(k) % cutoffSquared )     CYCLE
            nNear              = nNear + 1
            nearCenters(nNear) = k
         END DO

      END SUBROUTINE CentersNearBox
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE EnsureControlEntries( self )
!
!     ------------------------------------------------------------
!     Build the control entries if there are none yet, or if they
!     were built for another base size
!     ------------------------------------------------------------
!
         IMPLICIT NONE
         CLASS(MeshSizer) :: self

         IF ( .NOT.ALLOCATED(self % centerEntries) )     THEN
            CALL BuildControlEntries( self )
         ELSE IF ( self % controlsBaseSize /= self % baseSize )     THEN
            CALL BuildControlEntries( self )
         END IF

      END SUBROUTINE EnsureControlEntries
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE BuildControlEntries( self )
!
!     -------------------------------------------------------------------
!     Copy the refinement controls into arrays. controlSize starts from
!     1/baseSize, so a center can only change the size where its 1/h is
!     larger than that. A smooth center has 1/h = 3^(-d/width)/meshSize,
!     which is below 1/baseSize for
!        d > width*LOG(baseSize/meshSize)/LOG(3).
!     The cutoff adds 0.01*width to that, where 1/h is at least 1% below
!     1/baseSize, so skipping the center beyond the cutoff cannot change
!     the result, not even by rounding. A sharp center is evaluated up to
!     slightly beyond its width. A center with meshSize >= baseSize never
!     changes the size and is always skipped.
!     -------------------------------------------------------------------
!
         IMPLICIT NONE
         CLASS(MeshSizer) :: self

         CLASS(FTLinkedListIterator), POINTER :: iterator => NULL()
         CLASS(FTObject)            , POINTER :: obj      => NULL()
         INTEGER                              :: numCenters, numLines
         REAL(KIND=RP)                        :: r

         IF ( ALLOCATED(self % centerEntries) )     DEALLOCATE(self % centerEntries, self % lineEntries)

         ALLOCATE(iterator)
         CALL iterator % initwithFTLinkedListClass( self % controlsList)
!
!        -----------------------
!        Count, then fill arrays
!        -----------------------
!
         numCenters = 0
         numLines   = 0
         CALL iterator % setToStart()
         DO WHILE (.NOT.iterator % isAtEnd())
            obj => iterator % object()
            SELECT TYPE(obj)
               TYPE IS (SizerCenterControl)
                  numCenters = numCenters + 1
               TYPE IS (SizerLineControl)
                  numLines = numLines + 1
               CLASS DEFAULT
            END SELECT
            CALL iterator % moveToNext()
         END DO
         ALLOCATE( self % centerEntries(numCenters), self % lineEntries(numLines) )

         numCenters = 0
         numLines   = 0
         CALL iterator % setToStart()
         DO WHILE (.NOT.iterator % isAtEnd())
            obj => iterator % object()
            SELECT TYPE(obj)
               TYPE IS (SizerCenterControl)
                  numCenters = numCenters + 1
                  self % centerEntries(numCenters) % center => obj
                  IF ( obj % meshSize >= self % baseSize )     THEN
                     self % centerEntries(numCenters) % cutoffSquared = -1.0_RP
                  ELSE IF ( obj % centerType == CENTER_SMOOTH )     THEN
                     r = obj % width*LOG(self % baseSize/obj % meshSize)/LOG(3.0_RP) + 0.01_RP*obj % width
                     self % centerEntries(numCenters) % cutoffSquared = r**2
                  ELSE
                     self % centerEntries(numCenters) % cutoffSquared = (1.000001_RP*obj % width)**2
                  END IF
               TYPE IS (SizerLineControl)
                  numLines = numLines + 1
                  self % lineEntries(numLines) % line => obj
               CLASS DEFAULT
            END SELECT
            CALL iterator % moveToNext()
         END DO
         CALL releaseFTLinkedListIteratorClass(iterator)

         self % controlsBaseSize = self % baseSize

      END SUBROUTINE BuildControlEntries
!
!////////////////////////////////////////////////////////////////////////
!
      REAL(KIND=RP) FUNCTION invCurveSizeForBox(points, tree, xMin, xMax )
      USE Geometry
      IMPLICIT NONE
!
!     ----------------------------------------------------------
!     Largest inverse scale of the curve points inside the box.
!     Points clearly outside the box are skipped with a bounding
!     box test whose margin is larger than the tolerance used by
!     PointInQuad, which then decides for the remaining points.
!     Runs of points whose bounding box in the tree of the points
!     is clearly outside are skipped as a whole.
!     ----------------------------------------------------------
!
!        ---------
!        Arguments
!        ---------
!
         REAL(KIND=RP)        :: xMin(3), xMax(3)
         TYPE(ChainPoints)    :: points
         TYPE(ChainPointTree) :: tree
!
!        ---------------
!        Local variables
!        ---------------
!
         REAL(KIND=RP)                    :: nodes(3,4), x(3)
         CLASS(FRSegmentedCurve), POINTER :: c => NULL()
         INTEGER, PARAMETER               :: MAX_DEPTH = 128 ! The tree is about log2(count/16) deep
         INTEGER                          :: n, node, nStack, stack(MAX_DEPTH)
         REAL(KIND=RP)                    :: s, w, h, marginX, marginY
         REAL(KIND=RP)                    :: xLeft, xRight, yBottom, yTop

         invCurveSizeForBox = 0.0_RP

         w = xMax(1) - xMin(1)
         h = xMax(2) - xMin(2)
         marginX = 1.0E-6_RP*MAX(w,h) + 8.0_RP*EPSILON(1.0_RP)/h + 8.0_RP*SPACING(MAX(ABS(xMin(1)),ABS(xMax(1))))
         marginY = 1.0E-6_RP*MAX(w,h) + 8.0_RP*EPSILON(1.0_RP)/w + 8.0_RP*SPACING(MAX(ABS(xMin(2)),ABS(xMax(2))))
         xLeft   = xMin(1) - marginX
         xRight  = xMax(1) + marginX
         yBottom = xMin(2) - marginY
         yTop    = xMax(2) + marginY

         IF ( points % box(2) < xLeft   .OR. points % box(1) > xRight .OR. &
              points % box(4) < yBottom .OR. points % box(3) > yTop )     RETURN

         nodes(:,1) = xMin
         nodes(:,2) = (/xMax(1),xMin(2), 0.0_RP/)
         nodes(:,3) = xMax
         nodes(:,4) = (/xMin(1),xMax(2), 0.0_RP/)

         IF ( points % count == 0 )     RETURN
         nStack   = 1
         stack(1) = 1
         DO WHILE ( nStack > 0 )
            node   = stack(nStack)
            nStack = nStack - 1
            IF ( tree % box(2,node) < xLeft   .OR. tree % box(1,node) > xRight .OR. &
                 tree % box(4,node) < yBottom .OR. tree % box(3,node) > yTop )     CYCLE
            IF ( tree % left(node) /= 0 )     THEN
               stack(nStack+1) = tree % left(node)
               stack(nStack+2) = tree % right(node)
               nStack = nStack + 2
               CYCLE
            END IF

            DO n = tree % first(node), tree % last(node)
               IF ( points % x(1,n) < xLeft   .OR. points % x(1,n) > xRight .OR. &
                    points % x(2,n) < yBottom .OR. points % x(2,n) > yTop )     CYCLE
               x = points % x(:,n)
               IF ( PointInQuad(nodes,x) )     THEN
                  c => points % chain % segmentedCurveAtIndex(points % segmentIndex(n))
                  s =  c % invScaleAtIndex(points % pointIndex(n))
                  invCurveSizeForBox =  MAX(s, invCurveSizeForBox)
               END IF
            END DO
         END DO

      END FUNCTION invCurveSizeForBox
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE BuildBoxSearchPoints( sizer )
!
!     -----------------------------------------------------------
!     Gather the points of the outer, inner, and interface curves
!     for invCurveSizeForBox. Only the positions are used, which
!     do not change; the scales are looked up on the curves.
!     -----------------------------------------------------------
!
         IMPLICIT NONE
         CLASS(MeshSizer) :: sizer

         INTEGER :: numberOfChains, k

         numberOfChains = sizer % noOfInnerBoundaries + sizer % noOfInterfaceBoundaries
         IF ( ASSOCIATED(sizer % outerBoundary) )     numberOfChains = numberOfChains + 1
         ALLOCATE( sizer % boxSearchPoints(numberOfChains) )

         k = 0
         IF ( ASSOCIATED(sizer % outerBoundary) )     THEN
            k = k + 1
            CALL GatherChainPoints(sizer % outerBoundary, sizer % boxSearchPoints(k))
         END IF

         IF ( ASSOCIATED(sizer % innerBoundariesList) )     &
            CALL GatherChainPointsInList(sizer % innerBoundariesList, sizer % boxSearchPoints, k)
         IF ( ASSOCIATED(sizer % interfaceBoundariesList) ) &
            CALL GatherChainPointsInList(sizer % interfaceBoundariesList, sizer % boxSearchPoints, k)

         ALLOCATE( sizer % boxSearchTrees(numberOfChains) )
         DO k = 1, numberOfChains
            IF ( sizer % boxSearchPoints(k) % count > 0 )     &
               CALL BuildChainPointTree( sizer % boxSearchTrees(k), sizer % boxSearchPoints(k) )
         END DO

      END SUBROUTINE BuildBoxSearchPoints
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE GatherChainPointsInList( list, points, k )
!
!     -----------------------------------------------------------
!     Gather the points of each curve chain in the list into
!     points(k+1), points(k+2), ... On return k is the index of
!     the last entry filled.
!     -----------------------------------------------------------
!
         IMPLICIT NONE
         CLASS(FTLinkedList), POINTER :: list
         TYPE(ChainPoints)            :: points(:)
         INTEGER                      :: k

         CLASS(FTLinkedListIterator) , POINTER :: iterator => NULL()
         CLASS(FTObject)             , POINTER :: obj      => NULL()
         CLASS(ChainedSegmentedCurve), POINTER :: chain    => NULL()

         ALLOCATE(iterator)
         CALL iterator % initWithFTLinkedListClass(list)
         CALL iterator % setToStart()
         DO WHILE (.NOT.iterator % isAtEnd())
            obj => iterator % object()
            CALL castToChainedSegmentedCurve(obj,chain)
            k = k + 1
            CALL GatherChainPoints(chain, points(k))
            CALL iterator % moveToNext()
         END DO
         CALL releaseFTLinkedListIteratorClass(iterator)

      END SUBROUTINE GatherChainPointsInList
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE ComputeCurveDistanceScales( self )
!
!     -----------------------------------------------------------
!     Save the distances between the different curves in the mesh
!     -----------------------------------------------------------
!
         IMPLICIT NONE
!
!        ---------
!        Arguments
!        ---------
!
         TYPE (MeshSizer), POINTER :: self
!
!        ---------------
!        Local variables
!        ---------------
!
         TYPE(SizerCurvePtr)        , DIMENSION(:), ALLOCATABLE :: innerCurvesArray
         CLASS(FTLinkedListIterator), POINTER                   :: iterator => NULL()
         CLASS(FTObject)            , POINTER                   :: obj => NULL()

         CLASS(ChainedSegmentedCurve), POINTER                  :: innerSegmentedCurveChain => NULL()
         TYPE(ChainPoints)                                      :: outerPoints
         TYPE(ChainPoints)          , DIMENSION(:), ALLOCATABLE :: innerPoints
         INTEGER                                                :: k, m
         INTEGER                                                :: numberOfInsideBoundaries
         LOGICAL                    , DIMENSION(:), ALLOCATABLE :: isRegion
!
!        ------------------------------------------------------
!        For convenience, save the inner boundaries in an array
!        ------------------------------------------------------
!
         numberOfInsideBoundaries = self % noOfInnerBoundaries + self % noOfInterfaceBoundaries

         IF( numberOfInsideBoundaries > 0 ) ALLOCATE( innerCurvesArray(numberOfInsideBoundaries) )

         k = 1
         IF( self % noOfInnerBoundaries > 0 )     THEN
            ALLOCATE(iterator)

            CALL iterator % initwithFTLinkedListClass(self % innerBoundariesList)
            CALL iterator % setToStart()
            DO WHILE (.NOT.iterator % isAtEnd())
               obj     => iterator % object()
               CALL castToChainedSegmentedCurve(obj,innerSegmentedCurveChain)
               innerCurvesArray(k) % curve => innerSegmentedCurveChain
               k = k + 1
               CALL iterator % moveToNext()
            END DO
            CALL releaseFTLinkedListIteratorClass(iterator)
         END IF

         IF ( self % noOfInterfaceBoundaries > 0 )     THEN
            ALLOCATE(iterator)

            CALL iterator % initwithFTLinkedListClass(self % interfaceBoundariesList)
            CALL iterator % setToStart
            DO WHILE (.NOT.iterator % isAtEnd())
               obj     => iterator % object()
               CALL castToChainedSegmentedCurve(obj,innerSegmentedCurveChain)
               innerCurvesArray(k) % curve => innerSegmentedCurveChain
               k                           = k + 1
               CALL iterator % moveToNext()
            END DO
            CALL releaseFTLinkedListIteratorClass(iterator)
         END IF
!
!        -------------------------------------------------------
!        Without an outer curve, find the distances of the inner
!        curves to the bounding box. This loop is linear in the
!        number of points so it works on the curves directly
!        -------------------------------------------------------
!
         IF ( .NOT.ASSOCIATED(self%outerBoundary) .AND. numberOfInsideBoundaries > 0 )     THEN
            CALL OuterBoxToInnerBoundaryDistances(self,innerCurvesArray,numberOfInsideBoundaries)
         END IF
!
!        ---------------------------------------------------------
!        The remaining searches are over all pairs of points. Copy
!        the points into arrays first. The scales only increase
!        (MAX), so the order in which they are updated does not
!        matter and they are copied back at the end.
!        ---------------------------------------------------------
!
         IF( ASSOCIATED(self % outerBoundary) )     CALL GatherChainPoints(self % outerBoundary, outerPoints)
         ALLOCATE( isRegion(numberOfInsideBoundaries) )
         IF( numberOfInsideBoundaries > 0 )     THEN
            ALLOCATE( innerPoints(numberOfInsideBoundaries) )
            DO k = 1, numberOfInsideBoundaries
               CALL GatherChainPoints(innerCurvesArray(k) % curve, innerPoints(k))
               isRegion(k) = innerCurvesArray(k) % curve % isRegion
            END DO
         END IF
!
!        ---------------------------------------------------------------
!        Find the distances of the outer boundary curve to all inner
!        curves. Where cracks cut the domain into parts, the outer chain
!        goes around one and an inner chain marked isRegion around each
!        of the others, with the mesh inside, like the outer one. Their
!        points that face each other do so across a crack, whose faces
!        are on both, so the distances between them are left out.
!        ---------------------------------------------------------------
!
         IF ( ASSOCIATED(self%outerBoundary) .AND. numberOfInsideBoundaries > 0 )     THEN
            DO k = 1, numberOfInsideBoundaries
               IF ( isRegion(k) )     CYCLE
               CALL OuterToInnerBoundaryDistances(outerPoints, innerPoints(k))
            END DO
         END IF
!
!        ------------------------------------
!        Do the same for the inner boundaries
!        The difference here is that facing
!        boundaries have normals that are
!        opposite to each other.
!        ------------------------------------
!
         DO k = 1, numberOfInsideBoundaries
            DO m = k+1, numberOfInsideBoundaries
               IF ( isRegion(k) .AND. isRegion(m) )     THEN
                  CYCLE
               ELSE IF ( isRegion(k) )     THEN
                  CALL OuterToInnerBoundaryDistances(innerPoints(k), innerPoints(m))
               ELSE IF ( isRegion(m) )     THEN
                  CALL OuterToInnerBoundaryDistances(innerPoints(m), innerPoints(k))
               ELSE
                  CALL InnerToInnerBoundaryDistances(innerPoints(k), innerPoints(m))
               END IF
            END DO
         END DO
!
!        ---------------------------------------------------
!        Finally, check to see if a curve is close to itself
!        ---------------------------------------------------
!
         IF(ASSOCIATED(self % outerBoundary))     THEN
            CALL CurveToCurveBoundaryDistances(outerPoints, isOuterBoundary = .TRUE., isInterface = .FALSE.)
            CALL ScatterChainInvScales(outerPoints)
         END IF

         DO k = 1, numberOfInsideBoundaries
            CALL CurveToCurveBoundaryDistances(innerPoints(k), isOuterBoundary = isRegion(k), &
                                               isInterface = k > self % noOfInnerBoundaries )
            CALL ScatterChainInvScales(innerPoints(k))
         END DO
!
!        -------
!        Cleanup
!        -------
!
         IF(ALLOCATED(innerCurvesArray)) DEALLOCATE( innerCurvesArray )

      END SUBROUTINE ComputeCurveDistanceScales
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE OuterToInnerBoundaryDistances(outer, inner)
!
!      -------------------------------------------------------------------
!      Find the distance from the outer curve to an inner curve. Curves
!      that are close and face each other should have their mesh sizes
!      adjusted to have enough between them.
!      -------------------------------------------------------------------
!
      IMPLICIT NONE
      TYPE(ChainPoints) :: outer, inner

      CALL FacingPointDistances( outer, inner, normalsAligned = .TRUE. )
      CALL FacingPointDistances( inner, outer, normalsAligned = .TRUE. )

      END SUBROUTINE OuterToInnerBoundaryDistances
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE OuterBoxToInnerBoundaryDistances(self, innerCurvesArray, numberOfInsideBoundaries)
!
!      -------------------------------------------------------------------
!      Find the distance from the outer curve to all the inner curves
!      -------------------------------------------------------------------
!
      IMPLICIT NONE
!
!     ---------
!     Arguments
!     ---------
!
      TYPE (MeshSizer)   , POINTER :: self
      INTEGER                      :: numberOfInsideBoundaries
      TYPE(SizerCurvePtr)          :: innerCurvesArray(numberOfInsideBoundaries)
!
!     ---------------
!     Local variables
!     ---------------
!
      INTEGER                                                :: j, k, l, m
      CLASS(ChainedSegmentedCurve), POINTER                  :: innerSegmentedCurveChain => NULL()
      CLASS(FRSegmentedCurve)     , POINTER                  :: innerSegment
      REAL(KIND=RP)                                          :: y(3), d, innerInvScale
      REAL(KIND=RP)                                          :: nHatInner(3), nHatOuter(3), dot
      REAL(KIND=RP)              , DIMENSION(4)              :: A = (/0.0_RP,1.0_RP,0.0_RP,1.0_RP/)
      REAL(KIND=RP)              , DIMENSION(4)              :: B = (/1.0_RP,0.0_RP,1.0_RP,0.0_RP/)
      REAL(KIND=RP)               , DIMENSION(4)             :: C
      REAL(KIND=RP), DIMENSION(3,4) :: nHatBox = &
      RESHAPE((/0.0_RP,-1.0_RP,0.0_RP,1.0_RP,0.0_RP,0.0_RP,0.0_RP,1.0_RP,0.0_RP,-1.0_RP,0.0_RP,0.0_RP/),(/3,4/))
!
!     ------------------------------------------------------
!     There are inner curves but no outer curves, just a box
!     ------------------------------------------------------
!
      C(1) = self%xMin(2)
      C(2) = self%xMax(1)
      C(3) = self%xMax(2)
      C(4) = self%xMin(1)

      DO m = 1, 4
         nHatOuter = nHatBox(:,m)
!
!        -----------------------------------
!        For each inner boundary curve chain
!        -----------------------------------
!
         DO k = 1, numberOfInsideBoundaries
            innerSegmentedCurveChain => innerCurvesArray(k) % curve
!
!           -----------------------------
!           For each segment in the chain
!           -----------------------------
!
            DO l = 1, innerSegmentedCurveChain % curveCount()
               innerSegment => innerSegmentedCurveChain % segmentedCurveAtIndex(l)
!
!              --------------------------------
!              For each point along the segment
!              --------------------------------
!
               DO j = 1, innerSegment % COUNT()
                  y             = innerSegment % positionAtIndex(j)
                  innerInvScale = innerSegment % invScaleAtIndex(j)
                  nHatInner     = innerSegment % normalAtIndex(j)

!
!                 ------------------------------------------------------------
!                 Distance from the point to side m, which is the line
!                 A*x + B*y = C. The points that face side m have normals
!                 (into the domain) aligned with the outward normal of the
!                 side, as in OuterToInnerBoundaryDistances. A point on the
!                 box is skipped: it has no size, and the mesh generator
!                 reports that the curve is too close to the box.
!                 ------------------------------------------------------------
!
                  d = ABS( A(m)*y(1) + B(m)*y(2) - C(m) )
                  IF ( d == 0.0_RP )     CYCLE
                  d = closeCurveFactor/d ! Inverse length - 3 cells
                  dot = DOT_PRODUCT(nHatInner,nHatOuter)
                  IF( dot > closeCurveNormalAlignment )     THEN
                     innerInvScale = MAX(d,innerInvScale)
                     CALL innerSegment % setCurveInvScaleForIndex(innerInvScale,j)
                  END IF
               END DO
            END DO
         END DO
      END DO

      END SUBROUTINE OuterBoxToInnerBoundaryDistances
!
!////////////////////////////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE InnerToInnerBoundaryDistances(first, second)
!
!      -------------------------------------------------------------------
!      Find the distance between two inner curves, whose facing normals
!      are opposite
!      -------------------------------------------------------------------
!
      IMPLICIT NONE
      TYPE(ChainPoints) :: first, second

      CALL FacingPointDistances( first, second, normalsAligned = .FALSE. )
      CALL FacingPointDistances( second, first, normalsAligned = .FALSE. )

      END SUBROUTINE InnerToInnerBoundaryDistances
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE FacingPointDistances( points, other, normalsAligned )
!
!      ---------------------------------------------------------------
!      Raise the inverse scale of each point of a curve to at least
!      closeCurveFactor/|x - y| for every point y of another curve that
!      faces it: their normals are aligned (normalsAligned) or opposite,
!      beyond closeCurveNormalAlignment. So each point needs only the
!      nearest such point within closeCurveFactor/(its inverse scale),
!      which nearestFacingPoint finds in a ChainPointTree of the other
!      curve.
!      ---------------------------------------------------------------
!
      IMPLICIT NONE
      TYPE(ChainPoints) :: points, other
      LOGICAL           :: normalsAligned

      TYPE(ChainPointTree) :: tree
      INTEGER              :: k
      REAL(KIND=RP)        :: sMin, invScale0, reachSquared

      IF ( points % count == 0 .OR. other % count == 0 )     RETURN
      CALL BuildChainPointTree( tree, other )

      DO k = 1, points % count
         invScale0 = points % invScale(k)
         IF ( invScale0 > 0.0_RP )     THEN
            reachSquared = ((1.0_RP + 1.0E-9_RP)*closeCurveFactor/invScale0)**2
         ELSE
            reachSquared = HUGE(1.0_RP)
         END IF
         sMin = nearestFacingPoint( tree, other, points % x(:,k), points % nHat(:,k), normalsAligned, reachSquared )
         IF ( sMin < HUGE(sMin) )     THEN
            points % invScale(k) = MAX(closeCurveFactor/SQRT(sMin), invScale0) ! Inverse length - 3 cells
         END IF
      END DO

      END SUBROUTINE FacingPointDistances
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE BuildChainPointTree( tree, points )
!
!      -------------------------------------------------------
!      Build the tree, splitting the runs of points in halves
!      down to LEAF_SIZE points
!      -------------------------------------------------------
!
      IMPLICIT NONE
      TYPE(ChainPointTree) :: tree
      TYPE(ChainPoints)    :: points
      INTEGER, PARAMETER   :: LEAF_SIZE = 16
      INTEGER              :: maxNodes, root

!
!     Halving gives leaves of more than LEAF_SIZE/2 points, so fewer than
!     2*count/LEAF_SIZE leaves and twice as many nodes
!
      maxNodes = 4*(points % count/LEAF_SIZE + 1) + 1
      ALLOCATE( tree % first(maxNodes), tree % last(maxNodes), tree % left(maxNodes), tree % right(maxNodes) )
      ALLOCATE( tree % box(4,maxNodes), tree % nMean(2,maxNodes), tree % spread(maxNodes) )
      tree % nNodes = 0
      CALL AddChainPointTreeNode( tree, points, 1, points % count, LEAF_SIZE, root )

      END SUBROUTINE BuildChainPointTree
!
!////////////////////////////////////////////////////////////////////////
!
      RECURSIVE SUBROUTINE AddChainPointTreeNode( tree, points, first, last, leafSize, node )
!
!      ------------------------------------------------------------
!      Add the node for points first:last, and its children, to the
!      tree. The spread is computed with ACOS, which is not accurate
!      near zero, so a small angle is added to it.
!      ------------------------------------------------------------
!
      IMPLICIT NONE
      TYPE(ChainPointTree)     :: tree
      TYPE(ChainPoints)        :: points
      INTEGER                  :: first, last, leafSize, node
      INTEGER                  :: m, mid
      REAL(KIND=RP)            :: nSum(2), length, angle
      REAL(KIND=RP), PARAMETER :: SPREAD_MARGIN = 1.0E-6_RP

      tree % nNodes = tree % nNodes + 1
      node          = tree % nNodes
      tree % first(node) = first
      tree % last(node)  = last
      tree % box(:,node) = [MINVAL(points % x(1,first:last)), MAXVAL(points % x(1,first:last)), &
                            MINVAL(points % x(2,first:last)), MAXVAL(points % x(2,first:last))]

      nSum   = SUM(points % nHat(1:2,first:last), DIM = 2)
      length = NORM2(nSum)
      tree % spread(node) = PI
      tree % nMean(:,node) = 0.0_RP
      IF ( length > 0.1_RP*(last - first + 1) .AND. ALL(ABS(points % nHat(3,first:last)) < 1.0E-12_RP) .AND. &
           ALL(ABS(NORM2(points % nHat(1:2,first:last), DIM = 1) - 1.0_RP) < 1.0E-9_RP) )     THEN
         tree % nMean(:,node) = nSum/length
         angle = 0.0_RP
         DO m = first, last
            angle = MAX(angle, ACOS(MAX(-1.0_RP, MIN(1.0_RP, DOT_PRODUCT(points % nHat(1:2,m), tree % nMean(:,node))))))
         END DO
         tree % spread(node) = MIN(PI, angle + SPREAD_MARGIN)
      END IF

      tree % left(node)  = 0
      tree % right(node) = 0
      IF ( last - first + 1 > leafSize )     THEN
         mid = (first + last)/2
         CALL AddChainPointTreeNode( tree, points, first, mid, leafSize, tree % left(node) )
         CALL AddChainPointTreeNode( tree, points, mid + 1, last, leafSize, tree % right(node) )
      END IF

      END SUBROUTINE AddChainPointTreeNode
!
!////////////////////////////////////////////////////////////////////////
!
      REAL(KIND=RP) FUNCTION nearestFacingPoint( tree, other, x, nHat, normalsAligned, reachSquared, &
                                                 selfIndex, isOuterBoundary, isInterface )
!
!      -----------------------------------------------------------------
!      The smallest squared distance from x to a point of other that
!      faces it (see FacingPointDistances) and is at most reachSquared
!      away; HUGE if there is none. With selfIndex, x is that point of
!      other itself, and a point faces it as in isFacingPoint, in either
!      order (see CurveToCurveBoundaryDistances). Nodes that are further
!      away than that, or whose normals cannot face nHat (when the
!      normals are unit vectors in the plane), are skipped; the margins
!      on those tests are well above rounding, so no point that counts
!      is missed. The nearer child is searched first.
!      -----------------------------------------------------------------
!
      IMPLICIT NONE
      TYPE(ChainPointTree) :: tree
      TYPE(ChainPoints)    :: other
      REAL(KIND=RP)        :: x(3), nHat(3), reachSquared
      LOGICAL              :: normalsAligned
      INTEGER, OPTIONAL    :: selfIndex
      LOGICAL, OPTIONAL    :: isOuterBoundary, isInterface

      INTEGER, PARAMETER       :: MAX_DEPTH = 128 ! Two per level of the tree, which is about log2(count/16) deep
      REAL(KIND=RP), PARAMETER :: DOT_MARGIN = 1.0E-6_RP
      INTEGER       :: stack(MAX_DEPTH), nStack, node, m, a, b
      REAL(KIND=RP) :: s, dot, limit, angle, da, db
      LOGICAL       :: faces, useCone

      useCone = ABS(nHat(3)) < 1.0E-12_RP .AND. ABS(NORM2(nHat(1:2)) - 1.0_RP) < 1.0E-9_RP
      nearestFacingPoint = HUGE(1.0_RP)
      nStack   = 1
      stack(1) = 1
      DO WHILE ( nStack > 0 )
         node   = stack(nStack)
         nStack = nStack - 1
         limit  = MIN(nearestFacingPoint, reachSquared)
         IF ( boxDistanceSquared(tree % box(:,node), x) > limit )     CYCLE
         IF ( tree % spread(node) < PI .AND. useCone )     THEN
            angle = ACOS(MAX(-1.0_RP, MIN(1.0_RP, DOT_PRODUCT(nHat(1:2), tree % nMean(:,node)))))
            IF ( normalsAligned )     THEN
               IF ( COS(MAX(0.0_RP, angle - tree % spread(node))) < closeCurveNormalAlignment - DOT_MARGIN )     CYCLE
            ELSE
               IF ( COS(MIN(PI, angle + tree % spread(node))) > -closeCurveNormalAlignment + DOT_MARGIN )     CYCLE
            END IF
         END IF

         IF ( tree % left(node) == 0 )     THEN
            DO m = tree % first(node), tree % last(node)
               IF ( PRESENT(selfIndex) )     THEN
                  IF ( m == selfIndex )     CYCLE
!                 The two faces of a crack lie on top of each other, not across a gap
                  IF ( isAcrossCrack(other, m, selfIndex) )     CYCLE
                  faces = isFacingPoint(other, m, selfIndex, isOuterBoundary, isInterface) .OR. &
                          isFacingPoint(other, selfIndex, m, isOuterBoundary, isInterface)
!                 The two sides of a sharp corner face each other, but are not a gap
                  IF ( faces )     faces = .NOT. isAcrossCorner(other, m, selfIndex)
               ELSE
                  dot = DOT_PRODUCT(other % nHat(:,m), nHat)
                  IF ( normalsAligned )     THEN
                     faces = dot > closeCurveNormalAlignment
                  ELSE
                     faces = dot < -closeCurveNormalAlignment
                  END IF
               END IF
               IF ( faces )     THEN
                  s = (x(1) - other % x(1,m))**2 + (x(2) - other % x(2,m))**2
                  IF ( s <= reachSquared )     nearestFacingPoint = MIN(s, nearestFacingPoint)
               END IF
            END DO
         ELSE
            a  = tree % left(node)
            b  = tree % right(node)
            da = boxDistanceSquared(tree % box(:,a), x)
            db = boxDistanceSquared(tree % box(:,b), x)
            IF ( da <= db )     THEN
               stack(nStack+1) = b
               stack(nStack+2) = a
            ELSE
               stack(nStack+1) = a
               stack(nStack+2) = b
            END IF
            nStack = nStack + 2
         END IF
      END DO

      END FUNCTION nearestFacingPoint
!
!////////////////////////////////////////////////////////////////////////
!
      REAL(KIND=RP) FUNCTION boxDistanceSquared( box, x )
!
!      -------------------------------------------------------------
!      Squared distance from x to the box [xMin, xMax, yMin, yMax].
!      The box corners are coordinates of points in it, so this is at
!      most the squared distance to any of them, also when rounded.
!      -------------------------------------------------------------
!
      IMPLICIT NONE
      REAL(KIND=RP) :: box(4), x(3)
      REAL(KIND=RP) :: dx, dy

      dx = MAX(box(1) - x(1), x(1) - box(2), 0.0_RP)
      dy = MAX(box(3) - x(2), x(2) - box(4), 0.0_RP)
      boxDistanceSquared = dx**2 + dy**2

      END FUNCTION boxDistanceSquared
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE ComputeInterfaceCurveScales( self )
!
!     -----------------------------------------------------------
!     Ensure that enough elements are placed across each interface
!     and inner boundary curve, as paving does along these curves
!     (InterfaceCurveSizes), so that the background grid along a
!     curve is not much coarser than the elements paved on it.
!     -----------------------------------------------------------
!
         IMPLICIT NONE
         CLASS(MeshSizer) :: self

         IF ( self % noOfInterfaceBoundaries > 0 )     CALL SetChainAreaScales( self % interfaceBoundariesList, 1.0_RP )
         IF ( self % noOfInnerBoundaries > 0 )         CALL SetChainAreaScales( self % innerBoundariesList, &
                                                                                innerBoundaryCellSizeFactor )

      END SUBROUTINE ComputeInterfaceCurveScales
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE SetChainAreaScales( list, factor )
!
!     -----------------------------------------------------------
!     Use the bounding box of each chain in the list to ensure
!     that enough elements are placed across it. The scale along
!     the chain is at most factor*(its smaller extent) divided by
!     minNumberOfElementsInsideArea. Chains around cracks are left
!     out.
!     -----------------------------------------------------------
!
         IMPLICIT NONE
!
!        ---------
!        Arguments
!        ---------
!
         CLASS(FTLinkedList), POINTER :: list
         REAL(KIND=RP)                :: factor
!
!        ---------------
!        Local variables
!        ---------------
!
         CLASS(ChainedSegmentedCurve), POINTER :: chain => NULL()
         CLASS(FRSegmentedCurve)     , POINTER :: segment => NULL()
         REAL(KIND=RP)                         :: cScale, cHeight, cWidth, cSize, invScale
         REAL(KIND=RP)                         :: segmentInvScale
         CLASS(FTLinkedListIterator) , POINTER :: iterator => NULL()
         CLASS(FTObject)             , POINTER :: obj => NULL()
         INTEGER                               :: k, j
!

         ALLOCATE(iterator)
         CALL iterator % initWithFTLinkedListClass(list)
         CALL iterator % setToStart
         DO WHILE (.NOT.iterator % isAtEnd())
            obj => iterator % object()
            CALL castToChainedSegmentedCurve(obj,chain)
!
!           ---------------------------------------------------------
!           A chain around cracks encloses no area: a straight crack
!           has no width, or none at all along an axis. Its faces are
!           sized by the curves and the distances between them
!           ---------------------------------------------------------
!
            IF ( chain % isCrack )     THEN
               CALL iterator % moveToNext()
               CYCLE
            END IF

            cHeight = Height( chain )
            cWidth  = Width ( chain )
            cSize   = MIN(cHeight,cWidth)
!
!           --------------------------------------------------------
!           Require at least minNumberOfElementsInsideCurve elements
!           --------------------------------------------------------
!
            cScale = factor*cSize/ minNumberOfElementsInsideArea
            DO k = 1, chain % curveCount()
               segment => chain % segmentedCurveAtIndex(k)
               DO j = 1, segment % COUNT()
                  segmentInvScale = segment % invScaleAtIndex(j)
                  invScale        = MAX(1.0_RP/cScale,segmentInvScale)
                  CALL segment % setCurveInvScaleForIndex(invScale,j)
               END DO
            END DO

            CALL iterator % moveToNext()
         END DO
         obj => iterator
         CALL release(obj)

      END SUBROUTINE SetChainAreaScales
!
!////////////////////////////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE CurveToCurveBoundaryDistances(points, isOuterBoundary, isInterface )
!
!      ---------------------------------------------------------------
!      Find the distance from a curve to itself. An interface curve is
!      meshed on both sides, so the distance across its inside counts
!      as well as the distance across the outside.
!
!      A pair of points i, j that face each other (isFacingPoint, in
!      either order) sets the inverse scale of both to at least
!      closeCurveFactor/|x_i - x_j|. So each point needs only the
!      nearest point that faces it within closeCurveFactor/(its inverse
!      scale), which nearestFacingPoint finds in a ChainPointTree of the
!      curve.
!      ---------------------------------------------------------------
!
      IMPLICIT NONE
!
!     ---------
!     Arguments
!     ---------
!
      TYPE(ChainPoints) :: points
      LOGICAL           :: isOuterBoundary
      LOGICAL           :: isInterface
!
!     ---------------
!     Local variables
!     ---------------
!
      TYPE(ChainPointTree)       :: tree
      INTEGER                    :: k
      REAL(KIND=RP), ALLOCATABLE :: invScale0(:)
      REAL(KIND=RP)              :: sMin, reachSquared

      IF ( points % count < 2 )     RETURN
      CALL BuildChainPointTree( tree, points )

      invScale0 = points % invScale
      DO k = 1, points % count
         IF ( invScale0(k) > 0.0_RP )     THEN
            reachSquared = ((1.0_RP + 1.0E-9_RP)*closeCurveFactor/invScale0(k))**2
         ELSE
            reachSquared = HUGE(1.0_RP)
         END IF
         sMin = nearestFacingPoint( tree, points, points % x(:,k), points % nHat(:,k), .FALSE., reachSquared, &
                                    selfIndex = k, isOuterBoundary = isOuterBoundary, isInterface = isInterface )
         IF ( sMin < HUGE(sMin) )     THEN
            points % invScale(k) = MAX(closeCurveFactor/SQRT(sMin), invScale0(k)) ! Inverse length - 3 cells
         END IF
      END DO

      END SUBROUTINE CurveToCurveBoundaryDistances
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE SetCrackMirrors( chain, points )
!
!     ---------------------------------------------------------------
!     On a chain around cracks, every piece of a crack is traversed
!     twice, once on each face (crackMirror gives the curve of the
!     other face). The point at the fraction f of the arc length of a
!     curve is at the fraction 1 - f of the curve of the other face. Save the arc length of
!     that mirror point, and two point spacings of the curve as the
!     slack for comparing arc lengths (the two faces are segmented
!     separately). Not on a crack: mirrorArc = -1. Only allocated for
!     chains around cracks.
!     ---------------------------------------------------------------
!
      IMPLICIT NONE
      CLASS(ChainedSegmentedCurve), POINTER :: chain
      TYPE(ChainPoints)                     :: points
      INTEGER      , ALLOCATABLE :: first(:), last(:)
      REAL(KIND=RP), ALLOCATABLE :: arcStart(:), arcLen(:)
      REAL(KIND=RP)              :: f
      INTEGER                    :: n, l, lm, nCurves, j

      IF ( ALLOCATED(points % mirrorArc) )    DEALLOCATE(points % mirrorArc)
      IF ( ALLOCATED(points % mirrorSlack) )  DEALLOCATE(points % mirrorSlack)
      IF ( ALLOCATED(points % junctionDist) ) DEALLOCATE(points % junctionDist)
      IF ( .NOT.chain % isCrack .OR. points % count == 0 )     RETURN
      ALLOCATE( points % mirrorArc(points % count), points % mirrorSlack(points % count) )
      points % mirrorArc   = -1.0_RP
      points % mirrorSlack = 0.0_RP
      nCurves = chain % curveCount()
      ALLOCATE( first(nCurves), last(nCurves), arcStart(nCurves), arcLen(nCurves) )
      first   = 0
      last    = 0
      DO n = 1, points % count
         l = points % segmentIndex(n)
         IF ( first(l) == 0 )     first(l) = n
         last(l) = n
      END DO
      DO l = 1, nCurves
         arcStart(l) = points % arcLength(first(l))
         arcLen(l)   = points % arcLength(last(l)) - arcStart(l)
      END DO
      DO n = 1, points % count
         l = points % segmentIndex(n)
         lm = chain % crackMirror(l)
         IF ( lm == 0 )     CYCLE ! Not on a crack, or the other face is on another chain
         IF ( arcLen(l) <= 0.0_RP )     CYCLE
         f = (points % arcLength(n) - arcStart(l))/arcLen(l)
         points % mirrorArc(n)   = arcStart(lm) + (1.0_RP - f)*arcLen(lm)
         points % mirrorSlack(n) = 2.0_RP*arcLen(l)/MAX(1, last(l) - first(l))
      END DO
!
!     ----------------------------------------------------------------
!     Where cracks meet, the chain passes the junction once between
!     each two cracks. Points near the junction on different pieces
!     are close in the network of cracks even when they are far apart
!     along the chain. Save the distance along the chain from each point
!     to the nearest pass of each junction (crackJunction: the curves
!     start there).
!     ----------------------------------------------------------------
!
      ALLOCATE( points % junctionDist(MAXVAL(chain % crackJunction), points % count) )
      points % junctionDist = HUGE(1.0_RP)
      DO l = 1, nCurves
         j = chain % crackJunction(l)
         IF ( j == 0 )     CYCLE
         DO n = 1, points % count
            points % junctionDist(j,n) = MIN(points % junctionDist(j,n), &
                                             closedArcDistance(points % arcLength(n), arcStart(l), points % totalLength))
         END DO
      END DO
      END SUBROUTINE SetCrackMirrors
!
!////////////////////////////////////////////////////////////////////////
!
      LOGICAL FUNCTION isAcrossCrack( points, i, j )
!
!     ---------------------------------------------------------------
!     Whether the points i and j of a chain around cracks are on two
!     faces of a crack rather than across a gap: one of them is near
!     the mirror point of the other (SetCrackMirrors), or both are near
!     the same junction, measured along the chain, as for the legs of a
!     corner (cornerPathRatio)
!     ---------------------------------------------------------------
!
      IMPLICIT NONE
      TYPE(ChainPoints) :: points
      INTEGER           :: i, j
      REAL(KIND=RP)     :: d, dd

      isAcrossCrack = .FALSE.
      IF ( .NOT.ALLOCATED(points % mirrorArc) )     RETURN ! Not a chain around cracks
      d = NORM2(points % x(1:2,i) - points % x(1:2,j))
!
!     Through a junction of cracks, which may also be where a crack
!     meets the outer boundary, so i or j need not be on a crack
!
      IF ( SIZE(points % junctionDist, 1) > 0 )     THEN
         dd = MINVAL(points % junctionDist(:,i) + points % junctionDist(:,j))
         IF ( dd <= cornerPathRatio*d + MAX(points % mirrorSlack(i), points % mirrorSlack(j)) )     THEN
            isAcrossCrack = .TRUE.
            RETURN
         END IF
      END IF
      IF ( points % mirrorArc(i) < 0.0_RP )     RETURN
      IF ( points % mirrorArc(j) < 0.0_RP )     RETURN
      dd = closedArcDistance(points % mirrorArc(i), points % arcLength(j), points % totalLength)
      IF ( dd <= cornerPathRatio*d + points % mirrorSlack(i) )     isAcrossCrack = .TRUE.
      dd = closedArcDistance(points % mirrorArc(j), points % arcLength(i), points % totalLength)
      IF ( dd <= cornerPathRatio*d + points % mirrorSlack(j) )     isAcrossCrack = .TRUE.
      END FUNCTION isAcrossCrack
!
!////////////////////////////////////////////////////////////////////////
!
      REAL(KIND=RP) FUNCTION closedArcDistance( a, b, total )
!
!     ------------------------------------------------------------
!     The shorter way between the arc lengths a and b along a closed
!     curve of length total
!     ------------------------------------------------------------
!
      IMPLICIT NONE
      REAL(KIND=RP) :: a, b, total
      closedArcDistance = MODULO(ABS(a - b), total)
      closedArcDistance = MIN(closedArcDistance, total - closedArcDistance)
      END FUNCTION closedArcDistance
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE SetChainCorners( points )
!
!     ---------------------------------------------------------------
!     From the positions and normals of the points of a closed curve,
!     set the arc length of each point and of the curve, and find the
!     kinks. The points where the normal turns by more than
!     ACOS(cornerKinkDot) from the point before. Used by isAcrossCorner.
!     ---------------------------------------------------------------
!
      IMPLICIT NONE
      TYPE(ChainPoints) :: points

      REAL(KIND=RP) :: arcs(points % count), sides(3,2,points % count)
      INTEGER       :: n, nPrev, nKinks

      IF ( ALLOCATED(points % arcLength) )     DEALLOCATE(points % arcLength)
      IF ( ALLOCATED(points % kinkArcLength) ) DEALLOCATE(points % kinkArcLength)
      IF ( ALLOCATED(points % kinkNormals) )   DEALLOCATE(points % kinkNormals)

      ALLOCATE( points % arcLength(points % count) )
      points % totalLength = 0.0_RP
      IF ( points % count > 0 )     THEN
         points % arcLength(1) = 0.0_RP
         DO n = 2, points % count
            points % arcLength(n) = points % arcLength(n-1) + NORM2(points % x(1:2,n) - points % x(1:2,n-1))
         END DO
         points % totalLength = points % arcLength(points % count) + &
                                NORM2(points % x(1:2,1) - points % x(1:2,points % count))
      END IF

      nKinks = 0
      IF ( points % count >= 3 )     THEN
         DO n = 1, points % count
            nPrev = MODULO(n - 2, points % count) + 1
            IF ( DOT_PRODUCT(points % nHat(:,nPrev), points % nHat(:,n)) < cornerKinkDot )     THEN
               nKinks            = nKinks + 1
               arcs(nKinks)      = points % arcLength(n)
               sides(:,1,nKinks) = points % nHat(:,nPrev)
               sides(:,2,nKinks) = points % nHat(:,n)
            END IF
         END DO
      END IF
      ALLOCATE( points % kinkArcLength(nKinks), points % kinkNormals(3,2,nKinks) )
      points % kinkArcLength = arcs(1:nKinks)
      points % kinkNormals   = sides(:,:,1:nKinks)

      END SUBROUTINE SetChainCorners
!
!////////////////////////////////////////////////////////////////////////
!
      LOGICAL FUNCTION isAcrossCorner( points, i, j )
!
!     ---------------------------------------------------------------
!     Whether points i and j of a closed curve are on the two sides of
!     a sharp corner rather than across a gap. True when the shorter way
!     along the curve between them is at most cornerPathRatio times
!     their distance, passes a kink, and i and j lie on the two sides
!     that meet at that kink. The reasons are in the comment block above
!     cornerPathRatio at the top of this module.
!     ---------------------------------------------------------------
!
      IMPLICIT NONE
      TYPE(ChainPoints) :: points
      INTEGER           :: i, j

      REAL(KIND=RP) :: lo, hi, path, distance, di1, di2, dj1, dj2
      LOGICAL       :: inside, shortPath, onKink, onSides
      INTEGER       :: k

      isAcrossCorner = .FALSE.
      IF ( .NOT. ALLOCATED(points % kinkArcLength) )     RETURN
      IF ( SIZE(points % kinkArcLength) == 0 )     RETURN

      lo       = MIN(points % arcLength(i), points % arcLength(j))
      hi       = MAX(points % arcLength(i), points % arcLength(j))
      inside   = hi - lo <= 0.5_RP*points % totalLength ! The shorter way is from lo to hi
      path     = MIN(hi - lo, points % totalLength - (hi - lo))
      distance = NORM2(points % x(1:2,i) - points % x(1:2,j))
      shortPath = path <= cornerPathRatio*distance
      IF ( .NOT. shortPath )     RETURN

      DO k = 1, SIZE(points % kinkArcLength)
         IF ( inside )     THEN
            onKink = points % kinkArcLength(k) >= lo .AND. points % kinkArcLength(k) <= hi
         ELSE
            onKink = points % kinkArcLength(k) <= lo .OR.  points % kinkArcLength(k) >= hi
         END IF
         IF ( .NOT. onKink )     CYCLE

         di1     = DOT_PRODUCT(points % nHat(:,i), points % kinkNormals(:,1,k))
         di2     = DOT_PRODUCT(points % nHat(:,i), points % kinkNormals(:,2,k))
         dj1     = DOT_PRODUCT(points % nHat(:,j), points % kinkNormals(:,1,k))
         dj2     = DOT_PRODUCT(points % nHat(:,j), points % kinkNormals(:,2,k))
         onSides = (di1 > cornerSideDot .AND. dj2 > cornerSideDot) .OR. &
                   (di2 > cornerSideDot .AND. dj1 > cornerSideDot)
         isAcrossCorner = onSides
         IF ( isAcrossCorner )     RETURN
      END DO

      END FUNCTION isAcrossCorner
!
!////////////////////////////////////////////////////////////////////////
!
      LOGICAL FUNCTION isFacingPoint( points, i, j, isOuterBoundary, isInterface )
!
!     ---------------------------------------------------------------
!     Whether point i of a curve is across from point j of the same
!     curve: their normals are nearly opposite, and i lies off the
!     tangent of j, on the side that is meshed
!     ---------------------------------------------------------------
!
      IMPLICIT NONE
      TYPE(ChainPoints) :: points
      INTEGER           :: i, j
      LOGICAL           :: isOuterBoundary, isInterface
      REAL(KIND=RP)     :: normalsDot, targetDot, vecToTarget(3)

      vecToTarget = points % x(:,i) - points % x(:,j)
      normalsDot  = DOT_PRODUCT(points % nHat(:,i), points % nHat(:,j))
      targetDot   = DOT_PRODUCT(vecToTarget, points % nHat(:,j))

      IF ( isInterface )     THEN
         isFacingPoint = normalsDot < -closeCurveNormalAlignment .AND. ABS(targetDot) > normalTangentMin
      ELSE IF ( isOuterBoundary )     THEN
         isFacingPoint = normalsDot < -closeCurveNormalAlignment .AND. targetDot < -normalTangentMin
      ELSE
         isFacingPoint = normalsDot < -closeCurveNormalAlignment .AND. targetDot > normalTangentMin
      END IF

      END FUNCTION isFacingPoint
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE GatherChainPoints( chain, points )
!
!     ---------------------------------------------------------
!     Copy the positions, normals and scales of all the points
!     of a segmented curve chain into arrays
!     ---------------------------------------------------------
!
      IMPLICIT NONE
      CLASS(ChainedSegmentedCurve), POINTER :: chain
      TYPE(ChainPoints)                     :: points

      CLASS(FRSegmentedCurve), POINTER :: segment
      INTEGER                          :: l, j, n

      n = 0
      DO l = 1, chain % curveCount()
         segment => chain % segmentedCurveAtIndex(l)
         n = n + segment % COUNT()
      END DO

      points % count = n
      ALLOCATE( points % x(3,n), points % nHat(3,n), points % invScale(n) )
      ALLOCATE( points % segmentIndex(n), points % pointIndex(n) )

      n = 0
      DO l = 1, chain % curveCount()
         segment => chain % segmentedCurveAtIndex(l)
         DO j = 1, segment % COUNT()
            n = n + 1
            points % x(:,n)          = segment % positionAtIndex(j)
            points % nHat(:,n)       = segment % normalAtIndex(j)
            points % invScale(n)     = segment % invScaleAtIndex(j)
            points % segmentIndex(n) = l
            points % pointIndex(n)   = j
         END DO
      END DO

      CALL SetChainCorners(points)
      CALL SetCrackMirrors(chain, points)

      points % chain => chain
      IF ( n > 0 )     THEN
         points % box = [MINVAL(points % x(1,:)), MAXVAL(points % x(1,:)), &
                         MINVAL(points % x(2,:)), MAXVAL(points % x(2,:))]
      ELSE
         points % box = [HUGE(1.0_RP), -HUGE(1.0_RP), HUGE(1.0_RP), -HUGE(1.0_RP)]
      END IF

      END SUBROUTINE GatherChainPoints
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE ScatterChainInvScales( points )
!
!     --------------------------------------------------
!     Copy the (updated) scales back to the curve chain
!     --------------------------------------------------
!
      IMPLICIT NONE
      TYPE(ChainPoints) :: points

      CLASS(FRSegmentedCurve), POINTER :: segment
      INTEGER                          :: n

      DO n = 1, points % count
         segment => points % chain % segmentedCurveAtIndex(points % segmentIndex(n))
         CALL segment % setCurveInvScaleForIndex(points % invScale(n), points % pointIndex(n))
      END DO

      END SUBROUTINE ScatterChainInvScales
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE sizeRatio(self, ratio, worstOffenderName)
!
!     ----------------------------------------------------------------------------
!     Goes through all the model curves and computes the ratio of the
!     background grid size to the smallest size inferred by the local
!     curvatures. The log_2(Ratio) gives the number of subdivsions that
!     would be needed (locally) to size the mesh. The routine also
!     returns the name of the curve with the smallest implied scale, so that
!     can be reported to the user, if desired.
!     ----------------------------------------------------------------------------
!
         IMPLICIT NONE
!
!        ---------
!        Arguments
!        ---------
!
         CLASS(MeshSizer) :: self
         REAL(KIND=RP)    :: ratio
         CHARACTER(LEN=*) :: worstOffenderName
!
!        ---------------
!        Local variables
!        ---------------
!
         REAL(KIND=RP) :: backgroundGridSize, cSize, tSize

         backgroundGridSize = self % baseSize
         cSize              = -TINY(cSize)
         worstOffenderName  = "none"

         IF( ASSOCIATED(self % outerBoundary) )     THEN
            tSize = self % outerBoundary % maxInverseScale()
            IF ( tSize > cSize )     THEN
               cSize             = tSize
               worstOffenderName = self % outerBoundary % curveName
            END IF
         END IF

         IF ( ASSOCIATED( self % innerBoundariesList) )     THEN
            CALL maxInvSizeForCurvesInList(list      = self % innerBoundariesList, &
                                           cSize     = cSize,                      &
                                           curveName = worstOffenderName)
         END IF

         IF ( ASSOCIATED( self % interfaceBoundariesList) )     THEN
            CALL maxInvSizeForCurvesInList(list      = self % interfaceBoundariesList, &
                                           cSize     = cSize,                      &
                                           curveName = worstOffenderName)
         END IF

         ratio = backgroundGridSize*cSize

      END SUBROUTINE sizeRatio
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE maxInvSizeForCurvesInList( list, cSize, curveName )
         IMPLICIT NONE
!
!        ---------
!        Arguments
!        ---------
!
         CLASS(FTLinkedList), POINTER :: list
         REAL(KIND=RP)                :: cSize
         CHARACTER(LEN=*)             :: curveName
!
!        ---------------
!        Local variables
!        ---------------
!
         CLASS(FTLinkedListIterator) , POINTER :: iterator => NULL()
         CLASS(FTObject)             , POINTER :: obj => NULL()
         CLASS(ChainedSegmentedCurve), POINTER :: segmentedCurveChain => NULL()
         REAL(KIND=RP)                         :: tSize

         ALLOCATE(iterator)
         CALL iterator % initWithFTLinkedListClass(list)
         CALL iterator % setToStart()

         DO WHILE (.NOT.iterator % isAtEnd())
            obj => iterator % object()
            CALL castToChainedSegmentedCurve(obj,segmentedCurveChain)
            tSize = segmentedCurveChain % maxInverseScale()
            IF ( tSize > cSize )     THEN
               cSize     = tSize
               curveName = segmentedCurveChain % curveName
            END IF

            CALL iterator % moveToNext()
         END DO
         obj => iterator
         CALL release(obj)

      END SUBROUTINE maxInvSizeForCurvesInList
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE printSizerDescription(self,iUnit)
         IMPLICIT NONE
         CLASS(MeshSizer) :: self
         INTEGER          :: iUnit

         WRITE(iUnit, *) "Number of inner boundaries = ", self % noOfInnerBoundaries
         WRITE(iUnit, *) "Number of interface boundaries = ", self % noOfInterfaceBoundaries
         WRITE(iUnit, *) "Base Size = ", self % baseSize
         WRITE(iUnit, *) "xMin = ", self % xMin
         WRITE(iUnit, *) "xMax = ", self % xMax
      END SUBROUTINE printSizerDescription
   END MODULE MeshSizerClass

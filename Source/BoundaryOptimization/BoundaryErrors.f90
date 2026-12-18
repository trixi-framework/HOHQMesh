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
! FTObjectLibrary contains code that, to the best of our knowledge, has been released as
! public domain software:
! * `b3hs_hash_key_jenkins`: originally by Rich Townsend,
! https://groups.google.com/forum/#!topic/comp.lang.fortran/RWoHZFt39ng, 2005
!
! --- End License
!
!////////////////////////////////////////////////////////////////////////
!
!      BoundaryErrors.f90
!      Created: April 21, 2026 at 1:38 PM
!      By: David Kopriva
!
!////////////////////////////////////////////////////////////////////////
!
   Module BoundaryErrorModule
   USE MeshProjectClass
   USE MultiSegmentNodalCurveClass
   USE MultiSegmentModalCurveClass
   USE LegendreAlgorithms
   IMPLICIT NONE
!
!  -------------------------------------------------------------------
!  The errors are reported by the curves of the model. A chain made
!  around cracks (isCrack) mixes pieces of the cracks and of the outer
!  boundary, so each of its segments is reported with the chain that
!  its piece was cut from (crackOwner), at the parameter along that
!  chain (crackOwnerT). The pieces of the box are not reported.
!  -------------------------------------------------------------------
!
   TYPE, PRIVATE :: SegmentGroups
      INTEGER, ALLOCATABLE :: g(:) ! Per segment: its report group, 0 if not reported
   END TYPE SegmentGroups

!  ========
   CONTAINS
!  ========
!
!////////////////////////////////////////////////////////////////////////
!
   SUBROUTINE ComputeBoundaryErrors(project)
      IMPLICIT NONE
!
!     ---------
!     Arguments
!     ---------
!
      CLASS(MeshProject), POINTER :: project
!
!     ---------------
!     Local Variables
!     ---------------
!
      TYPE(SMModel)                 , POINTER  :: model               !An alias
      CLASS(FTMutableObjectArray)   , POINTER  :: boundaryPolynomials !An alias
      CLASS(ObjectPointerWrapper)   , POINTER  :: modelChains(:)      !An alias

      CLASS(SMChainedCurve)         , POINTER  :: modelChain
      CLASS(MultiSegmentCurve)      , POINTER  :: boundaryPolynomial
      CLASS(SMCurve)                , POINTER  :: modelCurve, polyCurve
      CLASS(FTObject)               , POINTER  :: obj

      INTEGER                                  :: N, Ng, c
      INTEGER                                  :: m, j
      REAL(KIND=RP)                            :: t, dt
      REAL(KIND=RP)                            :: gTStart, gTEnd
      REAL(KIND=RP)                            :: e, eD, eL2Norm, eH1Norm, el2Max, eH1Max
      REAL(KIND=RP)                            :: xC(3), xP(3)
      REAL(KIND=RP)              , ALLOCATABLE :: nodes(:), weights(:)
      REAL(KIND=RP)                            :: arc
!
!     -------------------------------------------
!     Use Gauss quadrature to compute error norms
!     -------------------------------------------
!
      N  = project % runParams % polynomialOrder
      nG = N ! The gauss quadrature order.
      ALLOCATE(nodes(0:Ng), weights(0:Ng))
      CALL GaussLegendreNodesAndWeights( Ng, nodes, weights )
!
!     -------
!     Aliases
!     -------
!
      model               => project % model
      modelChains         => model % allChains
      boundaryPolynomials => project % boundaryPolynomialsArray
!
!     ------------------------------------
!     For each boundary curve in the model
!     ------------------------------------
!
      IF(ALLOCATED( project % L2BoundaryError)) DEALLOCATE(project % L2BoundaryError)
      IF(ALLOCATED( project % H1BoundaryError)) DEALLOCATE(project % H1BoundaryError)
      ALLOCATE(project % L2BoundaryError(model % numberOfChains()) )
      ALLOCATE(project % H1BoundaryError(model % numberOfChains()) )

      DO j = 1, model % numberOfChains()
         el2Max = -HUGE(1.0_RP)
         eH1Max = -HUGE(1.0_RP)
!
!        ------------------------------------------------------------------
!        Get the curve chain from the model, modelChain is the exact chain.
!        boundaryPolynomial is its approximation by a (PW) polynomial
!        which is saved in the boundaryPolynomialsArray of the
!        project at the same index.
!        ------------------------------------------------------------------
!
         obj => modelChains(j) % object
         CALL castToSMChainedCurve(obj, modelChain)
         obj => boundaryPolynomials % objectAtIndex(j)
         CALL castObjToMultiSegmentCurve(obj,boundaryPolynomial)
!
!        ---------------------------------------------
!        Walk through each segment in the polynomial
!        approximation to the chain, which corresponds
!        to an element edge along a boundary and
!        compute the pointwise, L2 and H1 error norms,
!        since it is convenient to do it all at once.
!        ---------------------------------------------
!
         ALLOCATE(project % L2BoundaryError(j) % array(boundaryPolynomial % nSegments) )
         ALLOCATE(project % H1BoundaryError(j) % array(boundaryPolynomial % nSegments) )

         DO c = 1, boundaryPolynomial % nSegments
!
            gTStart = boundaryPolynomial % cuts(c-1)
            gTEnd   = boundaryPolynomial % cuts(c)
            dt      = gTEnd - gTStart
!
!           -----------------------------------------------
!           Evaluate the model curve and polynomial curve
!           at the Gauss quadrature nodes. Write the errors
!           and compute the error norms at the same time.
!           -----------------------------------------------
!
            eL2Norm = 0.0_RP
            eH1Norm = 0.0_RP

            DO m = 0, Ng
               t = gTStart + dt*0.5_RP*(nodes(m) + 1.0_RP)
!
!              ------------------
!              Derivative error
!              ------------------
!
               xC      = modelChain % derivativeAt(t)
               xP      = boundaryPolynomial % derivativeAt(t)

               eD       = (xP(1)-xC(1))**2 + (xP(2)-xC(2))**2
!
!              --------------
!              Location error
!              --------------
!
               xC      = modelChain % positionAt(t)
               xP      = boundaryPolynomial % positionAt(t)
               e       = (xP(1)-xC(1))**2 + (xP(2)-xC(2))**2

               eL2Norm = eL2Norm + e*weights(m)
               eH1Norm = eH1Norm + (e + eD)*weights(m)

            END DO

            arc = segmentArcLength(boundaryPolynomial, c, nodes, weights)

            eL2Norm = SQRT(0.5_RP*dt*eL2Norm/arc)
            eH1Norm = SQRT(0.5_RP*dt*eH1Norm/arc)

            project % L2BoundaryError(j) % array(c) = eL2Norm
            project % H1BoundaryError(j) % array(c) = eH1Norm

            el2Max  = MAX(el2Max, eL2Norm)
            eH1Max  = MAX(eH1Max, eH1Norm)
         END DO

         project % L2ErrorMax(j) = el2Max
         project % H1ErrorMax(j) = eH1Max

      END DO !All boundary chains

   END SUBROUTINE ComputeBoundaryErrors
!
!////////////////////////////////////////////////////////////////////////
!
   SUBROUTINE WriteBoundaryErrors(project)
!
!  ----------------------------------------------------------------------------
!  Write the L2 and H1 errors within each segment along each boundary.
!  It writes to the path of the stats file name appended with the string
!  "_ErrorNorms" provided in the control file unless the value for the
!  stats file name is "none" or not included.
!
!  The format is:
!
!  "Number of boundary curves = " # boundary curves
!  For each boundary curve
!     Boundary name,  # Segments
!     For each segment
!        t_{start}  x_{start}  y_{start}  t_{end}  x_{end}  y_{end}  L2Error  H1Error
!     end
!  end
!
!  where
!  t_{start}           = start parametrization for the segment
!  t_{end}             = end parametrization for the segment
!  x_{start},y_{start} = physical space location of segment start
!  x_{end},y_{end}     = physical space location of segment end
!  L2Error             = L2Error of the segment
!  H1Error             = H1 Error of the segment
!
!  The format is redundant in that it duplicates the start and end points,
!  but should make it easier to read the file and draw from it.
!  ----------------------------------------------------------------------------
!
      IMPLICIT NONE
!
!     ---------
!     Arguments
!     ---------
!
      CLASS(MeshProject), POINTER :: project
!
!     ---------------
!     Local Variables
!     ---------------
!
      TYPE(SMModel)                 , POINTER  :: model               !An alias
      CLASS(FTMutableObjectArray)   , POINTER  :: boundaryPolynomials !An alias
      TYPE (ObjectPointerWrapper)   , POINTER  :: modelChains(:)      !An alias
      CLASS(FTObject)               , POINTER  :: obj
      CLASS(SMChainedCurve)         , POINTER  :: modelChain
      CLASS(MultiSegmentCurve)      , POINTER  :: boundaryPolynomial

      CHARACTER(DEFAULT_FILE_PATH_LENGTH)      :: str
      REAL(KIND=RP)                            :: gTStart, gTEnd
      REAL(KIND=RP)                            :: xs(3), xe(3)
      REAL(KIND=RP)                            :: eL2Norm, eH1Norm
      INTEGER                                  :: normUnit
      INTEGER                                  :: m, j, c, g, nGroups, nSeg, k, l
      CHARACTER(LEN=SM_CURVE_NAME_LENGTH), ALLOCATABLE :: names(:)
      TYPE(SegmentGroups)                , ALLOCATABLE :: groupOf(:)
      INTEGER                            , ALLOCATABLE :: segJ(:), segC(:)
      REAL(KIND=RP)                      , ALLOCATABLE :: key(:)
      REAL(KIND=RP)                                    :: tS, tE, kk
!
!     ----------------------------------------------------------------------
!     If stats are not requested then boundary errors are not written either
!     ----------------------------------------------------------------------
!
      str = project % runParams % statsFileName
      CALL toLower(str)
      IF ( str == "none" )     RETURN
!
!     -------
!     Aliases
!     -------
!
      model               => project % model
      modelChains         => model % allChains
      boundaryPolynomials => project % boundaryPolynomialsArray
!
!     --------------------------
!     Where to write the results
!     --------------------------
!
!
!     ---------------------------------------------------------------
!     Insert "_ErrorNorms" before the file extension, if there is one.
!     Only a "." after the last "/" starts an extension, so leading
!     "./" or "../" and dots in directory names are skipped. INDEX
!     returns 0 when the substring is not found.
!     ---------------------------------------------------------------
!
      m = INDEX(STRING = project % runParams % statsFileName, SUBSTRING = ".", BACK = .TRUE.)
      IF ( m <= INDEX(STRING = project % runParams % statsFileName, SUBSTRING = "/", BACK = .TRUE.) )     THEN
         OPEN(NEWUNIT = normUnit, FILE = TRIM(project % runParams % statsFileName) //"_ErrorNorms")
      ELSE
         str = project % runParams % statsFileName
         str = str(1:m-1) //"_ErrorNorms.txt"
         OPEN(NEWUNIT = normUnit, FILE = str)
      END IF
!
!     ----------------------------
!     Compute the results to write
!     ----------------------------
!
      CALL ComputeBoundaryErrors(project)
!
!     ----------
!     Write them
!     ----------
!
      CALL GroupBoundarySegments(project, names, nGroups, groupOf)

      WRITE(normUnit,*) "Number of boundary curves = ", nGroups
      DO g = 1, nGroups
!
!        ----------------------------------------------------------
!        The segments of the curve, ordered along it. The segments
!        on the second face of a crack follow those on the first,
!        going back.
!        ----------------------------------------------------------
!
         nSeg = 0
         DO j = 1, model % numberOfChains() ! (COUNT is overloaded by FTObjectLibrary)
            DO c = 1, SIZE(groupOf(j) % g)
               IF ( groupOf(j) % g(c) == g )     nSeg = nSeg + 1
            END DO
         END DO
         ALLOCATE( segJ(nSeg), segC(nSeg), key(nSeg) )
         nSeg = 0
         DO j = 1, model % numberOfChains()
            obj => modelChains(j) % object
            CALL castToSMChainedCurve(obj, modelChain)
            obj => boundaryPolynomials % objectAtIndex(j)
            CALL castObjToMultiSegmentCurve(obj,boundaryPolynomial)
            DO c = 1, boundaryPolynomial % nSegments
               IF ( groupOf(j) % g(c) /= g )     CYCLE
               nSeg       = nSeg + 1
               segJ(nSeg) = j
               segC(nSeg) = c
               key(nSeg)  = segmentSortKey(modelChain, boundaryPolynomial % cuts(c-1), boundaryPolynomial % cuts(c))
            END DO
         END DO
         DO k = 2, nSeg ! Insertion sort, which keeps the order of equal keys
            j  = segJ(k); c = segC(k); kk = key(k)
            l  = k - 1
            DO WHILE ( l >= 1 )
               IF ( key(l) <= kk )     EXIT
               segJ(l+1) = segJ(l); segC(l+1) = segC(l); key(l+1) = key(l)
               l = l - 1
            END DO
            segJ(l+1) = j; segC(l+1) = c; key(l+1) = kk
         END DO

         WRITE(normUnit,*) TRIM(names(g)), ",", nSeg

         DO k = 1, nSeg
            j   =  segJ(k)
            c   =  segC(k)
            obj => modelChains(j) % object
            CALL castToSMChainedCurve(obj, modelChain)
            obj => boundaryPolynomials % objectAtIndex(j)
            CALL castObjToMultiSegmentCurve(obj,boundaryPolynomial)
            gTStart = boundaryPolynomial % cuts(c-1)
            gTEnd   = boundaryPolynomial % cuts(c)
            l       = modelChain % curveNumberForLocation(0.5_RP*(gTStart + gTEnd))
            tS      = reportedT(modelChain, gTStart, l)
            tE      = reportedT(modelChain, gTEnd  , l)
            eL2Norm = project % L2BoundaryError(j) % array(c)
            eH1Norm = project % H1BoundaryError(j) % array(c)
            xs      = boundaryPolynomial % positionAt(gTStart)
            xe      = boundaryPolynomial % positionAt(gTEnd)

            WRITE(normUnit,*) tS, xs(1:2), tE, xe(1:2), eL2Norm, eH1Norm

         END DO
         DEALLOCATE( segJ, segC, key )

      END DO

      CLOSE(normUnit)

   END SUBROUTINE WriteBoundaryErrors
!
!////////////////////////////////////////////////////////////////////////
!
   SUBROUTINE WriteBoundaryErrorSummary(project, iUnit)
!
!  ------------------------------------------------------------------
!  Write the maximum L2 and H1 errors of the segments of each curve
!  ------------------------------------------------------------------
!
      IMPLICIT NONE
      CLASS(MeshProject), POINTER :: project
      INTEGER                     :: iUnit

      CHARACTER(LEN=SM_CURVE_NAME_LENGTH), ALLOCATABLE :: names(:)
      TYPE(SegmentGroups)                , ALLOCATABLE :: groupOf(:)
      REAL(KIND=RP)                      , ALLOCATABLE :: l2Max(:), h1Max(:)
      INTEGER                                          :: nGroups, j, c, g

      IF ( .NOT.ALLOCATED(project % L2BoundaryError) )     RETURN

      CALL GroupBoundarySegments(project, names, nGroups, groupOf)
      ALLOCATE( l2Max(nGroups), h1Max(nGroups) )
      l2Max = -HUGE(1.0_RP)
      h1Max = -HUGE(1.0_RP)
      DO j = 1, SIZE(groupOf)
         DO c = 1, SIZE(groupOf(j) % g)
            g = groupOf(j) % g(c)
            IF ( g == 0 )     CYCLE
            l2Max(g) = MAX(l2Max(g), project % L2BoundaryError(j) % array(c))
            h1Max(g) = MAX(h1Max(g), project % H1BoundaryError(j) % array(c))
         END DO
      END DO

      WRITE(iUnit,*) "Boundary Error Quality:"
      WRITE(iUnit,"(A32,4x,A12,A16)") "Boundary Name", "Max L2 Error", "Max H1 Error"
      DO g = 1, nGroups
         WRITE(iUnit,"(A32, 2(1PE16.8))") TRIM(names(g)), l2Max(g), h1Max(g)
      END DO
      WRITE(iUnit,*) " "

   END SUBROUTINE WriteBoundaryErrorSummary
!
!////////////////////////////////////////////////////////////////////////
!
   SUBROUTINE GroupBoundarySegments(project, names, nGroups, groupOf)
!
!  ------------------------------------------------------------------
!  Assign each segment of each chain to the curve it is reported with,
!  in the order the curves are first met
!  ------------------------------------------------------------------
!
      IMPLICIT NONE
      CLASS(MeshProject), POINTER                      :: project
      CHARACTER(LEN=SM_CURVE_NAME_LENGTH), ALLOCATABLE :: names(:)
      INTEGER                                          :: nGroups
      TYPE(SegmentGroups)                , ALLOCATABLE :: groupOf(:)

      TYPE(SMModel)              , POINTER :: model
      CLASS(FTMutableObjectArray), POINTER :: boundaryPolynomials
      CLASS(FTObject)            , POINTER :: obj
      CLASS(SMChainedCurve)      , POINTER :: modelChain
      CLASS(MultiSegmentCurve)   , POINTER :: boundaryPolynomial
      CHARACTER(LEN=SM_CURVE_NAME_LENGTH)  :: name
      INTEGER                              :: j, c, g, l, nMax

      model               => project % model
      boundaryPolynomials => project % boundaryPolynomialsArray

      nMax = 0
      DO j = 1, model % numberOfChains()
         obj => model % allChains(j) % object
         CALL castToSMChainedCurve(obj, modelChain)
         nMax = nMax + modelChain % COUNT()
      END DO
      ALLOCATE( names(nMax), groupOf(model % numberOfChains()) )
      nGroups = 0
!
!     ------------------------------------------------------------
!     The boundary curves first, in the order of the chains, then
!     the cracks, so that the order is that of the control file
!     ------------------------------------------------------------
!
      DO j = 1, model % numberOfChains()
         obj => model % allChains(j) % object
         CALL castToSMChainedCurve(obj, modelChain)
         IF ( .NOT.ALLOCATED(modelChain % crackOwner) )     THEN
            CALL FindOrAddGroup(names, nGroups, modelChain % curveName(), g)
            CYCLE
         END IF
         DO l = 1, modelChain % COUNT()
            IF ( modelChain % crackPiece(l) /= 0 )                CYCLE
            IF ( LEN_TRIM(modelChain % crackOwner(l)) == 0 )     CYCLE
            CALL FindOrAddGroup(names, nGroups, modelChain % crackOwner(l), g)
         END DO
      END DO

      DO j = 1, model % numberOfChains()
         obj => model % allChains(j) % object
         CALL castToSMChainedCurve(obj, modelChain)
         obj => boundaryPolynomials % objectAtIndex(j)
         CALL castObjToMultiSegmentCurve(obj,boundaryPolynomial)
         ALLOCATE( groupOf(j) % g(boundaryPolynomial % nSegments) )

         IF ( .NOT.ALLOCATED(modelChain % crackOwner) )     THEN
            CALL FindOrAddGroup(names, nGroups, modelChain % curveName(), g)
            groupOf(j) % g = g
            CYCLE
         END IF
         DO c = 1, boundaryPolynomial % nSegments
            l    = modelChain % curveNumberForLocation(0.5_RP*(boundaryPolynomial % cuts(c-1) + boundaryPolynomial % cuts(c)))
            name = modelChain % crackOwner(l)
            IF ( LEN_TRIM(name) == 0 )     THEN
               groupOf(j) % g(c) = 0
            ELSE
               CALL FindOrAddGroup(names, nGroups, name, groupOf(j) % g(c))
            END IF
         END DO
      END DO

   END SUBROUTINE GroupBoundarySegments
!
!////////////////////////////////////////////////////////////////////////
!
   SUBROUTINE FindOrAddGroup(names, nGroups, curveName, g)
!
!  ---------------------------------------------------------------
!  The index g of curveName in names(1:nGroups), added at the end
!  if it is not there yet
!  ---------------------------------------------------------------
!
      IMPLICIT NONE
      CHARACTER(LEN=*) :: names(:)
      INTEGER          :: nGroups
      CHARACTER(LEN=*) :: curveName
      INTEGER          :: g

      DO g = 1, nGroups
         IF ( names(g) == curveName )     RETURN
      END DO
      nGroups        = nGroups + 1
      names(nGroups) = curveName
      g              = nGroups

   END SUBROUTINE FindOrAddGroup
!
!////////////////////////////////////////////////////////////////////////
!
   REAL(KIND=RP) FUNCTION reportedT( chain, t, l )
!
!  -----------------------------------------------------------------
!  The parameter reported for the chain parameter t on its curve l:
!  along the chain the piece was cut from for a chain around cracks
!  -----------------------------------------------------------------
!
      IMPLICIT NONE
      CLASS(SMChainedCurve), POINTER :: chain
      REAL(KIND=RP)                  :: t
      INTEGER                        :: l
      REAL(KIND=RP)                  :: s

      reportedT = t
      IF ( .NOT.ALLOCATED(chain % crackOwnerT) )     RETURN
      s = t*chain % COUNT() - l + 1
      IF ( chain % swapDirection(l) )     s = 1.0_RP - s
      reportedT = chain % crackOwnerT(1,l) + s*(chain % crackOwnerT(2,l) - chain % crackOwnerT(1,l))

   END FUNCTION reportedT
!
!////////////////////////////////////////////////////////////////////////
!
   REAL(KIND=RP) FUNCTION segmentSortKey( chain, tStart, tEnd )
!
!  -------------------------------------------------------------------
!  Order of the segments of a curve: by the reported parameter, with
!  the second face of a crack (crackPiece < 0) after the first, going
!  back. The reported parameters lie in [0, 1].
!  -------------------------------------------------------------------
!
      IMPLICIT NONE
      CLASS(SMChainedCurve), POINTER :: chain
      REAL(KIND=RP)                  :: tStart, tEnd
      INTEGER                        :: l
      REAL(KIND=RP)                  :: tMid

      tMid           = 0.5_RP*(tStart + tEnd)
      l              = chain % curveNumberForLocation(tMid)
      segmentSortKey = reportedT(chain, tMid, l)
      IF ( .NOT.ALLOCATED(chain % crackPiece) )     RETURN
      IF ( chain % crackPiece(l) < 0 )     segmentSortKey = 2.0_RP - segmentSortKey

   END FUNCTION segmentSortKey

   END Module BoundaryErrorModule

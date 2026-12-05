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
!      ProgramGlobals.f90
!      Created: 2010-09-01 09:06:30 -0400
!      By: David Kopriva
!
!////////////////////////////////////////////////////////////////////////
!
      Module ProgramGlobals
         USE SMConstants
         IMPLICIT NONE
!
!        -----------------
!        Generic constants
!        -----------------
!
         INTEGER, PARAMETER :: NONE      = 0
         LOGICAL, PARAMETER :: FAIL      = .false.
         INTEGER, PARAMETER :: UNDEFINED = 0
         INTEGER, PARAMETER :: ON        = 1, OFF = 0, NOT_APPLICABLE = -1
!
!        -----------------------------
!        Constants indicating location
!        -----------------------------
!
         INTEGER, PARAMETER :: INNER    =  2 , OUTER     =  1, INTERIOR_INTERFACE =  3, SWEEP_CURVE = -1
         INTEGER, PARAMETER :: TOP      = -1,  BOTTOM    = -2, LEFT               = -3, RIGHT      = -4, OUTER_BOX = -5
         INTEGER, PARAMETER :: BBOX_TOP =  1 , BBOX_LEFT =  2, BBOX_BOTTOM        =  3, BBOX_RIGHT =  4
!
!        -----------------------------
!        Node classification constants
!        -----------------------------
!
         INTEGER, PARAMETER :: ROW_END = 1, ROW_SIDE = 2, ROW_REVERSAL = 3, CORNER_NODE = 4, ROW_CORNER = 5
!
!        ---------------------------
!        Meshing operation constants
!        ---------------------------
!
         INTEGER, PARAMETER :: REFINEMENT_3 = 3, REFINEMENT_2 = 2
         INTEGER, PARAMETER :: REMOVE_HANGING_NODES_OPERATION = 0, FLATTEN_NODE_LEVELS_OPERATION = 1
         INTEGER, PARAMETER :: INACTIVE = 0, ACTIVE = 1, REMOVE = 2
         INTEGER, PARAMETER :: SIMPLE_EXTRUSION_ALGORITHM = 0, SIMPLE_ROTATION_ALGORITHM = 1, SWEEP_ALGORITHM = 2
!
!        -------------------------
!        Mesh formatting constants
!        -------------------------
!
         INTEGER, PARAMETER :: BASIC_MESH_FORMAT = 1, BASIC_PLUS_EDGES_FORMAT = 2, ISM = 3, ISM2 = 4, ISM_MM = 5, ABAQUS = 6
!
!        ----------------------
!        Element type constants
!        ----------------------
!
         INTEGER, PARAMETER :: QUAD = 4, HEX = 8
!
!        ----------------
!        String constants
!        ----------------
!
         INTEGER         , PARAMETER :: LINE_LENGTH            = 256
         INTEGER         , PARAMETER :: STRING_CONSTANT_LENGTH = 64
         CHARACTER(LEN=3), PARAMETER :: NO_BC_STRING           = "---"
!
!        ----
!        Misc
!        ----
!
         INTEGER             :: BACKGROUND_MATERIAL_ID = 0
         INTEGER, PARAMETER  :: L2_NORM = 1, H1_NORM = 2
         INTEGER, PARAMETER  :: SUBDIVISION = 0, MARCHING = 1
!
!        -----------
!        Preferences
!        -----------
!
         INTEGER, PARAMETER :: numCurvePoints = 500

         INTEGER       :: minNumberOfElementsInsideArea = 4
         REAL(KIND=RP) :: innerBoundaryCellSizeFactor = 1.5_RP
         REAL(KIND=RP) :: curvatureFactor         = 2.0_RP
         REAL(KIND=RP) :: curveSubdivisionFactor  = 15.0_RP
         REAL(KIND=RP) :: minimizationTolerance   = 1.0E-7_RP
         REAL(KIND=RP) :: edgeLengthFactor        = 0.15_RP
         REAL(KIND=RP) :: maxParameterChange      = 0.5_RP
         REAL(KIND=RP) :: parameterDelta          = 0.2_RP
         REAL(KIND=RP) :: subdivisionRelTol       = 0.05_RP
         REAL(KIND=RP) :: directionPenalty        = 1.0E-4_RP
         REAL(KIND=RP) :: boundingBoxOverlapTol   = 1.0E-5_RP
         REAL(KIND=RP) :: straightLineTol         = 1.0E-5_RP
         INTEGER       :: maxLevelLimit           = 8       ! allow at most maxLevelLimit levels of subdivision
         INTEGER       :: numBoundarySmoothPasses = 10
         REAL(KIND=RP) :: anchorStrength          = 0.15_RP
         INTEGER       :: numUntanglePasses       = 10       ! sweeps over the inverted elements
         REAL(KIND=RP) :: maxAcceptedAngle        = 165.0_RP ! degrees, larger angles are opened up
         INTEGER       :: numShapeSweeps          = 6        ! sweeps of the shape improvement
         REAL(KIND=RP) :: minAcceptedScaledJacobian = 0.8_RP ! elements below this are improved
!
!        --------------------
!        For printing history
!        --------------------
!
         LOGICAL :: printMessage = .FALSE.
!
!        ---------------------------------------------------------------
!        Mesh plot written when meshing fails, for debugging. With -path
!        it is written to that directory, like the other output files
!        ---------------------------------------------------------------
!
         CHARACTER(LEN=DEFAULT_FILE_PATH_LENGTH) :: debugPlotFileName = "DebugPlot.tec"
!
!        ----------------------
!        For close curve sizing
!        ----------------------
!
         REAL(KIND=RP) :: closeCurveFactor          = 3.25_RP  ! Should be around 3
         REAL(KIND=RP) :: closeCurveNormalAlignment = 0.7_RP   ! Dot product near 1. This used to be 0.8
         REAL(KIND=RP) :: normalTangentMin          = 0.01_RP  ! Dot of normal and tangent should be zero. Use this instead.

         INTEGER       :: refinementType          = 2
!
!        -----------------------------------------------------
!        Paving parameters. See interface-meshing.md in the
!        Documentation for a description. All chains are paved,
!        with a fallback for a chain where paving fails.
!        pavingEnabled is a developer switch, not set from the
!        control file: without it, every chain uses its fallback
!        (the test suite uses it to test the fallbacks).
!        -----------------------------------------------------
!
         LOGICAL            :: pavingEnabled        = .TRUE.
         REAL(KIND=RP)      :: paveBandWidth        = 1.5_RP
         REAL(KIND=RP)      :: paveWedgeAngle       = 120.0_RP
         REAL(KIND=RP)      :: paveFanAngle         = 240.0_RP
         REAL(KIND=RP)      :: paveFan4Angle        = 300.0_RP ! Above it, a fan of four elements
         REAL(KIND=RP)      :: paveMaxTurn          = 30.0_RP  ! Interfaces
         REAL(KIND=RP)      :: paveBoundaryMaxTurn  = 30.0_RP  ! Outer and inner boundaries
         REAL(KIND=RP)      :: paveBoundaryMinSizeFraction = 0.6_RP ! Of the quadtree size, for the turn limit
         INTEGER            :: paveSamplesPerCurve = 0
         INTEGER, PARAMETER :: MAX_PAVED_CHAIN_ID  = 9999
         LOGICAL            :: chainWasPaved(0:MAX_PAVED_CHAIN_ID) = .FALSE.
         INTEGER            :: pavingFailure(0:MAX_PAVED_CHAIN_ID) = 0 ! Why paving failed, see PAVE_FAILED_*
         INTEGER            :: boundarySmoothingPasses = 1
!
!        -----------
!        Error Codes
!        -----------
!
         INTEGER, PARAMETER :: A_OK_ERROR_CODE                  = 0
         INTEGER, PARAMETER :: VALENCE_TOO_HIGH_ERROR_CODE      = 1
         INTEGER, PARAMETER :: CURVE_NOT_FOUND_ERROR_CODE       = 2
         INTEGER, PARAMETER :: UNASSOCIATED_POINTER_ERROR_CODE  = 3
         INTEGER, PARAMETER :: BOUNDARY_TOUCHES_BOX_ERROR_CODE  = 4
         INTEGER, PARAMETER :: BOUNDARY_LOOP_OPEN_ERROR_CODE    = 5
         INTEGER, PARAMETER :: CRACK_PAVING_ERROR_CODE          = 6

      END Module ProgramGlobals

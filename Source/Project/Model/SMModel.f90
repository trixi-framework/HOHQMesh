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
!      SMModel.f90
!      Created: August 5, 2013 2:11 PM
!      By: David Kopriva
!
!////////////////////////////////////////////////////////////////////////
!
      Module SMModelClass
      USE ProgramGlobals
      USE FTLinkedListClass
      USE FTExceptionClass
      USE SMChainedCurveClass
      USE SharedExceptionManagerModule
      USE SMParametricEquationCurveClass
      USE SMSplineCurveClass
      USE SMLineClass
      USE SMEllipticArcClass
      USE CurveSweepClass
      USE FTValueDictionaryClass
      USE ErrorTypesModule
      USE SMTopographyClass
      USE SMEquationTopographyClass
      USE SMTopographyFromFileClass
      USE ScanningModule
      IMPLICIT NONE
!
!     ---------
!     Constants
!     ---------
!
      INTEGER, PARAMETER, PRIVATE :: INNER_BOUNDARY_BLOCK     = 0, INTERFACE_BOUNDARY_BLOCK = 1
      INTEGER, PARAMETER          :: BOUNDARY_CURVE           = 0, INTERFACE_CURVE = 1
      INTEGER, PARAMETER          :: BLOCK_NAME_STRING_LENGTH = 32
      CHARACTER(LEN=16)           :: MODEL_READ_EXCEPTION     = "Model read error"

      CHARACTER(LEN=LINE_LENGTH), PARAMETER, PRIVATE  :: OUTER_BOUNDARY_BLOCK_KEY       = "OUTER_BOUNDARY"
      CHARACTER(LEN=LINE_LENGTH), PARAMETER, PRIVATE  :: INNER_BOUNDARIES_BLOCK_KEY     = "INNER_BOUNDARIES"
      CHARACTER(LEN=LINE_LENGTH), PARAMETER, PRIVATE  :: INTERFACE_BOUNDARIES_BLOCK_KEY = "INTERFACE_BOUNDARIES"
      CHARACTER(LEN=LINE_LENGTH), PARAMETER           :: TOPOGRAPHY_BLOCK_KEY           = "TOPOGRAPHY"
      CHARACTER(LEN=LINE_LENGTH), PARAMETER, PRIVATE  :: MATERIAL_NAME_KEY              = "material name"
      CHARACTER(LEN=LINE_LENGTH), PARAMETER, PRIVATE  :: PAVING_KEY                     = "paving"
      CHARACTER(LEN=LINE_LENGTH), PARAMETER           :: H1NORM_KEY                     = "H1Norm"
      CHARACTER(LEN=LINE_LENGTH), PARAMETER           :: L2NORM_KEY                     = "L2Norm"

      TYPE ObjectPointerWrapper
         CLASS(FTObject), POINTER ::  object => NULL()
      END TYPE ObjectPointerWrapper
!
!     ------------------------------------------------------------
!     The curve with a given id and the chain it is in, as found by
!     searchCurveInModelWithID. Curves that were not found are not
!     associated.
!     ------------------------------------------------------------
!
      TYPE CurveAndChain
         CLASS(SMCurve)       , POINTER :: curve => NULL()
         CLASS(SMChainedCurve), POINTER :: chain => NULL()
      END TYPE CurveAndChain
!
!     ---------------------
!     Class type definition
!     ---------------------
!
      TYPE, EXTENDS(FTObject) ::  SMModel
         INTEGER                                  :: curveCount
         INTEGER                                  :: numberOfOuterCurves
         INTEGER                                  :: numberOfInnerCurves
         INTEGER                                  :: numberOfInterfaceCurves
         CHARACTER(LEN=32)                        :: modelName
         CLASS(SMChainedCurve)      , POINTER     :: outerBoundary       => NULL()
         CLASS(SMChainedCurve)      , POINTER     :: sweepCurve          => NULL()
         CLASS(SMChainedCurve)      , POINTER     :: scaleCurve          => NULL()
         TYPE(FTLinkedList)         , POINTER     :: innerBoundaries     => NULL()
         TYPE(FTLinkedList)         , POINTER     :: interfaceBoundaries => NULL()
         TYPE(FTLinkedListIterator) , POINTER     :: innerBoundariesIterator => NULL()
         TYPE(FTLinkedListIterator) , POINTER     :: interfaceBoundariesIterator => NULL()
         TYPE(ObjectPointerWrapper) , POINTER     :: allChains(:)
         CLASS(SMTopography)        , POINTER     :: topography => NULL()
         INTEGER                    , ALLOCATABLE :: boundaryCurveMap(:) ! Tells which chain a curve is in
         INTEGER, DIMENSION(:)      , ALLOCATABLE :: curveType           ! Either a boundary or an interface
         TYPE(CurveAndChain)        , ALLOCATABLE :: curveForID(:)       ! Built on the first curveWithID
         LOGICAL                                  :: interfacePaving     ! paving = ON/OFF in INTERFACE_BOUNDARIES
         LOGICAL                                  :: outerPaving         ! paving = ON/OFF/GRADED in OUTER_BOUNDARY
         LOGICAL                                  :: innerPaving         ! paving = ON/OFF/GRADED in INNER_BOUNDARIES
         LOGICAL                                  :: outerGraded         ! paving = GRADED in OUTER_BOUNDARY
         LOGICAL                                  :: innerGraded         ! paving = GRADED in INNER_BOUNDARIES
!
!        ========
         CONTAINS
!        ========
!
         PROCEDURE :: initWithContentsOfDictionary
         FINAL     :: destructModel
         PROCEDURE :: chainWithID
         PROCEDURE :: curveWithID => curveInModelWithID
         PROCEDURE :: symmetryCurve
         PROCEDURE :: numberOfChains
      END TYPE SMModel
!
!     ========
      CONTAINS
!     ========
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE initWithContentsOfDictionary( self, modelDict )
         IMPLICIT NONE
         CLASS(SMModel)                    :: self
         CLASS(FTValueDictionary), POINTER :: modelDict

         CALL self % FTObject % init()

         self % outerBoundary               => NULL()
         self % innerBoundaries             => NULL()
         self % interfaceBoundaries         => NULL()
         self % innerBoundariesIterator     => NULL()
         self % interfaceBoundariesIterator => NULL()
         self % topography                  => NULL()
         self % allChains                   => NULL()
         self % curveCount                  =  0
         self % numberOfOuterCurves         =  0
         self % numberOfInnerCurves         =  0
         self % numberOfInterfaceCurves     =  0
         self % interfacePaving             = .TRUE.
         self % outerPaving                 = .TRUE.
         self % innerPaving                 = .TRUE.
         self % outerGraded                 = .FALSE.
         self % innerGraded                 = .FALSE.

         IF( .NOT.ASSOCIATED(modelDict)) RETURN
         CALL constructModelFromDictionary( self, modelDict )

      END SUBROUTINE initWithContentsOfDictionary
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE destructModel(self)
         IMPLICIT NONE
         TYPE(SMModel)            :: self
         CLASS(FTObject), POINTER :: obj
         INTEGER                  :: j

         IF ( ASSOCIATED(self % innerBoundariesIterator) )     THEN
            CALL releaseFTLinkedListIterator(self % innerBoundariesIterator)
         END IF

         IF ( ASSOCIATED(self % interfaceBoundariesIterator) )     THEN
            CALL releaseFTLinkedListIterator(self % interfaceBoundariesIterator)
         END IF

         IF ( ASSOCIATED(self % innerBoundaries) )     THEN
            CALL releaseFTLinkedList(self % innerBoundaries)
         END IF

         IF ( ASSOCIATED(self % interfaceBoundaries) )     THEN
            CALL releaseFTLinkedList(self % interfaceBoundaries)
         END IF

         IF ( ASSOCIATED(self % outerBoundary) )     THEN
            CALL releaseChainedCurveClass(self % outerBoundary)
         END IF

         IF ( ASSOCIATED(self % sweepCurve) )     THEN
            obj => self % sweepCurve
            CALL release(obj)
         END IF

         IF ( ASSOCIATED(self % scaleCurve) )     THEN
            obj => self % scaleCurve
            CALL release(obj)
         END IF

         IF ( ALLOCATED(self % boundaryCurveMap) )     THEN
            DEALLOCATE(self % boundaryCurveMap)
         END IF

         IF ( ALLOCATED(self % curveType) )     THEN
            DEALLOCATE(self % curveType)
         END IF

         IF ( ALLOCATED(self % curveForID) )     THEN
            DEALLOCATE(self % curveForID)
         END IF

         IF ( ASSOCIATED(self % topography) )     THEN
            obj => self % topography
            CALL release(obj)
         END IF

         IF ( ASSOCIATED(self % allChains) )     THEN
            DO j = 1, SIZE(self % allChains)
               obj => self % allChains(j) % object
               CALL release(obj)
            END DO
            DEALLOCATE( self % allChains)
         END IF

      END SUBROUTINE destructModel
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE releaseModel(self)
         IMPLICIT NONE
         TYPE (SMModel)  , POINTER :: self
         CLASS(FTObject), POINTER :: obj

         IF(.NOT. ASSOCIATED(self)) RETURN

         obj => self
         CALL releaseFTObject(self = obj)
         IF ( .NOT. ASSOCIATED(obj) )     THEN
            self => NULL()
         END IF
      END SUBROUTINE releaseModel
!@mark -
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE constructModelFromDictionary( self, modelDict )
         IMPLICIT NONE
!
!        -----------
!        Arguments
!        -----------
!
         CLASS(SMModel)                    :: self
         CLASS(FTValueDictionary), POINTER :: modelDict
!
!        ---------------
!        Local variables
!        ---------------
!
         INTEGER, EXTERNAL                 :: UnusedUnit
         CLASS(FTValueDictionary), POINTER :: outerBoundaryDict, innerBoundariesDict, sweepCurveDict
         CLASS(FTValueDictionary), POINTER :: topographyDict
         CLASS(FTValueDictionary), POINTER :: scaleCurveDict
         TYPE (FTLinkedList)     , POINTER :: innerBoundariesList
         CLASS(FTObject)         , POINTER :: obj
!
!        ----------
!        Interfaces
!        ----------
!
         LOGICAL, EXTERNAL :: ReturnOnFatalError
!
!        --------------------------------
!        Construct outer boundary, if any
!        --------------------------------
!
         IF ( modelDict % containsKey(key = OUTER_BOUNDARY_BLOCK_KEY) )     THEN

            ALLOCATE( self % outerBoundary )
            CALL self % outerBoundary % initChainWithNameAndID("Outer Boundary",1)

            obj               => modelDict % objectForKey(key = OUTER_BOUNDARY_BLOCK_KEY)
            outerBoundaryDict => valueDictionaryFromObject(obj)
            self % outerPaving = pavingSwitch( outerBoundaryDict, OUTER_BOUNDARY_BLOCK_KEY, self % outerGraded )

            CALL ConstructOuterBoundary( self, outerBoundaryDict )
            IF(ReturnOnFatalError())     RETURN
            self % numberOfOuterCurves = 1

         END IF
!
!        ----------------------------------
!        Construct inner boundaries, if any
!        ----------------------------------
!
         IF ( modelDict% containsKey(key = INNER_BOUNDARIES_BLOCK_KEY) )     THEN

            ALLOCATE( self % innerBoundaries )
            CALL self % innerBoundaries % init()

            obj                 => modelDict % objectForKey(key = INNER_BOUNDARIES_BLOCK_KEY)
            innerBoundariesDict => valueDictionaryFromObject(obj)
            self % innerPaving  =  pavingSwitch( innerBoundariesDict, INNER_BOUNDARIES_BLOCK_KEY, self % innerGraded )
            obj                 => innerBoundariesDict % objectForKey(key = "LIST")
            innerBoundariesList => linkedListFromObject(obj)

            CALL ConstructInnerBoundaries( self, INNER_BOUNDARY_BLOCK, innerBoundariesList )
            IF(ReturnOnFatalError())     RETURN

         END IF

         IF ( ASSOCIATED(self % innerBoundaries) )     THEN
            ALLOCATE(self % innerBoundariesIterator)
            CALL  self % innerBoundariesIterator % initWithFTLinkedList(self % innerboundaries)
         END IF
!
!        -----------------------------------
!        Import interface boundaries, if any
!        -----------------------------------
!
!        Paving is ON unless the INTERFACE_BOUNDARIES block switches it off.
!
         IF ( modelDict% containsKey(key = INTERFACE_BOUNDARIES_BLOCK_KEY) )     THEN
            ALLOCATE( self % interfaceBoundaries )
            CALL self % interfaceBoundaries % init()

            obj                 => modelDict % objectForKey(key = INTERFACE_BOUNDARIES_BLOCK_KEY)
            innerBoundariesDict => valueDictionaryFromObject(obj)
            self % interfacePaving = pavingSwitch( innerBoundariesDict, INTERFACE_BOUNDARIES_BLOCK_KEY )

            obj                 => innerBoundariesDict % objectForKey(key = "LIST")
            innerBoundariesList => linkedListFromObject(obj)

            CALL ConstructInnerBoundaries( self, INTERFACE_BOUNDARY_BLOCK, innerBoundariesList )
            IF(ReturnOnFatalError())     RETURN

         END IF

         IF ( ASSOCIATED(self % interfaceBoundaries) )     THEN
            ALLOCATE(self % interfaceBoundariesIterator)
            CALL  self % interfaceBoundariesIterator % initWithFTLinkedList(self % interfaceBoundaries)
         END IF
!
!        -----------------------------
!        Construct sweep curve, if any
!        -----------------------------
!
         IF ( modelDict % containsKey(key = SWEEP_CURVE_BLOCK_KEY) )     THEN

            ALLOCATE( self % sweepCurve )
            CALL self % sweepCurve % initChainWithNameAndID("Sweep curve",1)

            obj            => modelDict % objectForKey(key = SWEEP_CURVE_BLOCK_KEY)
            sweepCurveDict => valueDictionaryFromObject(obj)

            CALL AssembleChainCurve(self           = self,             &
                                    curveDict      = sweepCurveDict,   &
                                    curveChain     = self % sweepCurve,&
                                    innerOrOuter   = NOT_APPLICABLE,   &
                                    chainMustClose = .FALSE.)
            IF(ReturnOnFatalError())     RETURN

         END IF
!
!        -----------------------------
!        Construct scale curve, if any
!        -----------------------------
!
         IF ( modelDict % containsKey(key = SWEEP_SCALE_FACTOR_EQN_BLOCK_KEY) )     THEN

            ALLOCATE( self % scaleCurve )
            CALL self % scaleCurve % initChainWithNameAndID("Scale curve",1)

            obj            => modelDict % objectForKey(key = SWEEP_SCALE_FACTOR_EQN_BLOCK_KEY)
            scaleCurveDict => valueDictionaryFromObject(obj)

            CALL AssembleChainCurve(self           = self,             &
                                    curveDict      = scaleCurveDict,   &
                                    curveChain     = self % scaleCurve,&
                                    innerOrOuter   = NOT_APPLICABLE,   &
                                    chainMustClose = .FALSE.)
            IF(ReturnOnFatalError())     RETURN

         END IF
!
!        ------------------
!        Topography, if any
!        ------------------
!
         IF ( modelDict % containsKey(key = TOPOGRAPHY_BLOCK_KEY) )     THEN
            obj            => modelDict % objectForKey(key = TOPOGRAPHY_BLOCK_KEY)
            topographyDict => valueDictionaryFromObject(obj)
            CALL ConstructTopographyFromDict(self, topographyDict)
         END IF
!
!        ---------
!        Finish up
!        ---------
!
         CALL MakeCurveToChainConnections(self)
         CALL GatherAllChains(self)

      END SUBROUTINE constructModelFromDictionary
!
!////////////////////////////////////////////////////////////////////////
!
      LOGICAL FUNCTION pavingSwitch( boundaryDict, blockName, graded )
!
!        -------------------------------------------------------
!        Reads the optional paving switch of an OUTER_BOUNDARY,
!        INNER_BOUNDARIES or INTERFACE_BOUNDARIES block, which
!        must come before the first chain or curve in the block:
!
!         \begin{INNER_BOUNDARIES}
!            paving = ON, OFF or GRADED (optional, default ON)
!            \begin{CHAIN}
!            ...
!         \end{INNER_BOUNDARIES}
!
!        The switch applies to all chains of the block. GRADED
!        (paving with a graded band, see interface-meshing.md)
!        is only read when graded is present, i.e. not for
!        INTERFACE_BOUNDARIES; it returns .TRUE. with graded set.
!        -------------------------------------------------------
!
         IMPLICIT NONE
!
!        ---------
!        Arguments
!        ---------
!
         CLASS(FTValueDictionary), POINTER :: boundaryDict
         CHARACTER(LEN=*)                  :: blockName
         LOGICAL, OPTIONAL                 :: graded
!
!        ---------------
!        Local variables
!        ---------------
!
         CHARACTER(LEN=LINE_LENGTH) :: str

         pavingSwitch = .TRUE.
         IF ( PRESENT(graded) )     graded = .FALSE.
         IF ( .NOT. boundaryDict % containsKey(key = PAVING_KEY) )     RETURN

         str = boundaryDict % stringValueForKey(key             = PAVING_KEY, &
                                                requestedLength = LINE_LENGTH)
         SELECT CASE ( TRIM(ADJUSTL(str)) )
            CASE ( "ON" )
               pavingSwitch = .TRUE.
            CASE ( "OFF" )
               pavingSwitch = .FALSE.
            CASE ( "GRADED" )
               IF ( PRESENT(graded) )     THEN
                  graded = .TRUE.
               ELSE
                  CALL ThrowErrorExceptionOfType(poster = "pavingSwitch",                                         &
                                                 msg    = "paving = GRADED is not available in " //              &
                                                          TRIM(blockName) // ". Using ON.",                      &
                                                 typ    = FT_ERROR_WARNING)
               END IF
            CASE DEFAULT
               IF ( PRESENT(graded) )     THEN
                  CALL ThrowErrorExceptionOfType(poster = "pavingSwitch",                                         &
                                                 msg    = "Unknown value for paving in " // TRIM(blockName) //   &
                                                          ": " // TRIM(str) // ". Use ON, OFF or GRADED." //     &
                                                          " Using ON.",                                          &
                                                 typ    = FT_ERROR_WARNING)
               ELSE
                  CALL ThrowErrorExceptionOfType(poster = "pavingSwitch",                                         &
                                                 msg    = "Unknown value for paving in " // TRIM(blockName) //   &
                                                          ": " // TRIM(str) // ". Use ON or OFF. Using ON.",     &
                                                 typ    = FT_ERROR_WARNING)
               END IF
         END SELECT

      END FUNCTION pavingSwitch
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE ConstructOuterBoundary( self, outerBoundaryDict )
         IMPLICIT NONE
!
!        -----------
!        Arguments
!        -----------
!
         CLASS(SMModel)                    :: self
         CLASS(FTValueDictionary), POINTER :: outerBoundaryDict
!
!        ---------------
!        Local variables
!        ---------------
!
         CALL AssembleChainCurve(self           = self,                &
                                 curveDict      = outerBoundaryDict,   &
                                 curveChain     = self % outerBoundary,&
                                 innerOrOuter   = OUTER,               &
                                 chainMustClose = .TRUE.)

      END SUBROUTINE ConstructOuterBoundary
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE AssembleChainCurve( self, curveDict, curveChain, innerOrOuter, chainMustClose )
         IMPLICIT NONE
!
!        -----------
!        Arguments
!        -----------
!
         CLASS(SMModel)                    :: self
         CLASS(FTValueDictionary), POINTER :: curveDict
         CLASS(SMChainedCurve)   , POINTER :: curveChain
         INTEGER                           :: innerOrOuter
         LOGICAL                           :: chainMustClose
!
!        ---------------
!        Local variables
!        ---------------
!
         TYPE (FTLinkedList)       , POINTER     :: curveList
         CLASS(FTObject)           , POINTER     :: obj
         CLASS(FTValueDictionary)  , POINTER     :: blockDict
         TYPE(FTLinkedListIterator)              :: iterator
!
!        ---------------------------------
!        Construct the curves in the chain
!        ---------------------------------
!
         obj       => curveDict % objectForKey(key = "LIST")
         curveList => linkedListFromObject(obj)
         CALL iterator % initWithFTLinkedList(list = curveList)

         DO WHILE (.NOT. iterator % isAtEnd())
            obj       => iterator % object()
            blockDict => valueDictionaryFromObject(obj)

            CALL ConstructCurve( self, curveChain, blockDict )

            CALL iterator % moveToNext()
         END DO
!
!        ------------------
!        Finalize the chain
!        ------------------
!
         CALL curveChain % complete(innerOrOuterCurve = innerOrOuter,chainMustClose = chainMustClose)
         CALL SetChainOptimizationParameters(curveChain, curveDict)

      END SUBROUTINE AssembleChainCurve
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE ConstructInnerBoundaries( self, blockType, boundariesList )
         IMPLICIT NONE
!
!        ---------
!        Arguments
!        ---------
!
         CLASS(SMModel)               :: self
         INTEGER                      :: blockType
         TYPE (FTLinkedList), POINTER :: boundariesList
!
!        ---------------
!        Local variables
!        ---------------
!
         CLASS(FTLinkedListIterator), POINTER    :: innerBoundariesIterator, listOfCurvesIterator
         CLASS(FTValueDictionary)   , POINTER    :: chainDict, curveDict, ibDict
         CLASS(FTObject)            , POINTER    :: obj
         TYPE (FTLinkedList)        , POINTER    :: listOfCurves

         CLASS(SMChainedCurve), POINTER          :: chain => NULL()
         CHARACTER(LEN=BLOCK_NAME_STRING_LENGTH) :: chainName, ibType

         ALLOCATE(innerBoundariesIterator)
         CALL innerBoundariesIterator % initWithFTLinkedList(list = boundariesList)
         ALLOCATE(listOfCurvesIterator)
         CALL listOfCurvesIterator % init()

         CALL innerBoundariesIterator % setToStart()
         DO WHILE(.NOT. innerBoundariesIterator % isAtEnd())
!
!           ----------------------------------------------
!           Inner boundaries is a list of curves or chains
!           ----------------------------------------------
!
            obj    => innerBoundariesIterator % object()
            ibDict => valueDictionaryFromObject(obj)
            ibType = ibDict % stringValueForKey(key = "TYPE", &
                                                requestedLength = BLOCK_NAME_STRING_LENGTH)
            IF ( ibType /= "CHAIN" )     THEN ! Put the curve into a chain directly
!
!              -----------------------------------------------------------------------
!              The entry should be a single curve. Make the chain name the same as the
!              curve name
!              -----------------------------------------------------------------------
!
!
               chainName = ibDict % stringValueForKey(key = "name", &
                                                     requestedLength = BLOCK_NAME_STRING_LENGTH)
               ALLOCATE(chain)
               CALL chain % initChainWithNameAndID(chainName,0)
               CALL ConstructCurve(self, chain, ibDict )

            ELSE
               chainDict => ibDict !This is just an alias
               chainName = chainDict % stringValueForKey(key = "name", &
                                                         requestedLength = BLOCK_NAME_STRING_LENGTH)
               ALLOCATE(chain)
               CALL chain % initChainWithNameAndID(chainName,0)
!
!              -------------------------------
!              Chains contain a list of curves
!              -------------------------------
!
               obj          => chainDict % objectForKey(key = "LIST")
               listOfCurves => linkedListFromObject(obj)
               CALL listOfCurvesIterator % setLinkedList(list = listOfCurves)
               CALL listOfCurvesIterator % setToStart()

               DO WHILE( .NOT. listOfCurvesIterator % isAtEnd())
                  obj       => listOfCurvesIterator % object()
                  curveDict => valueDictionaryFromObject(obj)

                  CALL ConstructCurve(self, chain, curveDict )

                  CALL listOfCurvesIterator % moveToNext()
               END DO

            END IF

            IF ( blockType == INNER_BOUNDARY_BLOCK )     THEN
              obj => chain
              CALL self % innerBoundaries % add(obj)
            ELSE
              obj => chain
              CALL self % interfaceBoundaries % add(obj)
!
!             --------------------------------------------------------
!             Optional name of the material inside an interface curve.
!             Without it, the material is named after the chain.
!             --------------------------------------------------------
!
              IF ( ibDict % containsKey(key = MATERIAL_NAME_KEY) )     THEN
                 chain % materialName = ibDict % stringValueForKey(key             = MATERIAL_NAME_KEY, &
                                                                   requestedLength = SM_CURVE_NAME_LENGTH)
              END IF
            END IF
!
!           ------------------
!           Finalize the chain
!           ------------------
!
            CALL SetChainOptimizationParameters(chain, ibDict)
            CALL chain % complete(innerOrOuterCurve = INNER, chainMustClose = .TRUE.)
            obj => chain
            CALL release(obj)
!
!           --------------------------------------------------------
!           The chain has been created, clean up and then start over
!           --------------------------------------------------------
!
            IF ( blockType == INNER_BOUNDARY_BLOCK )     THEN
               self % numberOfInnerCurves     = self % numberOfInnerCurves + 1
            ELSE
               self % numberOfInterfaceCurves = self % numberOfInterfaceCurves + 1
            END IF

            CALL innerBoundariesIterator % moveToNext()
         END DO

         obj => innerBoundariesIterator
         CALL release(self = obj)
         obj => listOfCurvesIterator
         CALL release(self = obj)

      END SUBROUTINE ConstructInnerBoundaries
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE SetChainOptimizationParameters(curveChain, curveDict)
         USE SMScannerClass
         IMPLICIT NONE
!
!        ---------
!        Arguments
!        ---------
!
         CLASS(FTValueDictionary), POINTER :: curveDict
         CLASS(SMChainedCurve)   , POINTER :: curveChain
!
!        ---------------
!        Local Variables
!        ---------------
!
         CHARACTER(LEN=DEFAULT_CHARACTER_LENGTH) :: str
         INTEGER      , PARAMETER                :: DONT_SKIP = 0, SKIP = 1
         TYPE(FTException), POINTER              :: e
!
         curveChain % optimization = NONE
         IF ( curveDict % containsKey(CHAIN_OPTIMIZATION_KEY) )     THEN
            str = curveDict % stringValueForKey(CHAIN_OPTIMIZATION_KEY)
            SELECT CASE ( str )
               CASE( H1NORM_KEY )
                  curveChain % optimization = H1_NORM
               CASE( L2NORM_KEY )
                  curveChain % optimization = L2_NORM
               CASE DEFAULT
                  curveChain % optimization = NONE
            END SELECT
         END IF

         IF ( curveChain % optimization /= NONE )     THEN

            IF ( curveDict % containsKey(CHAIN_CONTINUITY_KEY) )     THEN
               curveChain % continuity = curveDict % integerValueForKey(CHAIN_CONTINUITY_KEY)
            ELSE
               curveChain % continuity = 0
               str = "Optimization continuity key not found in " // &
                      TRIM(curveDict % stringValueForKey("name")) // &
                      " Defaulting to 0"
               CALL ThrowErrorExceptionOfType(poster = "SetChainOptimizationParameters",&
                                              msg    = str, &
                                              typ    = FT_ERROR_WARNING)
            END IF

            IF ( curveDict % containsKey(CHAIN_TOLERANCE_KEY) )     THEN
               curveChain % tolerance = curveDict % doublePrecisionValueForKey(CHAIN_TOLERANCE_KEY)
            ELSE
               curveChain % tolerance = 1.0E-3_RP
               str = "Optimization tolerance key not found in " // &
                      TRIM(curveDict % stringValueForKey("name")) // &
                     ". Defaulting to 1.0E-3_RP."
               CALL ThrowErrorExceptionOfType(poster = "SetChainOptimizationParameters",&
                                              msg    = str, &
                                              typ    = FT_ERROR_WARNING)
            END IF

            IF ( curveDict % containsKey(CHAIN_BREAKS_KEY) )     THEN
!
!              -------------------------------------------------------------------------------
!              Chain breaks are defined by the end of the numbered curve in the chain. Breaks
!              are assumed at the end of every segment of the chain. Segments can be connected
!              by removing breaks (this is easier than specifying which segments should have
!              breaks.) For example,
!              with five curves in the chain, connecting curve 2 and curve
!              3, write
!                 connect = 2-3
!              and to connect 2 & 3 and 4 & 5,
!                 connect = 2-3, 4-5
!              where the separator is a comma. (Spaces are ignored)
!              -------------------------------------------------------------------------------
!
               IF ( curveChain % COUNT() == 1 )     THEN ! No breaks if there is only one curve
                  curveChain % breaks = [0.0_RP, 1.0_RP]
               ELSE
                  str = curveDict % stringValueForKey(CHAIN_BREAKS_KEY)
                  CALL RemoveWhitespace(str)

                  IF ( .NOT.connectFormatCheck(str) )     THEN
!
!                    --------------------------------------------------------------
!                    Ill-formed connect string. Post a warning exception and ignore
!                    --------------------------------------------------------------
!
                     ALLOCATE(e)
                     CALL e % initWarningException("Format Error in connect statement:" // TRIM(str)//". Ignoring.")
                     CALL throw(e)
                     CALL releaseFTException(e)
                     CALL SetDefaultBreaks(curveChain)
                  ELSE

                     CALL ScanForBreaks(str, curveChain % breaks, curveChain % COUNT() )

                  END IF
               END IF
            ELSE
               CALL SetDefaultBreaks(curveChain)
            END IF
         END IF

      END SUBROUTINE SetChainOptimizationParameters
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE SetDefaultBreaks(curveChain)
         IMPLICIT NONE
         CLASS(SMChainedCurve), POINTER :: curveChain
         INTEGER                        :: j

         IF ( curveChain % COUNT() == 1 )     THEN ! No breaks if there is only one curve
            curveChain % breaks = [0.0_RP, 1.0_RP]
         ELSE                                      ! Break all curves
            ALLOCATE(curveChain % breaks(0:curveChain % COUNT()))
            curveChain % breaks = [(REAL(j,RP)/REAL(curveChain % COUNT(), RP),j=0,curveChain % COUNT())]
         END IF

      END SUBROUTINE SetDefaultBreaks
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE ConstructCurve( self, chain, curveDict )
         IMPLICIT NONE
!
!        ---------
!        Arguments
!        ---------
!
         CLASS(SMModel)                    :: self
         CLASS(SMChainedCurve)   , POINTER :: chain
         CLASS(FTValueDictionary), POINTER :: curveDict
!
!        ----------
!        Interfaces
!        ----------
!
         LOGICAL, EXTERNAL :: ReturnOnFatalError
!
!        ---------------
!        Local Variables
!        ---------------
!
         CHARACTER(LEN=BLOCK_NAME_STRING_LENGTH) :: curveType

         curveType = curveDict % stringValueForKey(key = "TYPE", &
                       requestedLength = BLOCK_NAME_STRING_LENGTH)
         SELECT CASE (curveType )

            CASE("PARAMETRIC_EQUATION_CURVE")

               CALL ConstructParametricEquationCurveFromDict( self, chain, curveDict )
               IF(ReturnOnFatalError())     RETURN

            CASE("PARAMETRIC_EQUATION")

               CALL ConstructParametricEquationFromDict( self, chain, curveDict )
               IF(ReturnOnFatalError())     RETURN

            CASE ("SPLINE_CURVE" )

               CALL ImportSplineBlock( self, chain, curveDict )

            CASE ("END_POINTS_LINE" )

               CALL ImportLineEquationBlock( self, chain, curveDict )

            CASE (CIRCULAR_ARC_CONTROL_KEY)

               CALL ImportCircularArcEquationBlock(self = self, chain = chain, circularArcBlockDict = curveDict)

            CASE (ELLIPTIC_ARC_CONTROL_KEY)

               CALL ImportEllipticArcEquationBlock(self = self, chain = chain, ellipticArcBlockDict = curveDict)

            CASE DEFAULT
               CALL ThrowErrorExceptionOfType(poster = "ConstructCurve",&
                                              msg    = "Unimplemented curve type "// TRIM(curveType) // " in model", &
                                              typ    = FT_ERROR_FATAL)
               RETURN
         END SELECT

         self % curveCount = self % curveCount + 1

      END SUBROUTINE ConstructCurve
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE ConstructParametricEquationCurveFromDict( self, chain, curveDict )
         IMPLICIT NONE
!
!        ---------
!        Arguments
!        ---------
!
         CLASS(SMModel)                    :: self
         CLASS(SMChainedCurve)   , POINTER :: chain
         CLASS(FTValueDictionary), POINTER :: curveDict
!
!        ---------------
!        Local variables
!        ---------------
!
         CHARACTER(LEN=SM_CURVE_NAME_LENGTH)       :: curveName
         CHARACTER(LEN=EQUATION_STRING_LENGTH)     :: eqnX, eqnY, eqnZ
         CLASS(SMParametricEquationCurve), POINTER :: cCurve => NULL()
         CLASS(SMCurve)                  , POINTER :: curvePtr => NULL()
         CLASS(FTObject)                 , POINTER :: obj
!
!        ----------
!        Interfaces
!        ----------
!
         LOGICAL :: returnOnFatalError
!
!        ------------
!        Get the data
!        ------------
!
         IF ( curveDict % containsKey(key = "name") )     THEN
            curveName = curveDict % stringValueForKey(key = "name", &
                                                      requestedLength = SM_CURVE_NAME_LENGTH)
         ELSE
            curveName = "curve"
            CALL ThrowErrorExceptionOfType(poster = "ConstructParametricEquationCurveFromDict",&
                                           msg = "PARAMETRIC_EQUATION_CURVE has no name. Use default 'curve'", &
                                           typ = FT_ERROR_WARNING)
         END IF

         IF ( curveDict % containsKey(key = "xEqn") )     THEN
            eqnX = curveDict % stringValueForKey(key = "xEqn", &
                                                      requestedLength = DEFAULT_CHARACTER_LENGTH)
         ELSE
            CALL ThrowErrorExceptionOfType(poster = "ConstructParametricEquationCurveFromDict",&
                                           msg = "PARAMETRIC_EQUATION_CURVE has no xEqn.", &
                                           typ = FT_ERROR_FATAL)
            RETURN
         END IF

         IF ( curveDict % containsKey(key = "yEqn") )     THEN
            eqnY = curveDict % stringValueForKey(key = "yEqn", &
                                                      requestedLength = DEFAULT_CHARACTER_LENGTH)
         ELSE
            CALL ThrowErrorExceptionOfType(poster = "ConstructParametricEquationCurveFromDict",&
                                           msg = "PARAMETRIC_EQUATION_CURVE has no yEqn.", &
                                           typ = FT_ERROR_FATAL)
            RETURN
         END IF

         IF ( curveDict % containsKey(key = "zEqn") )     THEN
            eqnZ = curveDict % stringValueForKey(key = "zEqn", &
                                                      requestedLength = DEFAULT_CHARACTER_LENGTH)
         ELSE
            CALL ThrowErrorExceptionOfType(poster = "ConstructParametricEquationCurveFromDict",&
                                           msg = "PARAMETRIC_EQUATION_CURVE has no zEqn. Default is z = 0", &
                                           typ = FT_ERROR_WARNING)
            eqnZ = "z(t) = 0.0"
         END IF
!
!        ----------------
!        Create the curve
!        ----------------
!
         ALLOCATE(cCurve)
         CALL cCurve % initWithEquationsNameAndID(eqnX, eqnY, eqnZ, curveName, self % curveCount + 1)
         IF(ReturnOnFatalError())     RETURN

         curvePtr => cCurve
         CALL chain  % addCurve(curvePtr)
         obj => cCurve
         CALL release(obj)

      END SUBROUTINE ConstructParametricEquationCurveFromDict
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE ConstructParametricEquationFromDict( self, chain, curveDict )
         IMPLICIT NONE
!
!        ---------
!        Arguments
!        ---------
!
         CLASS(SMModel)                    :: self
         CLASS(SMChainedCurve)   , POINTER :: chain
         CLASS(FTValueDictionary), POINTER :: curveDict
!
!        ---------------
!        Local variables
!        ---------------
!
         CHARACTER(LEN=SM_CURVE_NAME_LENGTH)       :: curveName
         CHARACTER(LEN=EQUATION_STRING_LENGTH)     :: eqnX, eqnY, eqnZ
         CLASS(SMParametricEquationCurve), POINTER :: cCurve => NULL()
         CLASS(SMCurve)                  , POINTER :: curvePtr => NULL()
         CLASS(FTObject)                 , POINTER :: obj
!
!        ----------
!        Interfaces
!        ----------
!
         LOGICAL :: returnOnFatalError
!
!        ------------
!        Get the data
!        ------------
!
         IF ( curveDict % containsKey(key = "eqn") )     THEN
            eqnX = curveDict % stringValueForKey(key = "eqn", &
                                                      requestedLength = DEFAULT_CHARACTER_LENGTH)
         ELSE
            CALL ThrowErrorExceptionOfType(poster = "ConstructParametricEquationFromDict",&
                                           msg = "PARAMETRIC_EQUATION has no eqn key.", &
                                           typ = FT_ERROR_FATAL)
            RETURN
         END IF
!
!        ------------------------------------------------------------------
!        For just a parametric equation, the other equations are irrelevant
!        ------------------------------------------------------------------
!
         eqnY = "y(t) = 0.0"
         eqnZ = "z(t) = 0.0"
!
!        ----------------
!        Create the curve
!        ----------------
!
         ALLOCATE(cCurve)
         CALL cCurve % initWithEquationsNameAndID(eqnX, eqnY, eqnZ, curveName, self % curveCount + 1)
         IF(ReturnOnFatalError())     RETURN

         curvePtr => cCurve
         CALL chain  % addCurve(curvePtr)
         obj => cCurve
         CALL release(obj)

      END SUBROUTINE ConstructParametricEquationFromDict
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE ConstructTopographyFromDict(self, dict)
         IMPLICIT NONE
!
!        -----------
!        Arguments
!        -----------
!
         CLASS(SMModel)                            :: self
         CLASS(FTValueDictionary), POINTER         :: dict
!
!        ---------------
!        Local variables
!        ---------------
!
         CHARACTER(LEN = EQUATION_STRING_LENGTH)   :: eqn
         CLASS(SMEquationTopography), POINTER      :: topog
         CHARACTER(LEN = DEFAULT_FILE_PATH_LENGTH) :: topog_file
         CLASS(SMTopographyFromFile), POINTER      :: topog_data
         LOGICAL                                   :: sizingIsON
         CHARACTER(LEN=3)                          :: sizing
!
!        ----------
!        Interfaces
!        ----------
!
         LOGICAL :: returnOnFatalError
!
!        --------------------------------------
!        Detect the type of topology definition
!        --------------------------------------
!
         IF ( dict % containsKey(TOPOGRAPHY_EQUATION_KEY) )     THEN
            IF ( .NOT.dict % containsKey(key = TOPOGRAPHY_EQUATION_KEY) )     THEN
               CALL ThrowErrorExceptionOfType(poster = "ConstructTopographyFromDict",&
                                              msg = "TOPOGRAPHY has no eqn key.", &
                                              typ = FT_ERROR_FATAL)
               RETURN
            END IF

            eqn = dict % stringValueForKey(key             = TOPOGRAPHY_EQUATION_KEY, &
                                           requestedLength = EQUATION_STRING_LENGTH)
            ALLOCATE(topog)
            CALL topog % initWithEquation(zEqn = eqn)
            IF(ReturnOnFatalError())     RETURN
            self % topography => topog

         ELSEIF ( dict % containsKey(TOPOGRAPHY_FROM_FILE_KEY) )     THEN

            topog_file = dict % stringValueForKey(key             = TOPOGRAPHY_FROM_FILE_KEY, &
                                                  requestedLength = DEFAULT_FILE_PATH_LENGTH)
            sizingIsON = .FALSE.
            IF ( dict % containsKey(key = SIZING_KEY) )     THEN
               sizing = dict % stringValueForKey(key = SIZING_KEY, requestedLength = 3)
               IF ( sizing == "ON " )     THEN
                  sizingIsON = .TRUE.
               END IF
            END IF

            ALLOCATE(topog_data)
            CALL topog_data % initWithDataFile(topog_file, sizingIsON)
            IF(ReturnOnFatalError())     THEN
               DEALLOCATE(topog_data) ! Not retained by anything yet
               RETURN
            END IF
            self % topography => topog_data

         ELSE !TODO TOPOGRAPHY: ADD TEST AND CONSTRUCTION OF ALTERNATE TOPOGRAPHIES HERE
            PRINT *, "Unknown topography definition. Ignoring."
         END IF

      END SUBROUTINE ConstructTopographyFromDict
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE ImportSplineBlock( self, chain, splineDict )
         USE ValueSettingModule
         USE FTDataClass
         USE EncoderModule
         IMPLICIT NONE
!
!        ---------
!        Arguments
!        ---------
!
         CLASS(SMModel)                    :: self
         CLASS(FTValueDictionary), POINTER :: splineDict
         CLASS(SMChainedCurve)   , POINTER :: chain
!
!        ----------
!        Interfaces
!        ----------
!
         LOGICAL, EXTERNAL :: ReturnOnFatalError
!
!        ---------------
!        Local variables
!        ---------------
!
         CLASS(FTObject) , POINTER                  :: obj
         CLASS(FTData)   , POINTER                  :: splineData
         CHARACTER(LEN=DEFAULT_CHARACTER_LENGTH)    :: curveName
         CHARACTER(LEN=DEFAULT_FILE_PATH_LENGTH)    :: curveFile
         CHARACTER(LEN=1), POINTER                  :: encodedData(:)
         REAL(KIND=RP), ALLOCATABLE                 :: decodedArray(:,:)
         CLASS(SMSplineCurve)             , POINTER :: cCurve      => NULL()
         CLASS(SMCurve)                   , POINTER :: curvePtr    => NULL()
         INTEGER                                    :: numKnots

         LOGICAL :: curveFileFound
!
!        ------------
!        Get the data
!        ------------
!
         curveName = "spline"
         CALL SetStringValueFromDictionary(valueToSet = curveName,                 &
                                           sourceDict = splineDict,                &
                                           key = "name",                           &
                                           errorLevel = FT_ERROR_WARNING,          &
                                           message = "spline block has no name. Using default name spline", &
                                           poster = "ImportSplineBlock")

         IF( splineDict % containsKey(SPLINE_FILE_KEY) )THEN

            curveFile = splineDict % stringValueforKey( key = SPLINE_FILE_KEY, &
                                                        requestedLength = DEFAULT_FILE_PATH_LENGTH )

            INQUIRE( FILE=TRIM(curveFile), EXIST=curveFileFound )

            IF(.NOT. curveFileFound)     THEN
               CALL ThrowErrorExceptionOfType(poster = "ImportSplineBlock", &
                                              msg    = "Spline curve file not found",&
                                              typ    = FT_ERROR_FATAL)
               RETURN
            END IF

            ALLOCATE(cCurve)
            CALL cCurve % initWithDataFile( TRIM(curveFile), curveName, self % curveCount + 1 )
            IF(ReturnOnFatalError())     THEN
               DEALLOCATE(cCurve) ! Not retained by anything yet
               RETURN
            END IF

            curvePtr => cCurve
            CALL chain  % addCurve(curvePtr)
            obj => cCurve
            CALL release(obj)

!
         ELSE

            CALL SetIntegerValueFromDictionary(valueToSet = numKnots,             &
                                               sourceDict = splineDict,           &
                                               key = "nKnots",                    &
                                               errorLevel = FT_ERROR_FATAL,       &
                                               message = "nKnots keyword not found in spline definition", &
                                               poster = "ImportSplineBlock")
            IF(ReturnOnFatalError()) RETURN
!
!           ---------------------
!           Get the spline points
!           ---------------------
!
!           Without a SPLINE_DATA block there is no "data" object
!
            obj         => splineDict % objectForKey(key = "data")
            encodedData => NULL()
            IF ( ASSOCIATED(obj) )     THEN
               splineData  => dataFromObject(obj)
               encodedData => splineData % storedData()
            END IF

            IF(.NOT. ASSOCIATED(encodedData))     THEN
               CALL ThrowErrorExceptionOfType(poster = "ImportSplineBlock", &
                                              msg    = "Spline does not appear to contain any data",&
                                              typ    = FT_ERROR_FATAL)
               RETURN
            END IF

            CALL DECODE(enc = encodedData, N = 4, M = numKnots, arrayOut = decodedArray)
!
!           ----------------
!           Create the curve
!           ----------------
!
            ALLOCATE(cCurve)
            CALL cCurve % initWithPointsNameAndID(decodedArray(1,:), decodedArray(2,:), &
                                                  decodedArray(3,:), decodedArray(4,:), &
                                                  curveName, self % curveCount + 1 )
            IF(ReturnOnFatalError())     THEN
               DEALLOCATE(cCurve) ! Not retained by anything yet
               RETURN
            END IF
            curvePtr => cCurve
            CALL chain  % addCurve(curvePtr)
            obj => cCurve
            CALL release(obj)

         ENDIF

      END SUBROUTINE ImportSplineBlock
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE ImportLineEquationBlock( self, chain, lineBlockDict)
         IMPLICIT NONE
!
!        ---------
!        Arguments
!        ---------
!
         CLASS(SMModel)                    :: self
         CLASS(SMChainedCurve)   , POINTER :: chain
         CLASS(FTValueDictionary), POINTER :: lineBlockDict
!
!        ---------------
!        Local variables
!        ---------------
!
         CHARACTER(LEN=LINE_LENGTH)            :: inputLine = " "
         CHARACTER(LEN=SM_CURVE_NAME_LENGTH)   :: curveName
         REAL(KIND=RP), DIMENSION(3)           :: xStart, xEnd
         CLASS(SMLine)          , POINTER      :: cCurve => NULL()
         CLASS(SMCurve)         , POINTER      :: curvePtr => NULL()
         CLASS(FTObject)        , POINTER      :: obj
!
!        ------------------------------------------------
         INTERFACE
            FUNCTION GetRealArray( inputLine ) RESULT(x)
               USE SMConstants
               IMPLICIT NONE
               REAL(KIND=RP), DIMENSION(3) :: x
               CHARACTER ( LEN = * ) :: inputLine
            END FUNCTION GetRealArray
         END INTERFACE
!        ________________________________________________
!
!        ------------
!        Get the data
!        ------------
!
         IF( lineBlockDict % containsKey(key = 'name') )     THEN
            curveName = lineBlockDict % stringValueForKey(key             = "name", &
                                                          requestedLength = SM_CURVE_NAME_LENGTH)
         ELSE
            curveName = "line"
            CALL ThrowErrorExceptionOfType(poster = "ImportLineEquationBlock",&
                                           msg = "No name found in line curve definition. Using 'line' as default", &
                                           typ = FT_ERROR_WARNING)

         END IF

         IF( lineBlockDict % containsKey(key = 'xStart') )     THEN
            inputLine = lineBlockDict % stringValueForKey(key             = "xStart", &
                                                          requestedLength = LINE_LENGTH)
            xStart = GetRealArray(inputLine)
         ELSE
            CALL ThrowErrorExceptionOfType(poster = "ImportLineEquationBlock",&
                                           msg = "No xStart in line curve definition.", &
                                           typ = FT_ERROR_FATAL)
            RETURN
         END IF

         IF( lineBlockDict % containsKey(key = 'xEnd') )     THEN
            inputLine = lineBlockDict % stringValueForKey(key             = "xEnd", &
                                                          requestedLength = LINE_LENGTH)
            xEnd = GetRealArray(inputLine)
         ELSE
            CALL ThrowErrorExceptionOfType(poster = "ImportLineEquationBlock",&
                                           msg = "No xEnd in line curve definition.", &
                                           typ = FT_ERROR_FATAL)
            RETURN
         END IF
!
!        ----------------
!        Create the curve
!        ----------------
!
         ALLOCATE(cCurve)
         CALL cCurve % initWithStartEndNameAndID( xStart, xEnd, curveName, self % curveCount + 1 )
         !SMLine does not throw exceptions on init

         curvePtr => cCurve
         CALL chain  % addCurve(curvePtr)
         obj => cCurve
         CALL release(obj)

      END SUBROUTINE ImportLineEquationBlock
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE ImportCircularArcEquationBlock( self, chain, circularArcBlockDict )
         IMPLICIT NONE
!
!        ---------
!        Arguments
!        ---------
!
         CLASS(SMModel)                    :: self
         CLASS(SMChainedCurve)   , POINTER :: chain
         CLASS(FTValueDictionary), POINTER :: circularArcBlockDict
!
!        ---------------
!        Local variables
!        ---------------
!
         CHARACTER(LEN=LINE_LENGTH)            :: inputLine = " "
         CHARACTER(LEN=SM_CURVE_NAME_LENGTH)   :: curveName
         CHARACTER(LEN=LINE_LENGTH)            :: units
         REAL(KIND=RP), DIMENSION(3)           :: center
         REAL(KIND=RP)                         :: radius, startAngle, endAngle
         CLASS(SMEllipticArc)   , POINTER      :: cCurve => NULL()
         CLASS(SMCurve)         , POINTER      :: curvePtr => NULL()
         CLASS(FTObject)        , POINTER      :: obj
!
!        ------------------------------------------------
         INTERFACE
            FUNCTION GetRealArray( inputLine ) RESULT(x)
               USE SMConstants
               IMPLICIT NONE
               REAL(KIND=RP), DIMENSION(3) :: x
               CHARACTER ( LEN = * ) :: inputLine
            END FUNCTION GetRealArray
         END INTERFACE
!        ________________________________________________
!
         REAL(KIND=RP), EXTERNAL :: getRealValue
!
!        ------------
!        Get the data
!        ------------
!
         IF( circularArcBlockDict % containsKey(key = 'name') )     THEN
            curveName = circularArcBlockDict % stringValueForKey(key             = "name", &
                                                          requestedLength = SM_CURVE_NAME_LENGTH)
         ELSE
            curveName = "circularArc"
            CALL ThrowErrorExceptionOfType(poster = "ImportCircularArcEquationBlock",&
                                           msg = "No name found in circular arc curve definition. Using 'circularArc' as default", &
                                           typ = FT_ERROR_WARNING)

         END IF
!
!        -----------
!        Start Angle
!        -----------
!
         IF( circularArcBlockDict % containsKey(key = CIRCULAR_ARC_START_ANGLE_KEY) )     THEN
            inputLine = circularArcBlockDict % stringValueForKey(key              = CIRCULAR_ARC_START_ANGLE_KEY, &
                                                          requestedLength = LINE_LENGTH)
            startAngle = getRealValue(inputLine)
         ELSE
            CALL ThrowErrorExceptionOfType(poster = "ImportCircularArcEquationBlock",&
                                           msg    = "No start angle in circular arc curve definition.", &
                                           typ    = FT_ERROR_FATAL)
            RETURN
         END IF
!
!        ---------
!        End Angle
!        ---------
!
         IF( circularArcBlockDict % containsKey(key = CIRCULAR_ARC_END_ANGLE_KEY) )     THEN
            inputLine = circularArcBlockDict % stringValueForKey(key              = CIRCULAR_ARC_END_ANGLE_KEY, &
                                                          requestedLength = LINE_LENGTH)
            endAngle = getRealValue(inputLine)
         ELSE
            CALL ThrowErrorExceptionOfType(poster = "ImportCircularArcEquationBlock",&
                                           msg    = "No end angle in circular arc curve definition.", &
                                           typ    = FT_ERROR_FATAL)
            RETURN
         END IF
!
!        -----------
!        Angle Units
!        -----------
!
         units = "radians"
         IF( circularArcBlockDict % containsKey(key = CIRCULAR_ARC_UNITS_KEY) )     THEN
            units = circularArcBlockDict % stringValueForKey(key              = CIRCULAR_ARC_UNITS_KEY, &
                                                          requestedLength = LINE_LENGTH)
         END IF
!
!        ------
!        Radius
!        ------
!
         IF( circularArcBlockDict % containsKey(key = CIRCULAR_ARC_RADIUS_KEY) )     THEN
            inputLine = circularArcBlockDict % stringValueForKey(key              = CIRCULAR_ARC_RADIUS_KEY, &
                                                          requestedLength = LINE_LENGTH)
            radius = getRealValue(inputLine)
         ELSE
            CALL ThrowErrorExceptionOfType(poster = "ImportCircularArcEquationBlock",&
                                           msg    = "No radius in circular arc curve definition.", &
                                           typ    = FT_ERROR_FATAL)
            RETURN
         END IF
!
!        ------
!        Center
!        ------
!
         IF( circularArcBlockDict % containsKey(key = CIRCULAR_ARC_CENTER_KEY) )     THEN
            inputLine = circularArcBlockDict % stringValueForKey(key              = CIRCULAR_ARC_CENTER_KEY, &
                                                          requestedLength = LINE_LENGTH)
            center = GetRealArray(inputLine)
         ELSE
            CALL ThrowErrorExceptionOfType(poster = "ImportCircularArcEquationBlock",&
                                           msg    = "No center in circular arc curve definition.", &
                                           typ    = FT_ERROR_FATAL)
            RETURN
         END IF
!
!        ----------------
!        Create the curve
!        ----------------
!
         IF ( units == "degrees" )     THEN
            startAngle = startAngle*DEGREES_TO_RADIANS
            endAngle   = endAngle  *DEGREES_TO_RADIANS
         END IF

         ALLOCATE(cCurve)
         CALL cCurve % initWithParametersNameAndID(center     = center,        &
                                                   radius     = radius,        &
                                                   startAngle = startAngle,    &
                                                   endAngle   = endAngle,      &
                                                   cName      = curveName,     &
                                                   id = self % curveCount + 1)

         !SMCircularArc does not throw exceptions on init

         curvePtr => cCurve
         CALL chain  % addCurve(curvePtr)
         obj => cCurve
         CALL release(obj)

      END SUBROUTINE ImportCircularArcEquationBlock
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE ImportEllipticArcEquationBlock( self, chain, ellipticArcBlockDict )
         IMPLICIT NONE
!
!        ---------
!        Arguments
!        ---------
!
         CLASS(SMModel)                    :: self
         CLASS(SMChainedCurve)   , POINTER :: chain
         CLASS(FTValueDictionary), POINTER :: ellipticArcBlockDict
!
!        ---------------
!        Local variables
!        ---------------
!
         CHARACTER(LEN=LINE_LENGTH)            :: inputLine = " "
         CHARACTER(LEN=SM_CURVE_NAME_LENGTH)   :: curveName
         CHARACTER(LEN=LINE_LENGTH)            :: units
         REAL(KIND=RP), DIMENSION(3)           :: center
         REAL(KIND=RP)                         :: xRadius, yRadius, startAngle, endAngle, rotation
         CLASS(SMEllipticArc)   , POINTER      :: cCurve => NULL()
         CLASS(SMCurve)         , POINTER      :: curvePtr => NULL()
         CLASS(FTObject)        , POINTER      :: obj
!
!        ------------------------------------------------
         INTERFACE
            FUNCTION GetRealArray( inputLine ) RESULT(x)
               USE SMConstants
               IMPLICIT NONE
               REAL(KIND=RP), DIMENSION(3) :: x
               CHARACTER ( LEN = * ) :: inputLine
            END FUNCTION GetRealArray
         END INTERFACE
!        ________________________________________________
!
         REAL(KIND=RP), EXTERNAL :: getRealValue
!
!        ------------
!        Get the data
!        ------------
!
         IF( ellipticArcBlockDict % containsKey(key = 'name') )     THEN
            curveName = ellipticArcBlockDict % stringValueForKey(key             = "name", &
                                                          requestedLength = SM_CURVE_NAME_LENGTH)
         ELSE
            curveName = "ellipticArc"
            CALL ThrowErrorExceptionOfType(poster = "ImportEllipticArcEquationBlock",&
                                           msg = "No name found in elliptic arc curve definition. Using 'ellipticArc' as default", &
                                           typ = FT_ERROR_WARNING)

         END IF
!
!        -----------
!        Start Angle
!        -----------
!
         IF( ellipticArcBlockDict % containsKey(key = ELLIPTIC_ARC_START_ANGLE_KEY) )     THEN
            inputLine = ellipticArcBlockDict % stringValueForKey(key              = ELLIPTIC_ARC_START_ANGLE_KEY, &
                                                          requestedLength = LINE_LENGTH)
            startAngle = getRealValue(inputLine)
         ELSE
            CALL ThrowErrorExceptionOfType(poster = "ImportEllipticArcEquationBlock",&
                                           msg    = "No start angle in elliptic arc curve definition.", &
                                           typ    = FT_ERROR_FATAL)
            RETURN
         END IF
!
!        ---------
!        End Angle
!        ---------
!
         IF( ellipticArcBlockDict % containsKey(key = ELLIPTIC_ARC_END_ANGLE_KEY) )     THEN
            inputLine = ellipticArcBlockDict % stringValueForKey(key              = ELLIPTIC_ARC_END_ANGLE_KEY, &
                                                          requestedLength = LINE_LENGTH)
            endAngle = getRealValue(inputLine)
         ELSE
            CALL ThrowErrorExceptionOfType(poster = "ImportEllipticArcEquationBlock",&
                                           msg    = "No end angle in elliptic arc curve definition.", &
                                           typ    = FT_ERROR_FATAL)
            RETURN
         END IF
!
!        -----------
!        Angle Units
!        -----------
!
         units = "radians"
         IF( ellipticArcBlockDict % containsKey(key = ELLIPTIC_ARC_UNITS_KEY) )     THEN
            units = ellipticArcBlockDict % stringValueForKey(key              = ELLIPTIC_ARC_UNITS_KEY, &
                                                          requestedLength = LINE_LENGTH)
         END IF
!
!        -------
!        xRadius
!        -------
!
         IF( ellipticArcBlockDict % containsKey(key = ELLIPTIC_ARC_X_RADIUS_KEY) )     THEN
            inputLine = ellipticArcBlockDict % stringValueForKey(key              = ELLIPTIC_ARC_X_RADIUS_KEY, &
                                                          requestedLength = LINE_LENGTH)
            xRadius = getRealValue(inputLine)
         ELSE
            CALL ThrowErrorExceptionOfType(poster = "ImportEllipticArcEquationBlock",&
                                           msg    = "No xRadius in elliptic arc curve definition.", &
                                           typ    = FT_ERROR_FATAL)
            RETURN
         END IF
!
!        -------
!        yRadius
!        -------
!
         IF( ellipticArcBlockDict % containsKey(key = ELLIPTIC_ARC_Y_RADIUS_KEY) )     THEN
            inputLine = ellipticArcBlockDict % stringValueForKey(key              = ELLIPTIC_ARC_Y_RADIUS_KEY, &
                                                          requestedLength = LINE_LENGTH)
            yRadius = getRealValue(inputLine)
         ELSE
            CALL ThrowErrorExceptionOfType(poster = "ImportEllipticArcEquationBlock",&
                                           msg    = "No yRadius in elliptic arc curve definition.", &
                                           typ    = FT_ERROR_FATAL)
            RETURN
         END IF
!
!        ------
!        Center
!        ------
!
         IF( ellipticArcBlockDict % containsKey(key = ELLIPTIC_ARC_CENTER_KEY) )     THEN
            inputLine = ellipticArcBlockDict % stringValueForKey(key              = ELLIPTIC_ARC_CENTER_KEY, &
                                                          requestedLength = LINE_LENGTH)
            center = GetRealArray(inputLine)
         ELSE
            CALL ThrowErrorExceptionOfType(poster = "ImportEllipticArcEquationBlock",&
                                           msg    = "No center in elliptic arc curve definition.", &
                                           typ    = FT_ERROR_FATAL)
            RETURN
         END IF
!
!        --------
!        rotation
!        --------
!
         IF( ellipticArcBlockDict % containsKey(key = ELLIPTIC_ARC_ROTATION_KEY) )     THEN
            inputLine = ellipticArcBlockDict % stringValueForKey(key             = ELLIPTIC_ARC_ROTATION_KEY, &
                                                          requestedLength = LINE_LENGTH)
            rotation =  getRealValue(inputLine)
         ELSE
            rotation = 0.0_RP
            CALL ThrowErrorExceptionOfType(poster = "ImportEllipticArcEquationBlock",&
                                           msg = "No rotation found in elliptic arc curve definition. Setting rotation=0.0", &
                                           typ = FT_ERROR_WARNING)

         END IF
!
!        ----------------
!        Create the curve
!        ----------------
!
         IF ( units == "degrees" )     THEN
            startAngle = startAngle*DEGREES_TO_RADIANS
            endAngle   = endAngle  *DEGREES_TO_RADIANS
            rotation   = rotation  *DEGREES_TO_RADIANS
         END IF

         ALLOCATE(cCurve)
         CALL cCurve % initWithParametersNameAndID(center     = center,        &
                                                   xRadius    = xRadius,       &
                                                   yRadius    = yRadius,       &
                                                   startAngle = startAngle,    &
                                                   endAngle   = endAngle,      &
                                                   rotation   = rotation,      &
                                                   cName      = curveName,     &
                                                   id = self % curveCount + 1)

         !SMEllipticArc does not throw exceptions on init

         curvePtr => cCurve
         CALL chain  % addCurve(curvePtr)
         obj => cCurve
         CALL release(obj)

      END SUBROUTINE ImportEllipticArcEquationBlock
!
!///////////////////////////////////////////////////////////////////////
!
!     ----------------------------------------------------------------
!!    Extracts the string within the parentheses  in an input file
!     ----------------------------------------------------------------
!
!  Unused (commented out 2026-11-21): no callers on any branch. Kept for reference.
!
!       CHARACTER( LEN=LINE_LENGTH ) FUNCTION GetStringValue( inputLine )
! !
!       CHARACTER ( LEN = * ) :: inputLine
!       INTEGER               :: cStart, cEnd
! !
!       cStart = INDEX(inputLine,'"')
!       cEnd   = INDEX(inputLine, '"', .true. )
!       GetStringValue = inputLine( cStart+1: cEnd-1 )
! !
!       END FUNCTION GetStringValue
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE MakeCurveToChainConnections(self)
         IMPLICIT NONE
!
!        ---------
!        Arguments
!        ---------
!
         CLASS(SMModel) :: self
!
!        ---------------
!        Local variables
!        ---------------
!
         CLASS(SMChainedCurve)      , POINTER :: chain => NULL()
         CLASS(SMCurve)             , POINTER :: currentCurve => NULL()
         CLASS(FTObject)            , POINTER :: obj => NULL()
         CLASS(FTLinkedListIterator), POINTER    :: iterator => NULL()

         INTEGER                        :: chainCount
         INTEGER                        :: j

         IF( self%curveCount == 0 )     RETURN

         ALLOCATE( self%boundaryCurveMap(self%curveCount) )
         ALLOCATE( self%curveType(self%curveCount) ) ! Number of chains is always <= number of curves
!
!        -------------------------------------------------------------
!        Curves that are not in a boundary chain, e.g. a sweep curve,
!        are in no chain. Chain ids start at 1, so they match no chain.
!        -------------------------------------------------------------
!
         self % boundaryCurveMap = NONE
         chainCount = 0
!
!        -----------
!        Outer chain
!        -----------
!
         IF( ASSOCIATED(self%outerBoundary) )     THEN
            chain                          => self % outerBoundary
            chainCount                     =  chainCount + 1
            self % curveType(chainCount)   =  BOUNDARY_CURVE

            CALL self % outerBoundary % setID(chainCount)

            DO j = 1, chain % COUNT()
                obj => chain % curvesArray % objectAtIndex(j)
                CALL cast(obj,currentCurve)
                self % boundaryCurveMap( currentCurve % id() ) = self % outerBoundary % id()
            END DO
         END IF
!
!        ----------------
!        Inner boundaries
!        ----------------
!
         IF( ASSOCIATED( self % innerBoundaries ) )     THEN
            ALLOCATE(iterator)
            CALL iterator % initWithFTLinkedList(self % innerBoundaries)
            CALL iterator % setToStart()

            DO WHILE (.NOT.iterator % isAtEnd())
!
!              --------------------
!              Set chain properties
!              --------------------
!
               obj => iterator % object()
               CALL castToSMChainedCurve(obj,chain)

               chainCount                   =  chainCount + 1
               self % curveType(chainCount) =  BOUNDARY_CURVE

               CALL chain % setID(chainCount)
!
!              ------------------------
!              Component curve settings
!              ------------------------
!

               DO j = 1, chain % COUNT()
                   obj => chain % curvesArray % objectAtIndex(j)
                   CALL cast(obj,currentCurve)
                   self % boundaryCurveMap( currentCurve % id() ) = chain % id()
               END DO

               CALL iterator % moveToNext()
            END DO
            obj => iterator
           CALL release(obj)
        END IF
!
!        --------------------
!        Interface boundaries
!        --------------------
!
         IF( ASSOCIATED( self % interfaceBoundaries ) )     THEN
            ALLOCATE(iterator)
            CALL iterator % initWithFTLinkedList(self % interfaceBoundaries)
            CALL iterator % setToStart()

            DO WHILE (.NOT.iterator % isAtEnd())
!
!              --------------------
!              Set chain properties
!              --------------------
!
               obj => iterator % object()
               CALL castToSMChainedCurve(obj,chain)

               chainCount                   =  chainCount + 1
               self % curveType(chainCount) =  INTERFACE_CURVE

               CALL chain % setID(chainCount)
!
!              ------------------------
!              Component curve settings
!              ------------------------
!
               DO j = 1, chain % COUNT()
                   obj => chain % curvesArray % objectAtIndex(j)
                   CALL cast(obj,currentCurve)
                   self % boundaryCurveMap( currentCurve % id() ) = chain % id()
               END DO

               CALL iterator % moveToNext()
            END DO
            obj => iterator
           CALL release(obj)
        END IF

      END SUBROUTINE MakeCurveToChainConnections
!
!////////////////////////////////////////////////////////////////////////
!
!  Unused (commented out 2026-11-19): no callers on any branch. Kept for reference.
!
!       SUBROUTINE ThrowModelReadException(objectName,msg)
!          USE FTValueClass
!          IMPLICIT NONE
! !
! !        ---------
! !        Arguments
! !        ---------
! !
!          CHARACTER(LEN=*)  :: msg
!          CHARACTER(LEN=*)  :: objectName
! !
! !        ---------------
! !        Local variables
! !        ---------------
! !
!          TYPE (FTException)   , POINTER :: exception => NULL()
!          CLASS(FTDictionary)  , POINTER :: userDictionary => NULL()
!          CLASS(FTObject)      , POINTER :: obj => NULL()
!          CLASS(FTValue)       , POINTER :: v => NULL()
! !
! !        -----------------------------------------------------
! !        The userDictionary for this exception contains the
! !        message to be delivered under the name "message"
! !        and the object being created by the name "objectName"
! !        -----------------------------------------------------
! !
!          ALLOCATE(userDictionary)
!          CALL userDictionary % initWithSize(4)

!          ALLOCATE(v)
!          CALL v % initWithValue(objectName)
!          obj => v
!          CALL userDictionary % addObjectForKey(obj,"objectName")
!          CALL release(obj)

!          ALLOCATE(v)
!          CALL v % initWithValue(msg)
!          obj => v
!          CALL userDictionary % addObjectForKey(obj,"message")
!          CALL release(obj)
! !
! !        --------------------
! !        Create the exception
! !        --------------------
! !
!          ALLOCATE(exception)

!          CALL exception % initFTException(FT_ERROR_FATAL, &
!                               exceptionName   = MODEL_READ_EXCEPTION, &
!                               infoDictionary  = userDictionary)
!          obj => userDictionary
!          CALL release(obj)
! !
! !        -------------------
! !        Throw the exception
! !        -------------------
! !
!          CALL throw(exception)
!          obj => exception
!          CALL release(obj)

!       END SUBROUTINE ThrowModelReadException
!@mark -
!
!////////////////////////////////////////////////////////////////////////
!
      FUNCTION chainWithID( self, chainID ) RESULT(chain)
         IMPLICIT NONE
!
!        ---------
!        Arguments
!        ---------
!
         INTEGER                        :: chainID
         CLASS(SMModel)                 :: self
         CLASS(SMChainedCurve), POINTER :: chain
!
!        ---------------
!        Local Variables
!        ---------------
!
         CLASS(FTObject)            , POINTER :: obj => NULL()
         CLASS(FTLinkedListIterator), POINTER :: iterator => NULL()

         chain => NULL()

         IF( ASSOCIATED(self % outerBoundary) )     THEN
            IF( chainID ==  self % outerBoundary % id() )     THEN
               chain => self % outerBoundary
               RETURN
            END IF
         END IF

         IF( ASSOCIATED(self % innerBoundaries) )     THEN
            iterator => self % innerBoundariesIterator
            CALL iterator % setToStart()
            DO WHILE( .NOT.iterator % isAtEnd() )
               obj => iterator % object()
               CALL castToSMChainedCurve(obj,chain)

               IF( chainID == chain % id()) RETURN

               CALL iterator % moveToNext()
            END DO
         END IF

         IF( ASSOCIATED(self % interfaceBoundaries) )     THEN
            iterator => self % interfaceBoundariesIterator
            CALL iterator % setToStart()
            DO WHILE( .NOT.iterator % isAtEnd() )
               obj => iterator % object()
               CALL castToSMChainedCurve(obj,chain)

               IF( chainID == chain % id()) RETURN

               CALL iterator % moveToNext()
            END DO
         END IF

      END FUNCTION chainWithID
!
!////////////////////////////////////////////////////////////////////////
!
      FUNCTION curveInModelWithID( self, curveID, chain ) RESULT(curve)
         IMPLICIT NONE
!
!        ---------------------------------------------------------------
!        The curve with the id curveID and the chain it is in. The model
!        does not change once it is meshed, so the curves are searched
!        for once, on the first call, and looked up after that. A curve
!        that is not found is searched for every time.
!        ---------------------------------------------------------------
!
!        ---------
!        Arguments
!        ---------
!
         INTEGER                        :: curveID
         CLASS(SMModel)                 :: self
         CLASS(SMChainedCurve), POINTER :: chain
         CLASS(SMCurve)       , POINTER :: curve
!
!        ---------------
!        Local Variables
!        ---------------
!
         INTEGER :: k

         IF ( .NOT.ALLOCATED(self % curveForID) .AND. ALLOCATED(self % boundaryCurveMap) )     THEN
            ALLOCATE( self % curveForID(SIZE(self % boundaryCurveMap)) )
            DO k = 1, SIZE(self % curveForID)
               curve => searchCurveInModelWithID( self, k, chain )
               IF ( ASSOCIATED(curve) )     THEN
                  self % curveForID(k) % curve => curve
                  self % curveForID(k) % chain => chain
               END IF
            END DO
         END IF

         IF ( ALLOCATED(self % curveForID) )     THEN
            IF ( curveID >= 1 .AND. curveID <= SIZE(self % curveForID) )     THEN
               IF ( ASSOCIATED(self % curveForID(curveID) % curve) )     THEN
                  curve => self % curveForID(curveID) % curve
                  chain => self % curveForID(curveID) % chain
                  RETURN
               END IF
            END IF
         END IF

         curve => searchCurveInModelWithID( self, curveID, chain )

      END FUNCTION curveInModelWithID
!
!////////////////////////////////////////////////////////////////////////
!
      FUNCTION searchCurveInModelWithID( self, curveID, chain ) RESULT(curve)
         IMPLICIT NONE
!
!        ---------
!        Arguments
!        ---------
!
         INTEGER                        :: curveID
         CLASS(SMModel)                 :: self
         CLASS(SMChainedCurve), POINTER :: chain
         CLASS(SMCurve)       , POINTER :: curve
!
!        ---------------
!        Local Variables
!        ---------------
!
         INTEGER                              :: chainID
         CLASS(FTObject)            , POINTER :: obj => NULL()
         CLASS(FTLinkedListIterator), POINTER :: iterator => NULL()

         chain   => NULL()
         curve   => NULL()
         chainID = self % boundaryCurveMap(curveID)

         IF( ASSOCIATED(self % outerBoundary) )     THEN
            IF( chainID ==  self % outerBoundary % id() )     THEN
               chain => self % outerBoundary
               curve => chain % curveWithID(curveID)
               RETURN
            END IF
         END IF

         IF( ASSOCIATED(self % innerBoundaries) )     THEN
            iterator => self % innerBoundariesIterator
            CALL iterator % setToStart()
            DO WHILE( .NOT.iterator % isAtEnd() )
               obj => iterator % object()
               CALL castToSMChainedCurve(obj,chain)

               IF( chainID == chain % id()) THEN
                  curve => chain % curveWithID(curveID)
                  RETURN
               END IF

               CALL iterator % moveToNext()
            END DO
         END IF

         IF( ASSOCIATED(self % interfaceBoundaries) )     THEN
            iterator => self % interfaceBoundariesIterator
            CALL iterator % setToStart()
            DO WHILE( .NOT.iterator % isAtEnd() )
               obj => iterator % object()
               CALL castToSMChainedCurve(obj,chain)

               IF( chainID == chain % id()) THEN
                  curve => chain % curveWithID(curveID)
                  RETURN
               END IF

               CALL iterator % moveToNext()
            END DO
         END IF

      END FUNCTION searchCurveInModelWithID
!
!////////////////////////////////////////////////////////////////////////
!
      FUNCTION symmetryCurve(self)  RESULT(curve)
!
!     ------------------------------------------------------------
!     Returns the first curve in the outer boundary with the name
!     SYMMETRY_CURVE_NAME
!     ------------------------------------------------------------
!
         IMPLICIT NONE
!
!        ---------
!        Arguments
!        ---------
!
         CLASS(SMModel)                 :: self
         CLASS(SMCurve)       , POINTER :: curve
         CLASS(SMChainedCurve), POINTER :: chain
!
!        ---------------
!        Local variables
!        ---------------
!
         INTEGER :: i
         CLASS(SMCurve)        , POINTER :: chainCurve
         CHARACTER(SM_CURVE_NAME_LENGTH) :: str

         NULLIFY(curve)
         chain => self % outerBoundary
         IF(.NOT. ASSOCIATED( chain)) RETURN

         DO i = 1, chain % COUNT()
            chainCurve => chain % curveAtIndex(i)
            str = chainCurve % curveName()
            CALL toLower(str)
            IF( str == SYMMETRY_CURVE_NAME) THEN
               curve => chainCurve
               RETURN
            END IF
         END DO

      END FUNCTION symmetryCurve
!
!////////////////////////////////////////////////////////////////////////
!
      FUNCTION allSymmetryCurvesAreColinear(self) RESULT(r)
         USE LineReflectionModule
         IMPLICIT NONE
!
!        ---------
!        Arguments
!        ---------
!
         CLASS(SMModel)  :: self
         LOGICAL         ::r
!
!        ---------------
!        Local variables
!        ---------------
!
         CLASS(SMCurve)       , POINTER :: firstCurve
         CLASS(SMChainedCurve), POINTER :: chain
         CLASS(SMCurve)       , POINTER :: chainCurve
         INTEGER                        :: i, firstID
         REAL(KIND=RP)                  :: a1, b1, c1
         REAL(KIND=RP)                  :: a , b , c
         REAL(KIND=RP)                  :: x0(3), x1(3)

         CHARACTER(LEN=DEFAULT_CHARACTER_LENGTH) :: str

         r = .TRUE.
         chain => self % outerBoundary
         IF(.NOT. ASSOCIATED( chain)) RETURN
         NULLIFY(firstCurve)

         DO i = 1, chain % COUNT()
            chainCurve => chain % curveAtIndex(i)

            str = chainCurve % curveName()
            CALL toLower(str)
            IF( str == SYMMETRY_CURVE_NAME) THEN

               IF ( .NOT. curveIsStraight(chainCurve) )     THEN
                  WRITE(str,'(A,i3,A)') "Symmetry curve ", i, " is not straight"
                  CALL ThrowErrorExceptionOfType(poster = "allSymmetryCurvesAreColinear",&
                                                 msg    = str                           , &
                                                 typ    = FT_ERROR_WARNING)
                  r = .FALSE.
               END IF

               IF ( .NOT. ASSOCIATED(firstCurve) )     THEN
                  firstCurve => chainCurve
                  firstID = firstCurve % id()
                  x0 = firstCurve % positionAt(t = 0.0_RP)
                  x1 = firstCurve % positionAt(t = 1.0_RP)
                  CALL ComputeLineCoefs(x0,x1,a1,b1,c1)
                  CYCLE
               END IF

               x0 = chainCurve % positionAt(t = 0.0_RP)
               x1 = chainCurve % positionAt(t = 1.0_RP)
               CALL ComputeLineCoefs(x0,x1,a,b,c)

               IF ( .NOT. linesAreColinear(a,b,c, a1,b1,c1) )     THEN
                  WRITE(str,'(A,i3,i3,A)') "Symmetry curves ", firstID, i, " are not colinear"
                  CALL ThrowErrorExceptionOfType(poster = "allSymmetryCurvesAreColinear",&
                                                 msg    = str                           , &
                                                 typ    = FT_ERROR_WARNING)
                  r = .FALSE.
               END IF

            END IF
         END DO

      END FUNCTION allSymmetryCurvesAreColinear
!
!////////////////////////////////////////////////////////////////////////
!
      INTEGER FUNCTION numberOfChains(self)
         IMPLICIT NONE
         CLASS(SMModel)  :: self
         numberOfChains = self % numberOfInnerCurves +     &
                          self % numberOfInterfaceCurves + &
                          self % numberOfOuterCurves
      END FUNCTION numberOfChains
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE GatherAllChains(self)
!
!     -----------------------------------------------------------------
!     For convenience, gather all of the boundary curve chains into an
!     array for easier stepping without needing separate iterators.
!     Enables access by chainID
!     -----------------------------------------------------------------
!
         IMPLICIT NONE
!
!        ---------
!        Arguments
!        ---------
!
         CLASS(SMModel)  :: self
!
!        ---------------
!        Local variables
!        ---------------
!
         CLASS(FTObject)            , POINTER :: obj
         TYPE (FTMutableObjectArray), POINTER :: objArray
         TYPE(ObjectPointerWrapper) , POINTER :: chains(:)   !Used as an alias for self % allChains
         CLASS(SMChainedCurve)      , POINTER :: chain
         INTEGER                              :: j

         ALLOCATE(self % allChains(self % numberOfChains()))
         chains => self % allChains !Just an alias
!
!        -----------------
!        Gather the chains
!        -----------------
!
         IF ( self % numberOfOuterCurves == 1 )     THEN !(There is either 0 or 1)
            obj => self % outerBoundary
            chains(self % outerBoundary % id()) % object => obj
            CALL obj % retain()
         END IF

         IF ( self % numberOfInnerCurves > 0 )     THEN
            objArray => self % innerBoundaries % allObjects()
            DO j = 1, objArray % COUNT()
               obj => objArray % objectAtIndex(j)
               CALL castToSMChainedCurve(obj,chain)
               chains(chain % id()) % object => obj
               CALL obj % retain()
            END DO
            CALL releaseFTMutableObjectArray(objArray)
         END IF

         IF ( self % numberOfInterfaceCurves > 0 )     THEN
            objArray => self % interfaceBoundaries % allObjects()
            DO j = 1, objArray % COUNT()
               obj => objArray % objectAtIndex(j)
               CALL castToSMChainedCurve(obj,chain)
               chains(chain % id()) % object => obj
               CALL obj % retain()
            END DO
            CALL releaseFTMutableObjectArray(objArray)
         END IF

      END SUBROUTINE GatherAllChains

      END Module SMModelClass

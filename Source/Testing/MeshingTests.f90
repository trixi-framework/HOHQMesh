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
!      MeshingTests.f90
!      Created: May 13, 2021 at 10:33 AM
!      By: David Kopriva
!
!////////////////////////////////////////////////////////////////////////
!
    Module MeshingTests
      USE MeshProjectClass
      USE MeshQualityAnalysisClass
      USE HOHQMeshModule
      USE TestDataClass
      USE TestSuiteManagerClass
      USE EncoderModule
      USE FTAssertions
      USE SegmentedChainTestsModule
      USE EquationEvaluatorTestsModule
      USE BoundaryIntersectionTestsModule
      USE DebugOutputTestsModule
      USE ExtrusionTestsModule
      USE MeshTopologyTestsModule
      USE ControlInputTestsModule
      USE ProjectInputTestsModule
      USE SizerTestsModule
      USE RemeshTestsModule
      USE GeometryUnitTestsModule
      IMPLICIT NONE
!
!---------------------------------------------------------------------
! Runs through a sequence of meshes and tests against standard results
!---------------------------------------------------------------------
!
      CHARACTER(LEN=64), DIMENSION(:), ALLOCATABLE :: controlFiles
!
!     ---------------------------------------------------------------
!     Same as the (private) test interface of the TestSuiteManager.
!     The tests written as module procedures must have this interface
!     ---------------------------------------------------------------
!
      ABSTRACT INTERFACE
         SUBROUTINE ModuleTestSubroutine(optData)
            CHARACTER(LEN=1), POINTER, OPTIONAL :: optData(:)
         END SUBROUTINE ModuleTestSubroutine
      END INTERFACE
!
!  ========
   CONTAINS
!  ========

!
!////////////////////////////////////////////////////////////////////////
!
   SUBROUTINE RunTests(pathToTestFiles, numberOfFailedTests)
      IMPLICIT NONE
!
!     ---------
!     Arguments
!     ---------
!
      CHARACTER(LEN=*)     :: pathToTestFiles
      INTEGER, INTENT(OUT) :: numberOfFailedTests
!
!     ---------------
!     Local variables
!     ---------------
!
      TYPE(TestSuiteManager)                  :: testSuite
      CHARACTER(LEN=1), POINTER               :: optData(:)
      CHARACTER(LEN=1), ALLOCATABLE           :: optDataA(:)
      CHARACTER(LEN=DEFAULT_FILE_PATH_LENGTH) :: fullPath
!
!     --------------
!     Test functions
!     --------------
!
      EXTERNAL :: TestCurves, TestPrincipalCurvature, CurvePieceTest
      EXTERNAL :: TestBiCubicInterpolation, MiscTests
      EXTERNAL :: polynomialApproximationTest, BlobCurveTest
      EXTERNAL :: legendreApproximationTests, SmoothnessCheck, CircleTest, BlobBreaksTest
      EXTERNAL :: ScannerTests, SegmentedCurveCheck, MultiSegmentNodalCurveTest, NodalCircleTest
      EXTERNAL :: MultiSegmentModalCurveTest
      LOGICAL, EXTERNAL :: ReturnOnFatalError
!
!     ------------------------------------------------------------------------------------
!     The control files are located in a Benchmarks directory at the end of (if not empty)
!     the directory given by the "path" to the HOHQMesh directory. That path will be added
!     to the control file names.
!     ------------------------------------------------------------------------------------
!
      CALL testSuite % init()
!
!     -------------------
!     Add hardwired tests
!     -------------------
!
      CALL testSuite % addTestSubroutineWithName(TestCurves,"Curve evaluation tests")
      CALL testSuite % addTestSubroutineWithName(CurvePieceTest,"Curve piece tests")
      CALL testSuite % addTestSubroutineWithName(TestPrincipalCurvature,"Principal Curvature evaluation tests")
      CALL testSuite % addTestSubroutineWithName(TestBiCubicInterpolation,"BiCubic Interpolation tests")
      CALL testSuite % addTestSubroutineWithName(MiscTests,"Miscellaneous Tests")
      CALL testSuite % addTestSubroutineWithName(legendreApproximationTests,"Legendre Tests")
      CALL testSuite % addTestSubroutineWithName(polynomialApproximationTest,"Polynomial Approximation Tests")
      CALL testSuite % addTestSubroutineWithName(SmoothnessCheck,"Smoothness check Tests")
      CALL testSuite % addTestSubroutineWithName(BlobCurveTest,"Blob curve Tests")
      CALL testSuite % addTestSubroutineWithName(CircleTest,"Circle Tests")
      CALL testSuite % addTestSubroutineWithName(BlobBreaksTest,"Breaks Tests")
      CALL testSuite % addTestSubroutineWithName(ScannerTests,"Scanner Tests")
      CALL testSuite % addTestSubroutineWithName(SegmentedCurveCheck,"Segmented Curve Tests")
      CALL testSuite % addTestSubroutineWithName(MultiSegmentNodalCurveTest,"MultiSegment Nodal Curve Tests")
      CALL testSuite % addTestSubroutineWithName(NodalCircleTest,"MultiSegment Nodal Circle Tests")
      CALL testSuite % addTestSubroutineWithName(MultiSegmentModalCurveTest,"MultiSegment Modal Curve Tests")
!
!     ------------------------------------------------------------------
!     Tests written as module procedures. See AddModuleTest for why they
!     are not added with addTestSubroutineWithName directly
!     ------------------------------------------------------------------
!
      CALL AddModuleTest(testSuite, SegmentedChainTests, "Segmented Chain Tests")
      CALL AddModuleTest(testSuite, ChainedCurveJoinTests, "Chained Curve Join Tests")
      CALL AddModuleTest(testSuite, EquationEvaluatorTests, "Equation Evaluator Tests")
      CALL AddModuleTest(testSuite, EquationFormatExceptionTests, "Equation Format Exception Tests")
      CALL AddModuleTest(testSuite, BoundaryIntersectionTests, "Boundary Intersection Tests")
      CALL AddModuleTest(testSuite, DoubletRemovalTest, "Doublet Removal Tests")
      CALL AddModuleTest(testSuite, ChevronRemovalTest, "Chevron Removal Tests")
      CALL AddModuleTest(testSuite, UntangleTest, "Untangle Tests")
      CALL AddModuleTest(testSuite, InterfaceSplitTest, "Interface Split Tests")
      CALL AddModuleTest(testSuite, PavingHelperTests, "Paving Helper Tests")
      CALL AddModuleTest(testSuite, ControlFileReaderErrorTests, "Control File Reader Error Tests")
      CALL AddModuleTest(testSuite, ChainOptimizationInputTests, "Chain Optimization Input Tests")
      CALL AddModuleTest(testSuite, CurveInputErrorTests, "Curve Input Error Tests")
      CALL AddModuleTest(testSuite, SymmetryInputTests, "Symmetry Input Tests")
      CALL AddModuleTest(testSuite, ProjectInputErrorTests, "Project Input Error Tests")
      CALL AddModuleTest(testSuite, MaterialNameTests, "Material Name Tests")
      CALL AddModuleTest(testSuite, ProjectOptionTests, "Project Option Tests")
      CALL AddModuleTest(testSuite, PavingReportTests, "Paving Report Tests")
      CALL AddModuleTest(testSuite, SharpCornerRuleTests, "Sharp Corner Rule Tests")
      CALL AddModuleTest(testSuite, SharpInterfaceSizingTests, "Sharp Interface Sizing Tests")
      CALL AddModuleTest(testSuite, RemeshForAccuracyTests, "Remesh For Accuracy Tests")
      CALL AddModuleTest(testSuite, FreeCrackOptimizationTests, "Free Crack Optimization Tests")
      CALL AddModuleTest(testSuite, Generator3DInputTests, "3D Generator Input Tests")
      CALL AddModuleTest(testSuite, TopographyFromFileTests, "Topography From File Tests")
      CALL AddModuleTest(testSuite, EllipticArcTangentTest, "Elliptic Arc Tangent Tests")
      CALL AddModuleTest(testSuite, WindingFunctionTest, "Winding Function Tests")
      CALL AddModuleTest(testSuite, RotationTransformTest, "Rotation Transform Tests")
      CALL AddModuleTest(testSuite, SharpSizerControlTest, "Sharp Sizer Control Tests")
      CALL AddModuleTest(testSuite, BoxAndEncoderTest, "Bounding Box and Encoder Tests")
!
!     -----------------------------------------------------
!     The debug output and extrusion tests read benchmark
!     control files, so they get the control file directory
!     -----------------------------------------------------
!
      IF ( TRIM(pathToTestFiles) == "" )     THEN
         fullPath = "Benchmarks/ControlFiles/"
      ELSE
         CALL ConvertToPath(pathToTestFiles)
         CALL JoinFilePath(pathToTestFiles, "Benchmarks/ControlFiles/", fullPath) ! (path, fileName, fullName)
      END IF
      optData => NULL()
      CALL encode(str = TRIM(fullPath),enc = optDataA)
      ALLOCATE(optData(SIZE(optDataA)))
      optData = optDataA
      CALL testSuite % addTestSubroutineWithName(DebugOutputTests,"Debug Output Tests", optData)
!
!     The test suite deallocates the optData of each test, so the
!     extrusion tests need their own copy
!
      optData => NULL()
      ALLOCATE(optData(SIZE(optDataA)))
      optData = optDataA
      CALL testSuite % addTestSubroutineWithName(SimpleExtrusionTests,"Simple Extrusion Tests", optData)
      DEALLOCATE(optDataA)
!
!     ------------------------------------------------------------
!     The meshing tests. The control files listed in
!     BenchmarkFallbackFiles.txt (if it exists) are meshed a second
!     time with paving switched off (pavingEnabled), to test the
!     fallbacks for paving, against their own benchmark data
!     (fallbackFileName of the test file name).
!     ------------------------------------------------------------
!
      CALL AddControlFileTests(testSuite, pathToTestFiles, "Benchmarks/BenchmarkFiles.txt", &
                               required = .TRUE., withoutPaving = .FALSE.)
      IF(ReturnOnFatalError()) RETURN
      CALL AddControlFileTests(testSuite, pathToTestFiles, FALLBACK_BENCHMARK_LIST, &
                               required = .FALSE., withoutPaving = .TRUE.)
!
!     -------------
!     Run the tests
!     -------------
!
      CALL testSuite % performTests(numberOfFailedTests)
      CALL finalizeSharedAssertionsManager

   END SUBROUTINE RunTests
!
!////////////////////////////////////////////////////////////////////////
!
   SUBROUTINE AddControlFileTests(testSuite, pathToTestFiles, listName, required, withoutPaving)
      IMPLICIT NONE
!
!     ------------------------------------------------------------
!     Add a meshing test for each control file in the list listName
!     (one path per line, relative to the HOHQMesh directory). A
!     missing list is a fatal error if it is required. The tests
!     of a list withoutPaving are meshed with paving switched off.
!     ------------------------------------------------------------
!
      TYPE(TestSuiteManager) :: testSuite
      CHARACTER(LEN=*)       :: pathToTestFiles, listName
      LOGICAL                :: required, withoutPaving
!
!     ---------------
!     Local variables
!     ---------------
!
      CHARACTER(LEN=1), POINTER               :: optData(:)
      CHARACTER(LEN=1), ALLOCATABLE           :: optDataA(:)
      CHARACTER(LEN=DEFAULT_FILE_PATH_LENGTH) :: fullPath, path, str
      INTEGER                                 :: k, fUnit, nControlFiles
      LOGICAL                                 :: exst
      CHARACTER(LEN=ERROR_MESSAGE_LENGTH)     :: msg

      path = pathToTestFiles
      IF ( TRIM(path) == "" )     THEN
         fullPath = listName
      ELSE
         CALL ConvertToPath(path)
         CALL JoinFilePath(path, listName, fullPath) ! (path, fileName, fullName)
      END IF

      INQUIRE( FILE = fullPath, EXIST = exst )
      IF (.NOT.exst) THEN
         IF ( .NOT. required )     RETURN
         WRITE(msg, *) "Unable to open the list of test files: " // TRIM(ADJUSTL(fullPath))
         CALL ThrowErrorExceptionOfType(poster = "RunTests",    &
                                        msg    = msg,           &
                                        typ    = FT_ERROR_FATAL)
         RETURN
      END IF

      OPEN(NEWUNIT = fUnit, FILE = fullPath)
!
!     -------------------------
!     Count the number of lines
!     -------------------------
!
      nControlFiles = 0
      DO
         READ(UNIT = fUnit, FMT = '(A)', END = 1000) str
         nControlFiles = nControlFiles + 1
      END DO
1000  CONTINUE

      IF ( ALLOCATED(controlFiles) )     DEALLOCATE(controlFiles)
      ALLOCATE(controlFiles(nControlFiles))
      REWIND(fUnit)
!
!     ------------------------------
!     Read in the control file names
!     ------------------------------
!
      DO k = 1, nControlFiles
         READ(UNIT = fUnit, FMT = '(A)') str
         controlFiles(k) = TRIM(str)
      END DO
      CLOSE(fUnit)
!
!     -------------------------------------
!     Add the tests of meshes to test suite
!     -------------------------------------
!
      DO k = 1, SIZE(controlFiles)
         IF ( LEN_TRIM(controlFiles(k)) == 0 )     CYCLE

         IF ( TRIM(pathToTestFiles) == "" )     THEN
            fullPath =  controlFiles(k)
         ELSE
            CALL ConvertToPath(pathToTestFiles)
            CALL JoinFilePath(pathToTestFiles, controlFiles(k), fullPath) ! (path, fileName, fullName)
         END IF

         optData => NULL()
         CALL encode(str = TRIM(fullPath),enc = optDataA)
         ALLOCATE(optData(SIZE(optDataA)))
         optData = optDataA

         IF ( withoutPaving )     THEN
            CALL testSuite % addTestSubroutineWithName(testWithControlfileWithoutPaving,                     &
                                                       "ControlFile (no paving): " // TRIM(controlFiles(k)), &
                                                       optData)
         ELSE
            CALL testSuite % addTestSubroutineWithName(testWithControlfile,"ControlFile: " // TRIM(controlFiles(k)), &
                                                       optData)
         END IF
         DEALLOCATE(optDataA)
      END DO
      DEALLOCATE(controlFiles)

   END SUBROUTINE AddControlFileTests
!
!////////////////////////////////////////////////////////////////////////
!
   LOGICAL FUNCTION isFallbackBenchmark(controlFileName)
      IMPLICIT NONE
!
!     ------------------------------------------------------------
!     True if controlFileName is listed in FALLBACK_BENCHMARK_LIST
!     (relative to the current directory, like controlFileName).
!     -generateTest then also meshes it with paving switched off, as
!     the test suite does.
!     ------------------------------------------------------------
!
      CHARACTER(LEN=*) :: controlFileName
!
!     ---------------
!     Local variables
!     ---------------
!
      CHARACTER(LEN=DEFAULT_FILE_PATH_LENGTH) :: str, fileName
      INTEGER                                 :: fUnit, ios
      LOGICAL                                 :: exst

      isFallbackBenchmark = .FALSE.
      INQUIRE( FILE = FALLBACK_BENCHMARK_LIST, EXIST = exst )
      IF ( .NOT. exst )     RETURN

      fileName = ADJUSTL(controlFileName)
      IF ( fileName(1:2) == "./" )     fileName = fileName(3:)

      OPEN(NEWUNIT = fUnit, FILE = FALLBACK_BENCHMARK_LIST)
      DO
         READ(fUnit, FMT = "(A)", IOSTAT = ios) str
         IF ( ios /= 0 )     EXIT
         IF ( TRIM(ADJUSTL(str)) == TRIM(fileName) )     THEN
            isFallbackBenchmark = .TRUE.
            EXIT
         END IF
      END DO
      CLOSE(fUnit)

   END FUNCTION isFallbackBenchmark
!
!////////////////////////////////////////////////////////////////////////
!
   SUBROUTINE testWithControlfileWithoutPaving(optData)
      USE ProgramGlobals, ONLY: pavingEnabled
      IMPLICIT NONE
!
!     ------------------------------------------------------------
!     A meshing test with paving switched off for all chains, which
!     tests the fallbacks: projection for the outer and inner
!     boundaries and moving grid nodes onto interface curves. With
!     paving off, testWithControlfile adds FALLBACK_FILE_SUFFIX to
!     the names of the output and benchmark data files.
!     ------------------------------------------------------------
!
      CHARACTER(LEN=1), POINTER, OPTIONAL :: optData(:)

      pavingEnabled = .FALSE.
      CALL testWithControlfile(optData)
      pavingEnabled = .TRUE.

   END SUBROUTINE testWithControlfileWithoutPaving
!
!////////////////////////////////////////////////////////////////////////
!
   SUBROUTINE AddModuleTest(testSuite, testSubroutine, testName)
!
!     ------------------------------------------------------------------
!     Adds a test that is a module procedure, with a one character
!     optData that the test ignores. The test suite calls a test added
!     without optData with the optional argument absent, and gfortran
!     (through at least 16.2) checks the string length of an absent
!     CHARACTER dummy under -fcheck=bounds. That check reads a garbage
!     length and stops the run with a false "Actual string length does
!     not match". The old external tests have no dummy argument, so they
!     are not affected. The test suite deallocates optData.
!     ------------------------------------------------------------------
!
      IMPLICIT NONE
      TYPE(TestSuiteManager)           :: testSuite
      PROCEDURE(ModuleTestSubroutine)  :: testSubroutine
      CHARACTER(LEN=*)                 :: testName
      CHARACTER(LEN=1), POINTER        :: optData(:)

      ALLOCATE(optData(1))
      optData = " "
      CALL testSuite % addTestSubroutineWithName(testSubroutine, testName, optData)

   END SUBROUTINE AddModuleTest
!
!////////////////////////////////////////////////////////////////////////
!
   SUBROUTINE testWithControlfile(optData)
      USE ProgramGlobals, ONLY: pavingEnabled
      IMPLICIT NONE
!
!     ---------
!     Arguments
!     ---------
!
      CHARACTER(LEN=1), POINTER, OPTIONAL :: optData(:)
!
!     ---------------
!     Local variables
!     ---------------
!
      CHARACTER(LEN=DEFAULT_FILE_PATH_LENGTH) :: controlFileName
      CHARACTER(LEN=DEFAULT_FILE_PATH_LENGTH) :: testResultsLocation
      CHARACTER(LEN=DEFAULT_FILE_PATH_LENGTH) :: path
      CHARACTER(LEN=DEFAULT_FILE_PATH_LENGTH) :: str
      CLASS( MeshProject )    , POINTER       :: project     => NULL()
      TYPE (FTValueDictionary), POINTER       :: controlDict => NULL()
      TYPE (FTValueDictionary), POINTER       :: projectDict => NULL()
      CLASS(FTValueDictionary), POINTER       :: paramsDict  => NULL()
      CLASS(FTObject)         , POINTER       :: obj
      TYPE( MeshStatistics )                  :: stats
      TYPE(testData)                          :: benchmarkResults, currentResults
      INTEGER                                 :: fUnit, ios, j, lc
      LOGICAL                                 :: didGenerate3DMesh
      INTEGER, EXTERNAL                       :: UnusedUnit

      didGenerate3DMesh = .FALSE.

      controlFileName = ""
      CALL DECODE(enc = optData, strOut = controlFileName)
!
!     ---------------------
!     Read the control file
!     ---------------------
!
      CALL ReadControlFile(controlFileName, projectDict)
!
!     --------------------------
!     Get the benchmark versions
!     --------------------------
!
      obj                 => projectDict % objectForKey(key = "CONTROL_INPUT")
      controlDict         => valueDictionaryFromObject(obj)
      obj                 => controlDict % objectForKey(key = RUN_PARAMETERS_KEY)
      paramsDict          => valueDictionaryFromObject(obj)
      testResultsLocation =  paramsDict % stringValueForKey(key = "test file name", &
                                                            requestedLength = DEFAULT_FILE_PATH_LENGTH)
      IF ( .NOT. pavingEnabled .AND. testResultsLocation /= "" )     THEN
         testResultsLocation = fallbackFileName(testResultsLocation)
      END IF
!
!     ------------------
!     Generate the Mesh
!     ------------------
!
      ALLOCATE(project)
      CALL HOHQMesh(projectDict, project, stats, didGenerate3DMesh, .TRUE.)
!
!     -----------------------------------------------------------
!     Find the path and modify output file locations if necessary
!     -----------------------------------------------------------
!
      path = ""
      lc = INDEX(STRING = controlFileName, SUBSTRING = "Benchmarks")
      IF ( lc > 1 )     THEN
         path = controlFileName(1:lc-1)
         CALL ConvertToPath(path)
      END IF
      CALL AddPathToProjectFiles(self = project,path = path)
      IF ( .NOT. pavingEnabled )     CALL AddFallbackSuffixToProjectFiles(project)
!
!     --------------
!     Output results
!     --------------
!
      CALL WritePlotFile(project, didGenerate3DMesh)
      CALL WriteMeshFile(project, didGenerate3DMesh)
      CALL WriteBoundaryErrors(project)
      str = project % runParams % statsFileName
      CALL toLower(str)
      IF ( str /= "none" )     THEN
         CALL Write2DMeshStatistics(mesh          = project % mesh, &
                                    statsFileName = project % runParams % statsFileName)
      END IF
!
!     ------------------------------------------------------------------------------------
!     The control files are located in a Benchmarks directory at the end of (if not empty)
!     the directory given by the "path" to the HOHQMesh directory. That path can be found
!     in the control file path. So strip out the path here and re-route to the location of
!     the test data files.
!     ------------------------------------------------------------------------------------
!
      IF ( testResultsLocation /= "" )     THEN
         str = testResultsLocation
         CALL JoinFilePath(path, str, testResultsLocation) ! (path, fileName, fullName)
!
!        ---------------------------------------------------
!        Test current results against saved benchmark values
!        ---------------------------------------------------
!
         fUnit = UnusedUnit()
         ios   = 0
         OPEN(FILE = testResultsLocation, UNIT = fUnit, STATUS = "OLD", IOSTAT = ios)
         CALL FTAssertEqual(expectedValue = 0,actualValue = ios,msg = "Cannot open file: "//TRIM(testResultsLocation))
         IF ( ios /= 0 )     RETURN

         CALL readTestValues    (self = benchmarkResults, fUnit = fUnit)
         CALL GatherTestFileData(tData = currentResults, project = project, stats = stats)
!
!        ------------------------
!        Perform the actual tests
!        ------------------------
!
         IF ( benchmarkResults % testDataType == QUAD_MESH_TEST )     THEN
            DO j = 1, SIZE(benchmarkResults % intValues)
               CALL FTAssertEqual(expectedValue = benchmarkResults % intValues(j), &
                                  actualValue   = currentResults % intValues(j),   &
                                  msg = TRIM(integerNames2D(j)))
            END DO

            DO j = 1, SIZE(benchmarkResults % realValues)
               CALL FTAssertEqual(expectedValue = benchmarkResults % realValues(j), &
                                  actualValue   = currentResults % realValues(j),   &
                                  relTol        = 1.0E-4_RP,                           &
                                  absTol        = 1.0E-5_RP,                           &
                                  msg           = TRIM(realNames2D(j)))
            END DO
         ELSE
            DO j = 1, SIZE(benchmarkResults % intValues)
               CALL FTAssertEqual(expectedValue = benchmarkResults % intValues(j), &
                                  actualValue   = currentResults % intValues(j),   &
                                  msg = TRIM(integerNames3D(j)))
            END DO

            DO j = 1, SIZE(benchmarkResults % realValues)
               CALL FTAssertEqual(expectedValue = benchmarkResults % realValues(j), &
                                  actualValue   = currentResults % realValues(j),   &
                                  relTol        = 1.0E-4_RP,                           &
                                  absTol        = 1.0E-5_RP,                           &
                                  msg           = TRIM(realNames3D(j)))
            END DO
         END IF

      ELSE
         PRINT *, "No benchmark results specified for problem:",  TRIM(controlFileName)
      END IF

      CALL releaseMeshProject(project)
      CALL releaseFTValueDictionary(projectDict)
      CLOSE(fUnit)


   END SUBROUTINE testWithControlfile
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE GatherTestFileData(tData, project, stats)
         USE MeshProjectClass
         USE MeshQualityAnalysisClass
         USE FTMutableObjectArrayClass
         USE TestDataClass
         IMPLICIT NONE
!
!        ---------
!        Arguments
!        ---------
!
         CLASS( MeshProject )  , POINTER :: project
         TYPE( MeshStatistics )          :: stats
         TYPE(testData)                  :: tData
!
!        ---------------
!        Local Variables
!        ---------------
!
         TYPE (FTMutableObjectArray) , POINTER :: badElements => NULL()
         INTEGER                               :: numBadElements = 0
         INTEGER                               :: numNodes, numElements

         IF ( STATs % statsType == QUAD_STATISTICS )     THEN
            numBadElements = 0
            badElements => BadElementsInMesh( project % mesh )
            IF(ASSOCIATED(badElements))     THEN
                numBadElements = badElements % COUNT()
                CALL releaseFTMutableObjectArray(badElements)
            END IF

            CALL ConstructTestData(tData,testDataType = QUAD_MESH_TEST)

            CALL tData % addIntValue(whichValue = TR_NUM_ELEMENTS, &
                                    intValue    = project % mesh % elements % COUNT())
            CALL tData % addIntValue(whichValue = TR_NUM_NODES, &
                                    intValue    = project % mesh % nodes % COUNT())
            CALL tData % addIntValue(whichValue = TR_NUM_EDGES, &
                                    intValue    = project % mesh % edges % COUNT())
            CALL tData % addIntValue(whichValue = TR_NUM_BAD_ELEMENTS, &
                                    intValue    = numBadElements)

            CALL tData % addRealValue(whichValue = TR_SIGNED_AREA  , realValue = STATs % avgValues(SIGNED_AREA_INDEX))
            CALL tData % addRealValue(whichValue = TR_ASPECT_RATIO , realValue = STATs % avgValues(ASPECT_RATIO_INDEX))
            CALL tData % addRealValue(whichValue = TR_CONDITION    , realValue = STATs % avgValues(CONDITION_INDEX))
            CALL tData % addRealValue(whichValue = TR_EDGE_RATIO   , realValue = STATs % avgValues(EDGE_RATIO_INDEX))
            CALL tData % addRealValue(whichValue = JACOBIAN        , realValue = STATs % avgValues(JACOBIAN_INDEX))
            CALL tData % addRealValue(whichValue = MIN_ANGLE       , realValue = STATs % avgValues(MIN_ANGLE_INDEX))
            CALL tData % addRealValue(whichValue = MAX_ANGLE       , realValue = STATs % avgValues(MAX_ANGLE_INDEX))
         ELSE
            CALL ConstructTestData(tData, testDataType = HEX_MESH_TEST)

            numElements = SIZE(project % hexMesh % elements)
            numNodes    = SIZE(project % hexMesh % nodes)
!
            CALL tData % addIntValue(whichValue = TR_NUM_ELEMENTS, intValue = numElements)
            CALL tData % addIntValue(whichValue = TR_NUM_NODES   , intValue = numNodes)

            CALL tData % addRealValue(whichValue = TR_DIAGONAL    , realValue = STATs % avgValues(DIAGONAL3D_INDEX))
            CALL tData % addRealValue(whichValue = TR_EDGE_RATIO3D, realValue = STATs % avgValues(EDGE_RATIO3D_INDEX))
            CALL tData % addRealValue(whichValue = TR_JACOBIAN3D  , realValue = STATs % avgValues(JACOBIAN3D_INDEX))
            CALL tData % addRealValue(whichValue = TR_SHAPE       , realValue = STATs % avgValues(SHAPE3D_INDEX))
            CALL tData % addRealValue(whichValue = SKEW3D_INDEX   , realValue = STATs % avgValues(SKEW3D_INDEX))
            CALL tData % addRealValue(whichValue = TR_VOLUME      , realValue = STATs % avgValues(VOLUME3D_INDEX))
         END IF

      END SUBROUTINE GatherTestFileData

   END Module MeshingTests
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE MiscTests
         USE TestSuiteManagerClass
         USE FTAssertions
         IMPLICIT NONE
         INTEGER :: iUnit, s
!
!        -------------------------------------------------------------------
!        Test printing the help message that the scratch file actually opens
!        -------------------------------------------------------------------
!
         OPEN(NEWUNIT = iUnit, STATUS='SCRATCH', IOSTAT = s)
            CALL FTAssertEqual(expectedValue = 0,actualValue = s,msg = "Scratch file not opening")
            CALL PrintHelpMessage(iUnit)
         CLOSE(iUnit)
!
!        -------------------------------
!        Add test for whitespace removal
!        -------------------------------
!
         CALL test_RemoveWhitespace()

      END SUBROUTINE MiscTests
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE test_RemoveWhitespace()
         USE TestSuiteManagerClass
         USE FTAssertions
         IMPLICIT NONE

        CHARACTER(LEN=30) :: str

        str = '1 - 10, 20 - 30'
        CALL RemoveWhitespace(str)
        CALL FTAssert(TRIM(str) == '1-10,20-30',"WHITESPACE TEST FAILED: basic whitespace")

        str = '   1-10   '
        CALL RemoveWhitespace(str)
        CALL FTAssert(TRIM(str) == '1-10',"WHITESPACE TEST FAILED: leading/trailing whitespace")

        str = '1  -  10,  20  -  30'
        CALL RemoveWhitespace(str)
        CALL FTAssert(TRIM(str) == '1-10,20-30',"WHITESPACE TEST FAILED: multiple spaces")

        str = '1-10'
        CALL RemoveWhitespace(str)
        CALL FTAssert(TRIM(str) == '1-10',"WHITESPACE TEST FAILED: no whitespace")

        str = '     '
        CALL RemoveWhitespace(str)
        CALL FTAssert(LEN_TRIM(str) == 0,"WHITESPACE TEST FAILED: all whitespace")

      END SUBROUTINE test_RemoveWhitespace

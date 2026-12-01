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
!      HOQMesh.f90
!      Created: May 12, 2021 at 1:47 PM
!      By: David Kopriva
!
!////////////////////////////////////////////////////////////////////////
!
   Module HOHQMeshModule
      USE MeshProjectClass
      USE FTTimerClass
      USE MeshGenerationMethods
      USE MeshOutputMethods
      USE FTTimerClass
      USE MeshCleaner
      USE MeshQualityAnalysisClass
      USE MeshController3D
      USE MeshOutputMethods3D
      USE ControlFileReaderClass
      USE FTValueDictionaryClass
      USE BoundaryErrorModule
      IMPLICIT NONE
!
!-------------------------------------------------------------------
!                Main entry for running HOHQMesh
!-------------------------------------------------------------------
!
!  ========
   CONTAINS
!  ========
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE HOHQMesh(projectDict, project, stats, didGenerate3DMesh, test)
         IMPLICIT NONE
!
!        ---------
!        Arguments
!        ---------
!
         CLASS( MeshProject )  , POINTER                      :: project           ! Input and output. Release when done
         TYPE( MeshStatistics )                 , INTENT(OUT) :: stats             ! Output
         LOGICAL                                , INTENT(IN)  :: test              ! Input
         LOGICAL                                , INTENT(OUT) :: didGenerate3DMesh ! Output
         TYPE (FTValueDictionary), POINTER                    :: projectDict       ! Input
!
!        ----
!        File
!        ----
!
         INTEGER, EXTERNAL                       :: StdInFileUnitCopy, UnusedUnit
!
!        -----
!        Other
!        -----
!
         LOGICAL          :: shouldGenerate3D  = .FALSE.
         INTEGER          :: errorCode         =  NONE
         INTEGER          :: k
         TYPE(FTTimer)    :: stopWatch

         CHARACTER(LEN=16)                       :: namesFmt = "(   7A16 )"
         CHARACTER(LEN=16)                       :: valuesFmt = '(  7F16.3)'
         CHARACTER(LEN=16)                       :: numb = "9"

         CLASS(FTObject)         , POINTER :: obj
         TYPE (FTValueDictionary), POINTER :: modelDict, controlDict
         CLASS(SMCurve)          , POINTER :: symmetryCurve => NULL()
         CLASS(SMCurve)          , POINTER :: boundaryCurve => NULL()

         CHARACTER(LEN=SM_CURVE_NAME_LENGTH) :: str
!
!        -----------------------------------------------------
!        Initialize the project and check the integrity of the
!        control file
!        -----------------------------------------------------
!
         CALL project % initWithDictionary( projectDict )
         CALL trapExceptions !Abort on fatal exceptions

         obj              => projectDict % objectForKey(key = "CONTROL_INPUT")
         controlDict      => valueDictionaryFromObject(obj)

         shouldGenerate3D = shouldGenerate3DMesh(controlDict = controlDict)
         IF ( shouldGenerate3D )     THEN
            obj            => projectDict % objectForKey(key = "MODEL")
            modelDict      => valueDictionaryFromObject(obj)
            CALL Check3DMeshParametersIntegrity(controlDict, modelDict)
         END IF
         CALL trapExceptions !Abort on fatal exceptions
!
!        -----------------
!        Generate the mesh
!        -----------------
!
         CALL stopWatch % start()

            CALL GenerateQuadMesh(project, errorCode)
            CALL ReportMeshGenerationFailure(errorCode)
            symmetryCurve => project % model % symmetryCurve()
            IF ( ASSOCIATED(symmetryCurve) ) CALL MakeMeshSymmetric(project, symmetryCurve)

         CALL stopwatch % stop()
!
!        -----------------------
!        2D Mesh generation done
!        -----------------------
!
         CALL trapExceptions !Abort on fatal exceptions
         IF(PrintMessage) PRINT *, "Mesh generated"
!
!        ------------------------------------------------------------------------------
!        The following was implemented early on because duplicate nodes were appearing.
!        Over the years, this has not been an issue, and this procedure can probably
!        be eliminated.
!        ------------------------------------------------------------------------------
!
         CALL CheckMeshForDuplicateNodes(project % mesh)
!
!        -----------------------------
!        Gather and publish statistics
!        -----------------------------
!
         IF(.NOT.test)     THEN
            PRINT *, " "
            PRINT *, "*******************"
            PRINT *, "2D Mesh Statistics:"
            PRINT *, "*******************"
            PRINT *, "   Total time             = ", stopWatch % elapsedTime(TC_SECONDS)
            PRINT *, "   Number of nodes        = ", project % mesh % nodes    % COUNT()
            PRINT *, "   Number of Edges        = ", project % mesh % edges    % COUNT()
            PRINT *, "   Number of Elements     = ", project % mesh % elements % COUNT()
            PRINT *, "   Number of Subdivisions = ", project % numberOfLevelsUsed
         END IF
!
!        ---------------------------------
!        Write averages to standard output
!        ---------------------------------
!
         CALL ComputeMeshQualityStatistics( stats = stats, mesh  = project % mesh)

         IF(.NOT.test)     THEN
            WRITE(numb,FMT='(I3)') SIZE(stats % avgValues)
            namesFmt  = "(7A16)"
            valuesFmt = "(A16," // TRIM(numb) // "(F16.8))"

            PRINT *, " "
            PRINT *, "Mesh Quality:"
            WRITE(6,namesFmt) "Measure", "Minimum", "Maximum", "Average", "Acceptable Low", "Acceptable High", "Reference"
            DO k = 1, SIZE(measureNames)
               WRITE(6,valuesFmt) TRIM(measureNames(k)), stats % minValues(k), stats % maxValues(k), stats % avgValues(k),&
                                       acceptableLow(k), acceptableHigh(k), refValues(k)
            END DO
            PRINT *, " "

         END IF
!
!        ------------------------------------------------------------
!        Report the boundary errors computed with the approximations.
!        The file of errors (WriteBoundaryErrors) is written by the
!        caller with the other output files, after any -path has been
!        added to their names
!        ------------------------------------------------------------
!
         IF ( .NOT.test )     THEN
            IF ( ALLOCATED(project % L2ErrorMax) )     THEN
               PRINT *, "Boundary Error Quality:"
               WRITE(6,"(A32,4x,A12,A16)") "Boundary Name", "Max L2 Error", "Max H1 Error"
               DO k = 1, SIZE(project % L2ErrorMax)
                  obj => project % model % allChains(k) % object
                  CALL castToSMCurve(obj,boundaryCurve)
                  str = boundaryCurve % curveName()
                  WRITE(6,"(A32, 2(1PE16.8))") TRIM(str), project % L2ErrorMax(k), project % H1ErrorMax(k)
               END DO
               PRINT *, " "
            END IF
         END IF
!
!        -----------------------------------------------
!        Perform transformations on 2D mesh if requested
!        -----------------------------------------------
!
         CALL Perform2DMeshTransformations(project)
!
!        -----------------------------------------
!        Generate a 3D Extrusion mesh if requested
!        -----------------------------------------
!
         didGenerate3DMesh = .FALSE.
         IF ( shouldGenerate3D )     THEN
            IF(printMessage) PRINT *, "Sweeping quad mesh to Hex mesh..."

            CALL stopWatch % start()
               CALL generate3DMesh( controlDict, project )
            CALL stopWatch % stop()

            CALL trapExceptions !Aborts on fatal exceptions
            didGenerate3DMesh = .TRUE.

            IF ( didGenerate3DMesh )     THEN
               IF(printMessage) PRINT *, "Hex mesh generated"
!
!              -----------------------------
!              Gather and publish statistics
!              -----------------------------
!
               CALL ComputeMeshQualityStatistics( stats = stats, mesh  = project % hexMesh)
               IF(.NOT.test)     THEN
                  PRINT *, "*******************"
                  PRINT *, "3D Mesh Statistics:"
                  PRINT *, "*******************"
                  PRINT *, "    Total time         = ", stopWatch % elapsedTime(TC_SECONDS)
                  PRINT *, "    Number of nodes    = ", SIZE(project % hexMesh % nodes)
                  PRINT *, "    Number of Elements = ", SIZE(project % hexMesh % elements)
                  PRINT *

                  WRITE(numb,FMT='(I3)') SIZE(stats % avgValues)
                  namesFmt  = "(7A16)"
                  valuesFmt = "(A16," // TRIM(numb) // "(F16.8))"

                  PRINT *, "Mesh Quality:"
                  WRITE(6,namesFmt) "Measure", "Minimum", "Maximum", "Average", "Acceptable Low", "Acceptable High", "Reference"
                  DO k = 1, SIZE(shapeMeasureNames3D)
                     WRITE(6,valuesFmt) TRIM(shapeMeasureNames3D(k)), stats % minValues(k), &
                                             stats % maxValues(k), stats % avgValues(k),&
                                             acceptableLow3D(k), acceptableHigh3D(k), refValues3D(k)
                  END DO
                  PRINT *
               END IF
            ELSE
               IF(printMessage) PRINT *, "Hex mesh generation failed"
            END IF
         END IF

      END SUBROUTINE HOHQMesh
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE ReadControlFile(controlFileName, projectDict)
         USE, INTRINSIC :: iso_fortran_env, only : stderr => ERROR_UNIT
         IMPLICIT NONE
!
!        ---------
!        Arguments
!        ---------
!
         CHARACTER(LEN=*)       , INTENT(IN)  :: controlFileName ! Input
         TYPE(FTValueDictionary), POINTER     :: projectDict     ! Output, retained
!
!        ---------------
!        Local variables
!        ---------------
!
         INTEGER                                 :: fUnit, ios
         INTEGER, EXTERNAL                       :: StdInFileUnitCopy, UnusedUnit
         TYPE(ControlFileReader)                 :: cfReader

         CHARACTER(LEN=DEFAULT_FILE_PATH_LENGTH) :: str

         CALL cfReader % init()
!
         ios = 0
         str = controlFileName
         CALL toLower(str)
         IF ( str == "none" )     THEN
            fUnit   = StdInFileUnitCopy( )
         ELSE
            fUnit = UnusedUnit()
            OPEN(UNIT = fUnit, FILE = controlFileName, STATUS = "OLD",  IOSTAT = ios)
            IF(ios /= 0)  fUnit = NONE
         END IF

         IF ( ios == 0 )     THEN
            CALL cfReader % importFromControlFile(fileUnit = fUnit)
         ELSE
            WRITE(stderr,*)  "Unable to open input file: ", TRIM(controlFileName)
            ERROR STOP "Unable to open input file"
         END IF
         CLOSE(fUnit)

         projectDict => cfReader % controlDict
         CALL projectDict % retain()
         CALL destructControlFileReader(cfReader)

      END SUBROUTINE ReadControlFile
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE WritePlotFile(project, didGenerate3DMesh)
         IMPLICIT NONE
!
!        ---------
!        Arguments
!        ---------
!
         CLASS( MeshProject ), POINTER :: project ! Input
         LOGICAL                       :: didGenerate3DMesh
!
!        ---------------
!        Local variables
!        ---------------
!
         CHARACTER(LEN=DEFAULT_FILE_PATH_LENGTH) :: str

         str = project % runParams % plotFileName
         CALL toLower(str)

         IF( str /= "none" )     THEN
            IF( PrintMessage ) PRINT *, "Writing tecplot file..."

               IF ( didGenerate3DMesh )     THEN

                  IF ( project % runParams % plotFileFormat == SKELETON_FORMAT )     THEN
                     CALL WriteHex8SkeletonToTecplot( project % hexMesh, &
                                                      fName = project % runParams % plotFileName)
                  ELSE
                     CALL WriteHex8MeshToTecplot(hex8Mesh = project % hexMesh, &
                                                 fName    = project % runParams % plotFileName, &
                                                 N        = project % runParams % polynomialOrder)
                  END IF

               ELSE

                  IF ( project % runParams % plotFileFormat == SKELETON_FORMAT )     THEN
                     CALL WriteSkeletonToTecplot( project % mesh, project % runParams % plotFileName )
                  ELSE
                     CALL WriteSEMMeshToTecplot(mesh  = project % mesh, &
                                                fName = project % runParams % plotFileName, &
                                                N     = project % runParams % polynomialOrder )
                  END IF

               END IF
            IF( PrintMessage ) PRINT *, "Tecplot file written"
         END IF

      END SUBROUTINE WritePlotFile
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE WriteMeshFile(project, didGenerate3DMesh)
         IMPLICIT NONE
!
!        ---------
!        Arguments
!        ---------
!
         CLASS( MeshProject ), POINTER :: project ! Input
         LOGICAL                       :: didGenerate3DMesh
!
!        ---------------
!        Local variables
!        ---------------
!
         CHARACTER(LEN=DEFAULT_FILE_PATH_LENGTH) :: str

         str = project % runParams % MeshFileName
         CALL toLower(str)

         IF( str /= "none" )     THEN
            IF( PrintMessage ) PRINT *, "Writing mesh file..."

            IF ( project % runParams % meshFileFormat == BASIC_MESH_FORMAT )     THEN
               PRINT *, "*** BSC Format needs to be implemented ***"
            ELSE IF ( project % runParams % meshFileFormat == ABAQUS )    THEN
               IF ( didGenerate3DMesh )     THEN
                  CALL WriteABAQUSHexMeshFile(mesh    = project % hexMesh,&
                                              fName   = project % runParams % MeshFileName,&
                                              N       = project % runParams % polynomialOrder )
               ELSE
                  CALL WriteABAQUSMeshFile( project % mesh, project % runParams % MeshFileName, &
                                            project % runParams % polynomialOrder )
               END IF
            ELSE
               IF ( didGenerate3DMesh )     THEN
                  CALL WriteISMHexMeshFile(mesh    = project % hexMesh,&
                                           fName   = project % runParams % MeshFileName,    &
                                           N       = project % runParams % polynomialOrder, &
                                           version = project % runParams % meshFileFormat , &
                                           materialNameForID = project % mesh % materialNameForID)
               ELSE
                  CALL WriteISMMeshFile( project % mesh, project % runParams % MeshFileName, &
                                         project % runParams % polynomialOrder, &
                                         project % runParams % meshFileFormat )
               END IF
            END IF
            IF( PrintMessage ) PRINT *, "Mesh file written."

         END IF

      END SUBROUTINE WriteMeshFile

!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE ReportMeshGenerationFailure( errorCode )
         USE ErrorTypesModule
         IMPLICIT NONE
!
!        -------------------------------------------------------------
!        GenerateQuadMesh retries once with a smaller background grid
!        before giving up. If it still returns an error, post a fatal error
!        (attempting) to explain what went wrong instead of continuing
!        with a mesh that is not valid.
!        -------------------------------------------------------------
!
         INTEGER :: errorCode
         CHARACTER(LEN=ERROR_EXCEPTION_MSG_LENGTH) :: msg

         IF ( errorCode == A_OK_ERROR_CODE )     RETURN

         SELECT CASE ( errorCode )
            CASE ( BOUNDARY_TOUCHES_BOX_ERROR_CODE )
               msg = "An inner or interface boundary is too close to the background grid box. "// &
                     "It must be at least one background grid cell away from the box. "// &
                     "Use a smaller background grid size (dx) or enlarge the box."
            CASE ( BOUNDARY_LOOP_OPEN_ERROR_CODE )
               msg = "The mesh boundary edges along a boundary curve do not form a closed loop. "// &
                     "This happens where two boundary curves are closer than about one background "// &
                     "grid cell. Use a smaller background grid size or refinement regions."
            CASE ( CRACK_PAVING_ERROR_CODE )
               msg = "Paving around a crack failed. A crack must be "// &
                     "longer than and at least two background grid cells away from the box and other "// &
                     "curves. Use a smaller background grid size or refinement regions."
            CASE ( CURVE_NOT_FOUND_ERROR_CODE )
               msg = "A boundary edge could not be associated with a boundary curve. "// &
                     "Try a smaller background grid size or refinement regions. "// &
                     "Run again with -verbose for details."
            CASE DEFAULT
               WRITE(msg,'(A,I0,A)') "Mesh generation failed with error code ", errorCode, &
                                     ". Run again with -verbose for details."
         END SELECT

         CALL ThrowErrorExceptionOfType(poster = "GenerateQuadMesh", msg = msg, typ = FT_ERROR_FATAL)

      END SUBROUTINE ReportMeshGenerationFailure
   END Module HOHQMeshModule

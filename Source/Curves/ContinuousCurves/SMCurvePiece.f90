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
!
!////////////////////////////////////////////////////////////////////////
!
!      SMCurvePiece.f90
!
!////////////////////////////////////////////////////////////////////////
!
!     ------------------------------------------------------------------
!     A piece of a curve: the part of the original curve between the
!     parameters t0 and t1, with t0 > t1 for a piece traversed backwards.
!     The position at s in [0,1] is the position of the original at
!     t0 + s*(t1 - t0), plus a correction that varies linearly from
!     dStart at s = 0 to dEnd at s = 1. The correction moves the ends of
!     the piece, e.g. to make a crack that ends close to another crack end
!     exactly on it. It is zero otherwise.
!
!     The cracks of the model (the CRACK_BOUNDARIES block) are closed chains of the
!     pieces of their curves, which go along each piece once in each
!     direction (see ConstructCrackNetworks in SMModel.f90). The piece
!     has its own name and id, and shares the original, which it retains.
!     ------------------------------------------------------------------
!
      Module SMCurvePieceClass
      USE SMCurveClass
      USE SMConstants
      USE FTObjectClass
      IMPLICIT NONE
!
!     ---------------------
!     Class type definition
!     ---------------------
!
      TYPE, EXTENDS(SMCurve) :: SMCurvePiece
         CLASS(SMCurve), POINTER :: original => NULL()
         REAL(KIND=RP)           :: t0, t1
         REAL(KIND=RP)           :: dStart(3), dEnd(3)
!
!        ========
         CONTAINS
!        ========
!
         PROCEDURE :: initWithCurvePiece     => initCurvePiece
         FINAL     :: destructCurvePiece
         PROCEDURE :: positionAt             => positionOnCurvePieceAt
         PROCEDURE :: tangentAt              => tangentOnCurvePieceAt
         PROCEDURE :: derivativeAt           => derivativeOnCurvePieceAt
         PROCEDURE :: secondDerivativeAt     => secondDerivativeOnCurvePieceAt
         PROCEDURE :: printDescription       => printCurvePieceDescription
         PROCEDURE :: className              => curvePieceClassName
      END TYPE SMCurvePiece

      CHARACTER(LEN=CLASS_NAME_CHARACTER_LENGTH), PARAMETER :: SM_CURVE_PIECE_CLASS_NAME = "CurvePiece"
!
!     ========
      CONTAINS
!     ========
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE initCurvePiece( self, original, t0, t1, xStart, xEnd, cName, id )
         IMPLICIT NONE
!
!        ---------------------------------------------------------------
!        The piece of original from t0 to t1, moved so that it starts at
!        xStart and ends at xEnd
!        ---------------------------------------------------------------
!
         CLASS(SMCurvePiece)     :: self
         CLASS(SMCurve), POINTER :: original
         REAL(KIND=RP)           :: t0, t1
         REAL(KIND=RP)           :: xStart(3), xEnd(3)
         CHARACTER(LEN=*)        :: cName
         INTEGER                 :: id
         CLASS(FTObject), POINTER :: obj

         CALL self % SMCurve % initWithNameAndID(cName,id)
         self % original => original
         obj => original
         CALL obj % retain()
         self % t0     = t0
         self % t1     = t1
         self % dStart = xStart - original % positionAt(t0)
         self % dEnd   = xEnd   - original % positionAt(t1)
      END SUBROUTINE initCurvePiece
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE destructCurvePiece(self)
         IMPLICIT NONE
         TYPE(SMCurvePiece)       :: self
         CLASS(FTObject), POINTER :: obj
         IF ( ASSOCIATED(self % original) )     THEN
            obj => self % original
            CALL release(obj)
            self % original => NULL()
         END IF
      END SUBROUTINE destructCurvePiece
!
!////////////////////////////////////////////////////////////////////////
!
      FUNCTION positionOnCurvePieceAt(self,t)  RESULT(x)
         IMPLICIT NONE
         CLASS(SMCurvePiece) :: self
         REAL(KIND=RP)       :: t
         REAL(KIND=RP)       :: x(3)
         IF ( t <= 0.0_RP )     THEN
            x = self % original % positionAt(self % t0) + self % dStart
         ELSE IF ( t >= 1.0_RP )     THEN
            x = self % original % positionAt(self % t1) + self % dEnd
         ELSE
            x = self % original % positionAt(self % t0 + t*(self % t1 - self % t0)) &
                + (1.0_RP - t)*self % dStart + t*self % dEnd
         END IF
      END FUNCTION positionOnCurvePieceAt
!
!////////////////////////////////////////////////////////////////////////
!
      FUNCTION derivativeOnCurvePieceAt(self,t)  RESULT(x)
         IMPLICIT NONE
         CLASS(SMCurvePiece) :: self
         REAL(KIND=RP)       :: t
         REAL(KIND=RP)       :: x(3)
         REAL(KIND=RP)       :: tt
         tt = self % t0 + MAX(0.0_RP, MIN(1.0_RP, t))*(self % t1 - self % t0)
         x  = (self % t1 - self % t0)*self % original % derivativeAt(tt) + self % dEnd - self % dStart
      END FUNCTION derivativeOnCurvePieceAt
!
!////////////////////////////////////////////////////////////////////////
!
      FUNCTION tangentOnCurvePieceAt(self,t)  RESULT(x)
         IMPLICIT NONE
         CLASS(SMCurvePiece) :: self
         REAL(KIND=RP)       :: t
         REAL(KIND=RP)       :: x(3)
         x = self % derivativeAt(t)
         x = x/NORM2(x)
      END FUNCTION tangentOnCurvePieceAt
!
!////////////////////////////////////////////////////////////////////////
!
      FUNCTION secondDerivativeOnCurvePieceAt(self,t)  RESULT(x)
         IMPLICIT NONE
         CLASS(SMCurvePiece) :: self
         REAL(KIND=RP)       :: t
         REAL(KIND=RP)       :: x(3)
         REAL(KIND=RP)       :: tt
         tt = self % t0 + MAX(0.0_RP, MIN(1.0_RP, t))*(self % t1 - self % t0)
         x  = (self % t1 - self % t0)**2*self % original % secondDerivativeAt(tt)
      END FUNCTION secondDerivativeOnCurvePieceAt
!
!////////////////////////////////////////////////////////////////////////
!
      SUBROUTINE printCurvePieceDescription(self,iUnit)
         IMPLICIT NONE
         CLASS(SMCurvePiece) :: self
         INTEGER             :: iUnit
         WRITE(iUnit,*) "Piece ", TRIM(self % curveName()), " of ", TRIM(self % original % curveName()), &
                        " from t = ", self % t0, " to ", self % t1
      END SUBROUTINE printCurvePieceDescription
!
!////////////////////////////////////////////////////////////////////////
!
      FUNCTION curvePieceClassName(self)  RESULT(s)
         IMPLICIT NONE
         CLASS(SMCurvePiece)                        :: self
         CHARACTER(LEN=CLASS_NAME_CHARACTER_LENGTH) :: s
         s = SM_CURVE_PIECE_CLASS_NAME
         IF( self % refCount() >= 0 ) CONTINUE
      END FUNCTION curvePieceClassName

      END Module SMCurvePieceClass

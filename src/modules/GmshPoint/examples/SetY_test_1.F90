!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: SetY changes only the y coordinate of a Gmsh point

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GmshPoint_Class, ONLY: GmshPoint_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(GmshPoint_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(x=1.0_DFP, y=2.0_DFP, z=3.0_DFP, &
                  meshSize=0.5_DFP, indx=4)

! Test 1: y changes
BLOCK
  CALL obj%SetY(y=10.0_DFP)
  CALL OK(ABS(obj%GetY() - 10.0_DFP) .LT. tol, "SetY: y")
END BLOCK

! Test 2: the other coordinates do not change
BLOCK
  CALL OK(ABS(obj%GetX() - 1.0_DFP) .LT. tol, "SetY: x unchanged")
  CALL OK(ABS(obj%GetZ() - 3.0_DFP) .LT. tol, "SetY: z unchanged")
END BLOCK

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: SetZ changes only the z coordinate of a Gmsh point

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

! Test 1: z changes
BLOCK
  CALL obj%SetZ(z=0.0_DFP)
  CALL OK(ABS(obj%GetZ()) .LT. tol, "SetZ: z")
END BLOCK

! Test 2: the other coordinates do not change
BLOCK
  CALL OK(ABS(obj%GetX() - 1.0_DFP) .LT. tol, "SetZ: x unchanged")
  CALL OK(ABS(obj%GetY() - 2.0_DFP) .LT. tol, "SetZ: y unchanged")
END BLOCK

END PROGRAM main

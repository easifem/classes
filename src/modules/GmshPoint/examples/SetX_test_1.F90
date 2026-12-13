!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: SetX changes only the x coordinate of a Gmsh point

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

! Test 1: x changes
BLOCK
  CALL obj%SetX(x=-4.5_DFP)
  CALL OK(ABS(obj%GetX() + 4.5_DFP) .LT. tol, "SetX: x")
END BLOCK

! Test 2: the other values do not change
BLOCK
  CALL OK(ABS(obj%GetY() - 2.0_DFP) .LT. tol, "SetX: y unchanged")
  CALL OK(ABS(obj%GetZ() - 3.0_DFP) .LT. tol, "SetX: z unchanged")
  CALL OK(ABS(obj%GetMeshSize() - 0.5_DFP) .LT. tol, &
          "SetX: meshSize unchanged")
  CALL OK(obj%GetIndx() .EQ. 4, "SetX: indx unchanged")
END BLOCK

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a Gmsh point and read it back with the getters
!
! A new point is at the origin with meshSize = 1 and indx = 1.
! Initiate sets all five values at once.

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

! Test 1: default values of a new point
BLOCK
  CALL OK(ABS(obj%GetX()) .LT. tol, "default x")
  CALL OK(ABS(obj%GetY()) .LT. tol, "default y")
  CALL OK(ABS(obj%GetZ()) .LT. tol, "default z")
  CALL OK(ABS(obj%GetMeshSize() - 1.0_DFP) .LT. tol, "default meshSize")
  CALL OK(obj%GetIndx() .EQ. 1, "default indx")
END BLOCK

CALL obj%Initiate(x=1.5_DFP, y=-2.0_DFP, z=0.25_DFP, &
                  meshSize=0.1_DFP, indx=7)

! Test 2: Initiate sets the coordinates
BLOCK
  CALL OK(ABS(obj%GetX() - 1.5_DFP) .LT. tol, "GetX")
  CALL OK(ABS(obj%GetY() + 2.0_DFP) .LT. tol, "GetY")
  CALL OK(ABS(obj%GetZ() - 0.25_DFP) .LT. tol, "GetZ")
END BLOCK

! Test 3: Initiate sets the mesh size and the tag
BLOCK
  CALL OK(ABS(obj%GetMeshSize() - 0.1_DFP) .LT. tol, "GetMeshSize")
  CALL OK(obj%GetIndx() .EQ. 7, "GetIndx")
END BLOCK

! Test 4: indx = 0 asks Gmsh to choose the tag later
BLOCK
  CALL obj%Initiate(x=0.0_DFP, y=0.0_DFP, z=0.0_DFP, &
                    meshSize=1.0_DFP, indx=0)
  CALL OK(obj%GetIndx() .EQ. 0, "indx = 0")
END BLOCK

END PROGRAM main

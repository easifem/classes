!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: SetMeshSize changes the target mesh size at a Gmsh point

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

! Test 1: meshSize changes
BLOCK
  CALL obj%SetMeshSize(meshSize=0.01_DFP)
  CALL OK(ABS(obj%GetMeshSize() - 0.01_DFP) .LT. tol, &
          "SetMeshSize: meshSize")
END BLOCK

! Test 2: coordinates and tag do not change
BLOCK
  CALL OK(ABS(obj%GetX() - 1.0_DFP) .LT. tol, "SetMeshSize: x unchanged")
  CALL OK(obj%GetIndx() .EQ. 4, "SetMeshSize: indx unchanged")
END BLOCK

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: SetIndx changes the Gmsh tag of a point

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

! Test 1: indx changes
BLOCK
  CALL obj%SetIndx(indx=12)
  CALL OK(obj%GetIndx() .EQ. 12, "SetIndx: indx")
END BLOCK

! Test 2: indx = 0 is allowed (Gmsh picks the tag)
BLOCK
  CALL obj%SetIndx(indx=0)
  CALL OK(obj%GetIndx() .EQ. 0, "SetIndx: zero")
END BLOCK

! Test 3: coordinates do not change
BLOCK
  CALL OK(ABS(obj%GetX() - 1.0_DFP) .LT. tol, "SetIndx: x unchanged")
  CALL OK(ABS(obj%GetMeshSize() - 0.5_DFP) .LT. tol, &
          "SetIndx: meshSize unchanged")
END BLOCK

END PROGRAM main

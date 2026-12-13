!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: SetIndx changes the Gmsh tag of a line

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GmshLine_Class, ONLY: GmshLine_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GmshLine_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(pointId=[1, 2], indx=4)

! Test 1: indx changes
BLOCK
  CALL obj%SetIndx(indx=9)
  CALL OK(obj%GetIndx() .EQ. 9, "SetIndx: indx")
END BLOCK

! Test 2: indx = 0 is allowed (Gmsh picks the tag)
BLOCK
  CALL obj%SetIndx(indx=0)
  CALL OK(obj%GetIndx() .EQ. 0, "SetIndx: zero")
END BLOCK

! Test 3: the end points do not change
BLOCK
  CALL OK(ALL(obj%GetPointId() .EQ. [1, 2]), &
          "SetIndx: pointId unchanged")
END BLOCK

END PROGRAM main

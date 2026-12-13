!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: SetPointId changes the end points of a Gmsh line

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GmshLine_Class, ONLY: GmshLine_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GmshLine_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(pointId=[1, 2], indx=4)

! Test 1: end points change
BLOCK
  CALL obj%SetPointId(pointId=[7, 6])
  CALL OK(ALL(obj%GetPointId() .EQ. [7, 6]), "SetPointId: pointId")
END BLOCK

! Test 2: the order of the end points is kept (it sets the direction)
BLOCK
  INTEGER(I4B) :: found(2)
  CALL obj%SetPointId(pointId=[6, 7])
  found = obj%GetPointId()
  CALL OK(found(1) .EQ. 6, "start point first")
  CALL OK(found(2) .EQ. 7, "end point second")
END BLOCK

! Test 3: the tag does not change
BLOCK
  CALL OK(obj%GetIndx() .EQ. 4, "SetPointId: indx unchanged")
END BLOCK

END PROGRAM main

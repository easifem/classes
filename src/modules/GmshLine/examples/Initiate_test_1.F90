!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a Gmsh line and read it back with the getters
!
! A line joins two Gmsh points given by their tags (pointId). indx is
! the tag of the line; a new line has pointId = [0, 0] and indx = 0.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GmshLine_Class, ONLY: GmshLine_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GmshLine_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: defaults of a new line
BLOCK
  CALL OK(ALL(obj%GetPointId() .EQ. [0, 0]), "default pointId")
  CALL OK(obj%GetIndx() .EQ. 0, "default indx")
END BLOCK

CALL obj%Initiate(pointId=[3, 8], indx=5)

! Test 2: Initiate sets the end points in order
BLOCK
  INTEGER(I4B) :: found(2)
  found = obj%GetPointId()
  CALL OK(ALL(found .EQ. [3, 8]), "GetPointId")
END BLOCK

! Test 3: Initiate sets the tag
BLOCK
  CALL OK(obj%GetIndx() .EQ. 5, "GetIndx")
END BLOCK

! Test 4: a second Initiate replaces both values
BLOCK
  CALL obj%Initiate(pointId=[1, 2], indx=0)
  CALL OK(ALL(obj%GetPointId() .EQ. [1, 2]), "re-Initiate: pointId")
  CALL OK(obj%GetIndx() .EQ. 0, "re-Initiate: indx")
END BLOCK

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set and get the tag of a Gmsh physical group
!
! A new object has indx = 0, which means "let Gmsh choose the tag" in
! CreateGmshModel. SetIndx changes indx; GetIndx returns it.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GmshPhysicalGroup_Class, ONLY: GmshPhysicalGroup_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GmshPhysicalGroup_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: the default tag is 0
BLOCK
  CALL OK(obj%GetIndx() .EQ. 0, "default indx is 0")
END BLOCK

! Test 2: SetIndx changes the tag
BLOCK
  CALL obj%SetIndx(indx=12)
  CALL OK(obj%GetIndx() .EQ. 12, "indx is 12")
  CALL obj%SetIndx(indx=0)
  CALL OK(obj%GetIndx() .EQ. 0, "indx back to 0")
END BLOCK

END PROGRAM main

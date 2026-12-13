!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set and get the name of a Gmsh physical group
!
! A new object has an empty name. SetName changes the name; GetName
! returns it with its exact length.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GmshPhysicalGroup_Class, ONLY: GmshPhysicalGroup_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GmshPhysicalGroup_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: the default name is empty
BLOCK
  CALL OK(LEN(obj%GetName()) .EQ. 0, "default name is empty")
END BLOCK

! Test 2: SetName changes the name
BLOCK
  CALL obj%SetName(name="inlet")
  CALL OK(obj%GetName() .EQ. "inlet", "name is inlet")
  CALL OK(LEN(obj%GetName()) .EQ. 5, "length of name is 5")
END BLOCK

! Test 3: a shorter name replaces a longer one
BLOCK
  CALL obj%SetName(name="top")
  CALL OK(obj%GetName() .EQ. "top", "name is top")
  CALL OK(LEN(obj%GetName()) .EQ. 3, "length of name is 3")
END BLOCK

END PROGRAM main

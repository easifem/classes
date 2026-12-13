!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a Gmsh physical group
!
! Initiate sets the dimension, the entity tags, the name and the tag
! of the physical group. A second call replaces all of them.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GmshPhysicalGroup_Class, ONLY: GmshPhysicalGroup_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GmshPhysicalGroup_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: Initiate sets all fields
BLOCK
  CALL obj%Initiate(dim=2, tags=[1, 2, 3], name="domain", indx=10)
  CALL OK(obj%GetDim() .EQ. 2, "dim")
  CALL OK(obj%GetIndx() .EQ. 10, "indx")
  CALL OK(obj%GetName() .EQ. "domain", "name")
  CALL OK(ALL(obj%GetTags() .EQ. [1, 2, 3]), "tags")
END BLOCK

! Test 2: a second call replaces the fields, tags shrink
BLOCK
  INTEGER(I4B), ALLOCATABLE :: tags(:)
  CALL obj%Initiate(dim=1, tags=[7], name="left", indx=0)
  tags = obj%GetTags()
  CALL OK(obj%GetDim() .EQ. 1, "again: dim")
  CALL OK(obj%GetIndx() .EQ. 0, "again: indx")
  CALL OK(obj%GetName() .EQ. "left", "again: name")
  CALL OK(SIZE(tags) .EQ. 1, "again: size of tags")
  CALL OK(tags(1) .EQ. 7, "again: tags")
END BLOCK

END PROGRAM main

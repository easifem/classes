!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set and get the entity tags of a Gmsh physical group
!
! A new object has no tags: GetTags returns a vector of size 0.
! SetTags stores a copy of the tags; GetTags returns them.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GmshPhysicalGroup_Class, ONLY: GmshPhysicalGroup_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GmshPhysicalGroup_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: a new object has no tags
BLOCK
  INTEGER(I4B), ALLOCATABLE :: tags(:)
  tags = obj%GetTags()
  CALL OK(ALLOCATED(tags), "default: allocated")
  CALL OK(SIZE(tags) .EQ. 0, "default: size 0")
END BLOCK

! Test 2: SetTags stores the tags
BLOCK
  CALL obj%SetTags(tags=[3, 1, 2])
  CALL OK(SIZE(obj%GetTags()) .EQ. 3, "size 3")
  CALL OK(ALL(obj%GetTags() .EQ. [3, 1, 2]), "tags in order")
END BLOCK

! Test 3: a longer vector replaces a shorter one
BLOCK
  CALL obj%SetTags(tags=[1, 2, 3, 4, 5])
  CALL OK(ALL(obj%GetTags() .EQ. [1, 2, 3, 4, 5]), "five tags")
END BLOCK

! Test 4: an empty vector removes all tags
BLOCK
  INTEGER(I4B) :: empty(0)
  CALL obj%SetTags(tags=empty)
  CALL OK(SIZE(obj%GetTags()) .EQ. 0, "empty: size 0")
END BLOCK

END PROGRAM main

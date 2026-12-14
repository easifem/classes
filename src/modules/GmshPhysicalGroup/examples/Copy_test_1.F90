!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Copy a Gmsh physical group
!
! Copy(obj2) makes obj a deep copy of obj2: changing obj2 afterwards
! does not change obj.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GmshPhysicalGroup_Class, ONLY: GmshPhysicalGroup_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GmshPhysicalGroup_) :: obj, obj2

CALL e%SetQuietMode(math%yes)

CALL obj2%Initiate(dim=2, tags=[4, 8], name="domain", indx=9)

! Test 1: Copy copies all fields
BLOCK
  CALL obj%Copy(obj2=obj2)
  CALL OK(obj%GetDim() .EQ. 2, "dim")
  CALL OK(obj%GetIndx() .EQ. 9, "indx")
  CALL OK(obj%GetName() .EQ. "domain", "name")
  CALL OK(ALL(obj%GetTags() .EQ. [4, 8]), "tags")
END BLOCK

! Test 2: the copy is deep
BLOCK
  CALL obj2%SetTags(tags=[1])
  CALL obj2%SetName(name="other")
  CALL OK(ALL(obj%GetTags() .EQ. [4, 8]), "deep: tags kept")
  CALL OK(obj%GetName() .EQ. "domain", "deep: name kept")
END BLOCK

! Test 3: copying an object without tags gives no tags
BLOCK
  TYPE(GmshPhysicalGroup_) :: empty
  INTEGER(I4B), ALLOCATABLE :: tags(:)
  CALL obj%Copy(obj2=empty)
  tags = obj%GetTags()
  CALL OK(SIZE(tags) .EQ. 0, "empty: no tags")
  CALL OK(obj%GetDim() .EQ. 0, "empty: dim 0")
  CALL OK(obj%GetIndx() .EQ. 0, "empty: indx 0")
END BLOCK

END PROGRAM main

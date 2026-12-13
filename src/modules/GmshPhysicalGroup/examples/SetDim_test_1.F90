!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set and get the dimension of a Gmsh physical group
!
! A new object has dim = 0. SetDim changes dim; GetDim returns it.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GmshPhysicalGroup_Class, ONLY: GmshPhysicalGroup_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GmshPhysicalGroup_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: the default dimension is 0
BLOCK
  CALL OK(obj%GetDim() .EQ. 0, "default dim is 0")
END BLOCK

! Test 2: SetDim changes the dimension
BLOCK
  CALL obj%SetDim(dim=3)
  CALL OK(obj%GetDim() .EQ. 3, "dim is 3")
  CALL obj%SetDim(dim=1)
  CALL OK(obj%GetDim() .EQ. 1, "dim is 1")
END BLOCK

! Test 3: SetDim does not change the other fields
BLOCK
  CALL obj%Initiate(dim=2, tags=[4, 5], name="a", indx=6)
  CALL obj%SetDim(dim=1)
  CALL OK(obj%GetIndx() .EQ. 6, "indx unchanged")
  CALL OK(obj%GetName() .EQ. "a", "name unchanged")
  CALL OK(ALL(obj%GetTags() .EQ. [4, 5]), "tags unchanged")
END BLOCK

END PROGRAM main

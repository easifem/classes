!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set and get the element type of an entity
!
! SetElemType stores the gmsh element type of the elements of an
! entity. GetElemType returns it. A new entity has type 0.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE mshEntity_Class, ONLY: mshEntity_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(mshEntity_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: a new entity has element type 0
BLOCK
  CALL OK(obj%GetElemType() .EQ. 0, "GetElemType: default is 0")
END BLOCK

! Test 2: set the type of a 3-node triangle (gmsh type 2)
BLOCK
  CALL obj%SetElemType(2)
  CALL OK(obj%GetElemType() .EQ. 2, "GetElemType: triangle")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main

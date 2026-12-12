!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set and get the element numbers of an entity
!
! SetElemNumber stores the element numbers of an entity.
! GetElemNumber returns them, and GetTotalElements returns how many
! there are. A new entity has no elements.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE mshEntity_Class, ONLY: mshEntity_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(mshEntity_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: a new entity has no elements
BLOCK
  CALL OK(obj%GetTotalElements() .EQ. 0, "GetTotalElements: 0")
  CALL OK(SIZE(obj%GetElemNumber()) .EQ. 0, "GetElemNumber: empty")
END BLOCK

! Test 2: set two element numbers
BLOCK
  CALL obj%SetElemNumber([11, 12])
  CALL OK(obj%GetTotalElements() .EQ. 2, "GetTotalElements: 2")
  CALL OK(ALL(obj%GetElemNumber() .EQ. [11, 12]), &
          "GetElemNumber: values")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main

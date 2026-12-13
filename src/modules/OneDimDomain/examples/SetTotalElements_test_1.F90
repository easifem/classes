!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the number of elements of a OneDimDomain
!
! SetTotalElements only stores the number of elements. It does not
! change the number of nodes; set that with SetTotalNodes.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE OneDimDomain_Class, ONLY: OneDimDomain_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimDomain_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: a new object has no elements
BLOCK
  CALL OK(obj%GetTotalElements() .EQ. 0, "SetTotalElements: default")
END BLOCK

! Test 2: the value is stored, totalNodes is not changed
BLOCK
  CALL obj%SetTotalElements(totalElements=6)
  CALL OK(obj%GetTotalElements() .EQ. 6, "SetTotalElements: value")
  CALL OK(obj%GetTotalNodes() .EQ. 0, &
          "SetTotalElements: totalNodes unchanged")
END BLOCK

END PROGRAM main

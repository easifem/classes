!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the number of nodes of a OneDimDomain
!
! SetTotalNodes only stores the number of nodes. It does not change
! the number of elements or the node coordinates.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE OneDimDomain_Class, ONLY: OneDimDomain_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimDomain_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: a new object has no nodes
BLOCK
  CALL OK(obj%GetTotalNodes() .EQ. 0, "SetTotalNodes: default")
END BLOCK

! Test 2: the value is stored, totalElements is not changed
BLOCK
  CALL obj%SetTotalNodes(totalNodes=7)
  CALL OK(obj%GetTotalNodes() .EQ. 7, "SetTotalNodes: value")
  CALL OK(obj%GetTotalElements() .EQ. 0, &
          "SetTotalNodes: totalElements unchanged")
END BLOCK

END PROGRAM main

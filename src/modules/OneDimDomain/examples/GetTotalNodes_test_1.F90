!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the number of nodes of a OneDimDomain
!
! GetTotalNodes returns the number of nodes. After Initiate it is one
! more than the number of elements.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE OneDimDomain_Class, ONLY: OneDimDomain_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: totalNodes = totalElements + 1
BLOCK
  TYPE(OneDimDomain_) :: obj
  CALL obj%Initiate(domain=[0.0_DFP, 1.0_DFP], totalElements=10)
  CALL OK(obj%GetTotalNodes() .EQ. 11, "GetTotalNodes: 10 elements")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: one element has two nodes
BLOCK
  TYPE(OneDimDomain_) :: obj
  CALL obj%Initiate(domain=[0.0_DFP, 1.0_DFP], totalElements=1)
  CALL OK(obj%GetTotalNodes() .EQ. 2, "GetTotalNodes: 1 element")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main

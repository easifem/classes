!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the number of vertex nodes of a OneDimDomain
!
! Each element of a OneDimDomain is a line with two vertex nodes, so
! the number of vertex nodes equals the number of nodes.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE OneDimDomain_Class, ONLY: OneDimDomain_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimDomain_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(domain=[0.0_DFP, 1.0_DFP], totalElements=7)

! Test 1: vertex nodes = totalElements + 1
BLOCK
  CALL OK(obj%GetTotalVertexNodes() .EQ. 8, "GetTotalVertexNodes: value")
END BLOCK

! Test 2: vertex nodes = totalNodes
BLOCK
  CALL OK(obj%GetTotalVertexNodes() .EQ. obj%GetTotalNodes(), &
          "GetTotalVertexNodes: equals totalNodes")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main

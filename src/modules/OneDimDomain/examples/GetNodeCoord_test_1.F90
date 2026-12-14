!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the coordinate of a node of a OneDimDomain
!
! GetNodeCoord returns the x coordinate of node globalNode.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE OneDimDomain_Class, ONLY: OneDimDomain_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: uniform elements on [1, 3]
BLOCK
  TYPE(OneDimDomain_) :: obj
  CALL obj%Initiate(domain=[1.0_DFP, 3.0_DFP], totalElements=4)
  CALL OK(ABS(obj%GetNodeCoord(globalNode=1) - 1.0_DFP) .LT. tol, &
          "GetNodeCoord: first node")
  CALL OK(ABS(obj%GetNodeCoord(globalNode=2) - 1.5_DFP) .LT. tol, &
          "GetNodeCoord: node 2")
  CALL OK(ABS(obj%GetNodeCoord(globalNode=5, islocal=math%yes) &
              - 3.0_DFP) .LT. tol, "GetNodeCoord: last node")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: one length per element
BLOCK
  TYPE(OneDimDomain_) :: obj
  CALL obj%Initiate(domain=[0.0_DFP, 2.0_DFP], totalElements=3, &
                    elemLength=[0.5_DFP, 1.0_DFP, 0.5_DFP])
  CALL OK(ABS(obj%GetNodeCoord(globalNode=3) - 1.5_DFP) .LT. tol, &
          "GetNodeCoord: node 3")
  CALL OK(ABS(obj%GetNodeCoord(globalNode=4) - 2.0_DFP) .LT. tol, &
          "GetNodeCoord: node 4")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main

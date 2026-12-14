!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Compute the node coordinates of a OneDimDomain
!
! SetNodeCoord computes the node coordinates from the domain start,
! the number of nodes and the element lengths. This test builds an
! object with the setters and then calls SetNodeCoord.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE OneDimDomain_Class, ONLY: OneDimDomain_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(OneDimDomain_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%SetDomain(domain=[1.0_DFP, 4.0_DFP])
CALL obj%SetTotalElements(totalElements=3)
CALL obj%SetTotalNodes(totalNodes=4)
CALL obj%SetElemLength([0.5_DFP, 1.0_DFP, 1.5_DFP])
CALL obj%SetNodeCoord()

! Test 1: the nodes start at the domain start
BLOCK
  CALL OK(ABS(obj%GetNodeCoord(globalNode=1) - 1.0_DFP) .LT. tol, &
          "SetNodeCoord: first node")
END BLOCK

! Test 2: each node adds the length of the element before it
BLOCK
  REAL(DFP) :: want(4)
  INTEGER(I4B) :: ii
  LOGICAL(LGT) :: isok
  want = [1.0_DFP, 1.5_DFP, 2.5_DFP, 4.0_DFP]
  isok = .TRUE.
  DO ii = 1, 4
    isok = isok .AND. &
           ABS(obj%GetNodeCoord(globalNode=ii) - want(ii)) .LT. tol
  END DO
  CALL OK(isok, "SetNodeCoord: all nodes")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main

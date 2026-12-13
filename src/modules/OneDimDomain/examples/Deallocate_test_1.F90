!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate a OneDimDomain
!
! Deallocate sets the domain to zero and the numbers of elements and
! nodes to zero. A second Initiate after Deallocate works.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE OneDimDomain_Class, ONLY: OneDimDomain_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(OneDimDomain_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(domain=[1.0_DFP, 3.0_DFP], totalElements=4)

! Test 1: Deallocate resets the sizes and the domain
BLOCK
  REAL(DFP) :: dom(2)

  CALL obj%DEALLOCATE()
  dom = obj%GetDomain()
  CALL OK(obj%GetTotalElements() .EQ. 0, "Deallocate: totalElements")
  CALL OK(obj%GetTotalNodes() .EQ. 0, "Deallocate: totalNodes")
  CALL OK(ALL(ABS(dom) .LT. tol), "Deallocate: domain")
END BLOCK

! Test 2: Initiate again after Deallocate
BLOCK
  CALL obj%Initiate(domain=[0.0_DFP, 1.0_DFP], totalElements=2)
  CALL OK(obj%GetTotalNodes() .EQ. 3, "Deallocate: initiate again")
  CALL OK(ABS(obj%GetNodeCoord(globalNode=2) - 0.5_DFP) .LT. tol, &
          "Deallocate: node coordinate after initiate again")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main

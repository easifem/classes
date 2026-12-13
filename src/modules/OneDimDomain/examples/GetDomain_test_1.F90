!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the domain of a OneDimDomain
!
! GetDomain returns the start point and the end point of the domain.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE OneDimDomain_Class, ONLY: OneDimDomain_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: a new object has the domain [0, 0]
BLOCK
  TYPE(OneDimDomain_) :: obj
  REAL(DFP) :: dom(2)
  dom = obj%GetDomain()
  CALL OK(ALL(ABS(dom) .LT. tol), "GetDomain: default")
END BLOCK

! Test 2: the domain given to Initiate
BLOCK
  TYPE(OneDimDomain_) :: obj
  REAL(DFP) :: dom(2)
  CALL obj%Initiate(domain=[-2.0_DFP, 6.0_DFP], totalElements=8)
  dom = obj%GetDomain()
  CALL OK(ABS(dom(1) + 2.0_DFP) .LT. tol, "GetDomain: start point")
  CALL OK(ABS(dom(2) - 6.0_DFP) .LT. tol, "GetDomain: end point")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main

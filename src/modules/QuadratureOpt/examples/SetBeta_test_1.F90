!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the Jacobi parameter beta of a QuadratureOpt
!
! SetBeta sets beta of each direction. If isHomogeneous is true,
! beta(1) is used in all directions. Otherwise beta(i) sets direction
! i, and beta1, beta2, beta3 set one direction.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE QuadratureOpt_Class, ONLY: QuadratureOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: homogeneous
BLOCK
  TYPE(QuadratureOpt_) :: obj
  REAL(DFP) :: beta(3)
  CALL obj%SetParam(isHomogeneous=math%yes)
  CALL obj%SetBeta(beta=[2.0_DFP])
  CALL obj%GetParam(beta=beta)
  CALL OK(ALL(ABS(beta - 2.0_DFP) .LT. tol), "SetBeta: homogeneous")
END BLOCK

! Test 2: per direction, then one scalar
BLOCK
  TYPE(QuadratureOpt_) :: obj
  REAL(DFP) :: beta(3)
  CALL obj%SetParam(isHomogeneous=math%no)
  CALL obj%SetBeta(beta=[1.0_DFP, 2.0_DFP])
  CALL obj%GetParam(beta=beta)
  CALL OK(ABS(beta(1) - 1.0_DFP) .LT. tol .AND. &
          ABS(beta(2) - 2.0_DFP) .LT. tol .AND. &
          ABS(beta(3)) .LT. tol, "SetBeta: per direction")
  CALL obj%SetBeta(beta3=3.0_DFP)
  CALL obj%GetParam(beta=beta)
  CALL OK(ABS(beta(3) - 3.0_DFP) .LT. tol, "SetBeta: beta3")
END BLOCK

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the ultraspherical parameter lambda of a QuadratureOpt
!
! SetLambda sets lambda of each direction (default 0.5). If
! isHomogeneous is true, lambda(1) is used in all directions.
! Otherwise lambda(i) sets direction i, and lambda1, lambda2, lambda3
! set one direction.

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
  REAL(DFP) :: lambda(3)
  CALL obj%SetParam(isHomogeneous=math%yes)
  CALL obj%SetLambda(lambda=[1.5_DFP])
  CALL obj%GetParam(lambda=lambda)
  CALL OK(ALL(ABS(lambda - 1.5_DFP) .LT. tol), "SetLambda: homogeneous")
END BLOCK

! Test 2: per direction, then one scalar
BLOCK
  TYPE(QuadratureOpt_) :: obj
  REAL(DFP) :: lambda(3)
  CALL obj%SetParam(isHomogeneous=math%no)
  CALL obj%SetLambda(lambda=[1.0_DFP, 2.0_DFP])
  CALL obj%GetParam(lambda=lambda)
  CALL OK(ABS(lambda(2) - 2.0_DFP) .LT. tol .AND. &
          ABS(lambda(3) - 0.5_DFP) .LT. tol, "SetLambda: per direction")
  CALL obj%SetLambda(lambda2=0.25_DFP)
  CALL obj%GetParam(lambda=lambda)
  CALL OK(ABS(lambda(2) - 0.25_DFP) .LT. tol, "SetLambda: lambda2")
END BLOCK

END PROGRAM main

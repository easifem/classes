!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the Jacobi parameter alpha of a QuadratureOpt
!
! SetAlpha sets alpha of each direction. If isHomogeneous is true,
! alpha(1) is used in all directions. Otherwise alpha(i) sets
! direction i, and alpha1, alpha2, alpha3 set one direction.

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
  REAL(DFP) :: alpha(3)
  CALL obj%SetParam(isHomogeneous=math%yes)
  CALL obj%SetAlpha(alpha=[0.5_DFP, 9.0_DFP])
  CALL obj%GetParam(alpha=alpha)
  CALL OK(ALL(ABS(alpha - 0.5_DFP) .LT. tol), "SetAlpha: homogeneous")
END BLOCK

! Test 2: per direction, then one scalar
BLOCK
  TYPE(QuadratureOpt_) :: obj
  REAL(DFP) :: alpha(3)
  CALL obj%SetParam(isHomogeneous=math%no)
  CALL obj%SetAlpha(alpha=[0.1_DFP, 0.2_DFP, 0.3_DFP])
  CALL obj%GetParam(alpha=alpha)
  CALL OK(ALL(ABS(alpha - [0.1_DFP, 0.2_DFP, 0.3_DFP]) .LT. tol), &
          "SetAlpha: per direction")
  CALL obj%SetAlpha(alpha1=1.5_DFP)
  CALL obj%GetParam(alpha=alpha)
  CALL OK(ABS(alpha(1) - 1.5_DFP) .LT. tol .AND. &
          ABS(alpha(2) - 0.2_DFP) .LT. tol, "SetAlpha: alpha1")
END BLOCK

END PROGRAM main

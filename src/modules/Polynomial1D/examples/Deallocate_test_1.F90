!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate a 1D polynomial
!
! After Deallocate the polynomial has no terms: GetDegree and GetCoeff
! return empty arrays and GetOrder returns 0. The generic
! Polynomial1DDeallocate does the same.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Polynomial1D_Class, ONLY: Polynomial1D
USE Polynomial1D_Class, ONLY: Polynomial1D_
USE Polynomial1D_Class, ONLY: Polynomial1DDeallocate
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: the method Deallocate
BLOCK
  TYPE(Polynomial1D_) :: p
  TYPE(String) :: astr

  p = Polynomial1D(coeff=[1.0_DFP, 2.0_DFP], degree=[0_I4B, 1_I4B], &
                   varname="x")
  CALL p%DEALLOCATE()
  CALL OK(SIZE(p%GetDegree()) .EQ. 0_I4B, "no degrees")
  CALL OK(SIZE(p%GetCoeff()) .EQ. 0_I4B, "no coefficients")
  CALL OK(p%GetOrder() .EQ. 0_I4B, "order is 0")
  astr = p%GetStringForUID()
  CALL OK(LEN_TRIM(astr%chars()) .EQ. 0, "empty UID string")
END BLOCK

! Test 2: the generic Polynomial1DDeallocate
BLOCK
  TYPE(Polynomial1D_) :: p

  p = Polynomial1D(coeff=[1.0_DFP], degree=[2_I4B], varname="x")
  CALL Polynomial1DDeallocate(p)
  CALL OK(SIZE(p%GetDegree()) .EQ. 0_I4B, "Polynomial1DDeallocate")
END BLOCK

END PROGRAM main

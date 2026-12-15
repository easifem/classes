!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Product of two 1D monomials needs the same variable
!
! x^2 * y^3 is not a 1D monomial, so a debug build raises an error.
! SetStopOnError(.FALSE.) lets the program go on, so the test can count
! the errors.
!
! The checks of the errors need a debug build of easifemClasses.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: I4B
USE Monomial1D_Class, ONLY: Monomial1D
USE Monomial1D_Class, ONLY: Monomial1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

! Test 1: the same variable gives no error
BLOCK
  TYPE(Monomial1D_) :: a, b, ans

  a = Monomial1D(degree=2_I4B, varname="x")
  b = Monomial1D(degree=3_I4B, varname="x")
  nerr = e%GetCounter(EXCEPTION_ERROR)
  ans = a * b
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, "x * x: no error")
  CALL OK(ans%GetDegree() .EQ. 5_I4B, "x^2 * x^3: degree is 5")
END BLOCK

! Test 2: different variables give one error
BLOCK
  TYPE(Monomial1D_) :: a, b, ans

  a = Monomial1D(degree=2_I4B, varname="x")
  b = Monomial1D(degree=3_I4B, varname="y")
  nerr = e%GetCounter(EXCEPTION_ERROR)
  ans = a * b
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "x * y: one error")
END BLOCK

! Test 3: the operands can be arrays
BLOCK
  TYPE(Monomial1D_) :: a(2), b, ans(2)

  a(1) = Monomial1D(degree=1_I4B, varname="x")
  a(2) = Monomial1D(degree=2_I4B, varname="x")
  b = Monomial1D(degree=3_I4B, varname="x")
  nerr = e%GetCounter(EXCEPTION_ERROR)
  ans = a * b
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, "array: no error")
  CALL OK(ALL(ans%GetDegree() .EQ. [4, 5]), "array: degrees")
END BLOCK

END PROGRAM main

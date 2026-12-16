!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Lagrange1D checks the argument order
!
! The argument order of Lagrange1D must be the number of points minus 1.
! A debug build raises an error for any other value.
! SetStopOnError(.FALSE.) lets the program go on, so the test can count
! the errors.
!
! The checks of the errors need a debug build of easifemClasses.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GE_LUMethods, ONLY: GetLU
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE InterpolationUtility, ONLY: VandermondeMatrix
USE Lagrange1D_Class, ONLY: Lagrange1D
USE Lagrange1D_Class, ONLY: Lagrange1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: x(3) = [0.0_DFP, 1.0_DFP, 2.0_DFP]
REAL(DFP) :: v(3, 3), lu(3, 3)
INTEGER(I4B) :: ipiv(3), info, nerr
TYPE(Lagrange1D_) :: obj, objs(3)

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

v = VandermondeMatrix(order=2_I4B, x=x)
lu = v
CALL GetLU(A=lu, IPIV=ipiv, info=info)

! Test 1: the right order raises no error in any form
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  obj = Lagrange1D(i=1_I4B, x=x, order=2_I4B, varname="x")
  obj = Lagrange1D(i=1_I4B, v=v, order=2_I4B, varname="x")
  obj = Lagrange1D(i=1_I4B, v=lu, order=2_I4B, ipiv=ipiv, varname="x")
  objs = Lagrange1D(x=x, order=2_I4B, varname="x")
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, &
          "right order: no error")
END BLOCK

! Test 2: a wrong order with the points
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  obj = Lagrange1D(i=1_I4B, x=x, order=5_I4B, varname="x")
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "points: one error")
END BLOCK

! Test 3: a wrong order with the Vandermonde matrix
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  obj = Lagrange1D(i=1_I4B, v=v, order=5_I4B, varname="x")
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "Vandermonde: one error")
END BLOCK

! Test 4: a wrong order with the LU factors
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  obj = Lagrange1D(i=1_I4B, v=lu, order=1_I4B, ipiv=ipiv, varname="x")
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "LU: one error")
END BLOCK

! Test 5: a wrong order for all polynomials of the points
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  objs = Lagrange1D(x=x, order=3_I4B, varname="x")
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "all polynomials: one error")
END BLOCK

CALL obj%DEALLOCATE()
CALL e%SetStopOnError(math%yes)

END PROGRAM main

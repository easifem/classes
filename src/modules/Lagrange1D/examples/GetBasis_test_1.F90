!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Get and evaluate a basis polynomial of a 1D Lagrange space
!
! obj%GetBasis(i) of LagrangeSpace1D_ returns a copy of the i-th basis
! polynomial as a Lagrange1D_. Use EvalScalar of the copy to get its
! value at a point.
!
! A debug build raises an error when i is out of range.
! SetStopOnError(.FALSE.) lets the program go on, so the test can count
! the errors. These checks need a debug build of easifemClasses.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Lagrange1D_Class, ONLY: Lagrange1D_
USE LagrangeSpace1D_Class, ONLY: LagrangeSpace1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: x(3) = [-1.0_DFP, 0.0_DFP, 1.0_DFP]
TYPE(LagrangeSpace1D_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(x=x, order=2_I4B, varname="x")

! Test 1: the second basis is 1 - x^2, so it is 0.75 at x = 0.5
BLOCK
  TYPE(Lagrange1D_) :: poly

  poly = obj%GetBasis(2_I4B)
  CALL OK(ABS(poly%EvalScalar(0.5_DFP) - 0.75_DFP) .LT. tol, &
          "N2(0.5) = 0.75")
  CALL OK(ALL(ABS(poly%GetCoeff() - [1.0_DFP, 0.0_DFP, -1.0_DFP]) &
              .LT. tol), "coefficients are 1, 0, -1")
  CALL OK(poly%varname%chars() .EQ. "x", "varname is x")
  CALL poly%DEALLOCATE()
END BLOCK

! Test 2: basis i is 1 at point i and 0 at the other points
BLOCK
  TYPE(Lagrange1D_) :: poly
  REAL(DFP) :: maxerr, expected
  INTEGER(I4B) :: i, j

  maxerr = 0.0_DFP
  DO i = 1, obj%GetTotalBasis()
    poly = obj%GetBasis(i)
    DO j = 1, SIZE(x)
      expected = MERGE(1.0_DFP, 0.0_DFP, i .EQ. j)
      maxerr = MAX(maxerr, ABS(poly%EvalScalar(x(j)) - expected))
    END DO
  END DO
  CALL OK(maxerr .LT. tol, "Ni(xj) is 1 for i = j, else 0")
  CALL poly%DEALLOCATE()
END BLOCK

! Test 3: the result is a copy, so the space keeps its basis
BLOCK
  TYPE(Lagrange1D_) :: poly

  poly = obj%GetBasis(1_I4B)
  CALL poly%DEALLOCATE()
  poly = obj%GetBasis(1_I4B)
  CALL OK(ABS(poly%EvalScalar(x(1)) - 1.0_DFP) .LT. tol, &
          "space is unchanged")
  CALL poly%DEALLOCATE()
END BLOCK

! Test 4: an index out of range raises one error
BLOCK
  TYPE(Lagrange1D_) :: poly
  INTEGER(I4B) :: nerr

  CALL e%SetStopOnError(math%no)

  nerr = e%GetCounter(EXCEPTION_ERROR)
  poly = obj%GetBasis(0_I4B)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "i = 0: one error")

  nerr = e%GetCounter(EXCEPTION_ERROR)
  poly = obj%GetBasis(4_I4B)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "i = 4: one error")

  CALL e%SetStopOnError(math%yes)
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main

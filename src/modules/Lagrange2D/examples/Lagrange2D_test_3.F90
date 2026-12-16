!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Lagrange2D for all polynomials checks the number of points
!
! Lagrange2D(xij, order, varname1, varname2, elemType) needs as many
! points as order and elemType ask for. The debug build raises an error
! otherwise. SetStopOnError(.FALSE.) lets the program go on, so the test
! can count the errors.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Quadrangle
USE GlobalData, ONLY: Triangle
USE Lagrange2D_Class, ONLY: Lagrange2D
USE Lagrange2D_Class, ONLY: Lagrange2D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP) :: xij(2, 4)
TYPE(Lagrange2D_) :: obj(4)
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

xij = RESHAPE([-1.0_DFP, -1.0_DFP, 1.0_DFP, -1.0_DFP, &
               1.0_DFP, 1.0_DFP, -1.0_DFP, 1.0_DFP], [2, 4])

! Test 1: four points do not fit a triangle of order 1
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  obj = Lagrange2D(xij=xij, order=1_I4B, varname1="x", varname2="y", &
                   elemType=Triangle)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "4 points, triangle: one error")
END BLOCK

! Test 2: four points fit a quadrangle of order 1
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  obj = Lagrange2D(xij=xij, order=1_I4B, varname1="x", varname2="y", &
                   elemType=Quadrangle)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, &
          "4 points, quadrangle: no error")
END BLOCK

CALL e%SetStopOnError(math%yes)
END PROGRAM main

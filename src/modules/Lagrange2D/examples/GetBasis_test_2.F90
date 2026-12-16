!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: GetBasis of LagrangeSpace2D_ checks the index
!
! The index i must be between 1 and GetTotalBasis(). The debug build
! raises an error if it is not. SetStopOnError(.FALSE.) lets the program
! go on, so the test can count the errors.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Triangle
USE Lagrange2D_Class, ONLY: Lagrange2D_
USE LagrangeSpace2D_Class, ONLY: LagrangeSpace2D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP) :: x(2, 3)
TYPE(LagrangeSpace2D_) :: obj
TYPE(Lagrange2D_) :: basis
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

! Test 1: a space that is not initiated has no polynomial 1
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  basis = obj%GetBasis(1_I4B)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "empty space: one error")
END BLOCK

x = RESHAPE([0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP], &
            [2, 3])
CALL obj%Initiate(x=x, order=1_I4B, varname1="x", varname2="y", &
                  elemType=Triangle)

! Test 2: indices 0 and 4 are out of bounds for three polynomials
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  basis = obj%GetBasis(0_I4B)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "i=0: one error")

  nerr = e%GetCounter(EXCEPTION_ERROR)
  basis = obj%GetBasis(4_I4B)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "i=4: one error")
END BLOCK

! Test 3: index 3 is valid
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  basis = obj%GetBasis(3_I4B)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, "i=3: no error")
END BLOCK

CALL e%SetStopOnError(math%yes)
CALL basis%DEALLOCATE()
CALL obj%Deallocate()
END PROGRAM main

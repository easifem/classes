!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Polynomial1D_Pointer refuses arrays of different sizes
!
! In a debug build Polynomial1D_Pointer raises an error if coeff and
! degree have different sizes. Two arrays of size 0 are valid.
! The test turns off stop-on-error, so the program goes on.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Polynomial1D_Class, ONLY: Polynomial1D_
USE Polynomial1D_Class, ONLY: Polynomial1D_Pointer
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
CLASS(Polynomial1D_), POINTER :: p
REAL(DFP), ALLOCATABLE :: noCoeff(:)
INTEGER(I4B), ALLOCATABLE :: noDegree(:)
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

p => NULL()
ALLOCATE (noCoeff(0), noDegree(0))

! Test 1: fewer coefficients than degrees
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  p => Polynomial1D_Pointer(coeff=[1.0_DFP], degree=[0_I4B, 1_I4B], &
                            varname="x")
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "error for 1 coefficient and 2 degrees")
  DEALLOCATE (p)
END BLOCK

! Test 2: more coefficients than degrees
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  p => Polynomial1D_Pointer(coeff=[1.0_DFP, 2.0_DFP], degree=[0_I4B], &
                            varname="x")
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "error for 2 coefficients and 1 degree")
  DEALLOCATE (p)
END BLOCK

! Test 3: coefficients without degrees
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  p => Polynomial1D_Pointer(coeff=[1.0_DFP], degree=noDegree, varname="x")
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "error for 1 coefficient and no degree")
  DEALLOCATE (p)
END BLOCK

! Test 4: two empty arrays give the zero polynomial
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  p => Polynomial1D_Pointer(coeff=noCoeff, degree=noDegree, varname="x")
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, &
          "no error for two empty arrays")
  CALL OK(ABS(p%Eval(2.0_DFP)) .LT. tol, "empty arrays: p(2) is 0")
  DEALLOCATE (p)
END BLOCK

CALL e%SetStopOnError(math%yes)
IF (ALLOCATED(noCoeff)) DEALLOCATE (noCoeff)
IF (ALLOCATED(noDegree)) DEALLOCATE (noDegree)

END PROGRAM main

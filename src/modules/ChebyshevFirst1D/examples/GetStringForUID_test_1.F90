!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the unique ID string of a Chebyshev polynomial
!
! GetStringForUID returns "T", the order and the variable name.
! For T_3 in the variable x, the string is "T3x".

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ChebyshevFirst1D_Class, ONLY: ChebyshevFirst1D_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 3
TYPE(ChebyshevFirst1D_) :: obj
REAL(DFP) :: coeff(0:n - 1, 2), scale(0:n - 1, 2)

CALL e%SetQuietMode(math%yes)

CALL obj%GetCoeffScale(n=n, coeff=coeff, scale=scale)
CALL obj%Initiate(varname="x", n=n, coeff=coeff, scale=scale)

! Test 1: string of T_3 in x
BLOCK
  TYPE(String) :: astr
  astr = obj%GetStringForUID()
  CALL OK(astr%chars() .EQ. "T3x", "UID string is T3x")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: The identifier string depends on the coefficients
!
! Two polynomials with the same powers but different coefficients have
! different identifier strings. Equal polynomials have the same string.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Polynomial2D_Class, ONLY: Polynomial2D_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: degree(1, 2) = RESHAPE([1, 0], [1, 2])
TYPE(Polynomial2D_) :: p, q
TYPE(String) :: a, b

CALL e%SetQuietMode(math%yes)

CALL p%Initiate(coeff=[2.0_DFP], degree=degree, varname1="x", &
                varname2="y")
a = p%GetStringForUID()

! Test 1: 2x and 3x
BLOCK
  CALL q%Initiate(coeff=[3.0_DFP], degree=degree, varname1="x", &
                  varname2="y")
  b = q%GetStringForUID()
  CALL OK(a%chars() .NE. b%chars(), "2x and 3x differ")
END BLOCK

! Test 2: 2x and -2x
BLOCK
  CALL q%Initiate(coeff=[-2.0_DFP], degree=degree, varname1="x", &
                  varname2="y")
  b = q%GetStringForUID()
  CALL OK(a%chars() .NE. b%chars(), "2x and -2x differ")
END BLOCK

! Test 3: coefficients that differ only in the last bit
BLOCK
  CALL q%Initiate(coeff=[NEAREST(2.0_DFP, 1.0_DFP)], degree=degree, &
                  varname1="x", varname2="y")
  b = q%GetStringForUID()
  CALL OK(a%chars() .NE. b%chars(), "last bit of the coefficient")
END BLOCK

! Test 4: equal polynomials
BLOCK
  CALL q%Initiate(coeff=[2.0_DFP], degree=degree, varname1="x", &
                  varname2="y")
  b = q%GetStringForUID()
  CALL OK(a%chars() .EQ. b%chars(), "equal polynomials")
END BLOCK

CALL p%DEALLOCATE()
CALL q%DEALLOCATE()

END PROGRAM main

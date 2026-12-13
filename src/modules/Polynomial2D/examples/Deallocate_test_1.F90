!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate a 2D polynomial
!
! Deallocate frees the degrees, coefficients and monomials. Afterwards
! GetDegree and GetCoeff return empty arrays and GetOrder returns 0.
! The generic Polynomial2DDeallocate does the same.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Polynomial2D_Class, ONLY: Polynomial2D_
USE Polynomial2D_Class, ONLY: Polynomial2DDeallocate
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: degree(2, 2)

CALL e%SetQuietMode(math%yes)

degree(:, 1) = [0, 1]
degree(:, 2) = [0, 1]

! Test 1: type-bound Deallocate
BLOCK
  TYPE(Polynomial2D_) :: obj
  CALL obj%Initiate(coeff=[1.0_DFP, 2.0_DFP], degree=degree, &
                    varname1="x", varname2="y")
  CALL obj%DEALLOCATE()
  CALL OK(SIZE(obj%GetCoeff()) .EQ. 0, "method: no coefficients")
  CALL OK(SIZE(obj%GetDegree(), 1) .EQ. 0, "method: no degrees")
  CALL OK(obj%GetOrder() .EQ. 0, "method: order 0")
END BLOCK

! Test 2: generic Polynomial2DDeallocate
BLOCK
  TYPE(Polynomial2D_) :: obj
  CALL obj%Initiate(coeff=[1.0_DFP, 2.0_DFP], degree=degree, &
                    varname1="x", varname2="y")
  CALL Polynomial2DDeallocate(obj)
  CALL OK(SIZE(obj%GetCoeff()) .EQ. 0, "generic: no coefficients")
END BLOCK

! Test 3: the object can be initiated again
BLOCK
  TYPE(Polynomial2D_) :: obj
  CALL obj%Initiate(coeff=[1.0_DFP, 2.0_DFP], degree=degree, &
                    varname1="x", varname2="y")
  CALL obj%DEALLOCATE()
  CALL obj%Initiate(coeff=[3.0_DFP, 4.0_DFP], degree=degree, &
                    varname1="x", varname2="y")
  CALL OK(SIZE(obj%GetCoeff()) .EQ. 2, "re-initiate: two terms")
END BLOCK

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate a 3D polynomial
!
! Deallocate frees the terms of the polynomial. Afterwards the
! object behaves as the zero polynomial.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Polynomial3D_Class, ONLY: Polynomial3D
USE Polynomial3D_Class, ONLY: Polynomial3D_
USE Polynomial3D_Class, ONLY: Polynomial3DDeallocate
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B) :: degree(2, 3)
TYPE(Polynomial3D_) :: obj

CALL e%SetQuietMode(math%yes)

degree(1, :) = [1, 0, 0]
degree(2, :) = [0, 2, 1]

! Test 1: the type-bound Deallocate empties the object
BLOCK
  obj = Polynomial3D(coeff=[1.0_DFP, 2.0_DFP], degree=degree, &
                     varname1="x", varname2="y", varname3="z")
  CALL obj%DEALLOCATE()
  CALL OK(SIZE(obj%GetCoeff()) .EQ. 0, "no coefficients")
  CALL OK(SIZE(obj%GetDegree()) .EQ. 0, "no degrees")
  CALL OK(obj%GetOrder() .EQ. 0, "order 0")
  CALL OK(ABS(obj%Eval(x=1.0_DFP, y=2.0_DFP, z=3.0_DFP)) .LT. tol, &
          "value 0")
END BLOCK

! Test 2: the generic Polynomial3DDeallocate does the same
BLOCK
  obj = Polynomial3D(coeff=[1.0_DFP, 2.0_DFP], degree=degree, &
                     varname1="x", varname2="y", varname3="z")
  CALL Polynomial3DDeallocate(obj)
  CALL OK(SIZE(obj%GetCoeff()) .EQ. 0, "Polynomial3DDeallocate")
END BLOCK

! Test 3: deallocating an empty object is safe
BLOCK
  TYPE(Polynomial3D_) :: empty
  CALL empty%DEALLOCATE()
  CALL OK(SIZE(empty%GetCoeff()) .EQ. 0, "empty object")
END BLOCK

END PROGRAM main

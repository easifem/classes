!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Construct a 2D polynomial with the Polynomial2D function
!
! Polynomial2D(coeff, degree, varname1, varname2) returns a new
! Polynomial2D_. It calls Initiate with the same arguments.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Polynomial2D_Class, ONLY: Polynomial2D
USE Polynomial2D_Class, ONLY: Polynomial2D_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: p = 1 + 2x + 3x^2 y
BLOCK
  TYPE(Polynomial2D_) :: obj
  INTEGER(I4B) :: degree(3, 2)
  INTEGER(I4B), ALLOCATABLE :: d(:, :)
  TYPE(String) :: varname(2)

  degree(:, 1) = [0, 1, 2]
  degree(:, 2) = [0, 0, 1]
  obj = Polynomial2D(coeff=[1.0_DFP, 2.0_DFP, 3.0_DFP], &
                     degree=degree, varname1="x", varname2="y")

  d = obj%GetDegree()
  CALL OK(ALL(d .EQ. degree), "degree")
  CALL OK(ALL(ABS(obj%GetCoeff() - [1.0_DFP, 2.0_DFP, 3.0_DFP]) &
              .LT. tol), "coefficients")
  varname = obj%GetVarname()
  CALL OK(varname(2)%chars() .EQ. "y", "varname 2")
  ! p(2, 3) = 1 + 4 + 36 = 41
  CALL OK(ABS(obj%EvalScalar(x=2.0_DFP, y=3.0_DFP) - 41.0_DFP) &
          .LT. tol, "value at (2, 3)")
END BLOCK

END PROGRAM main

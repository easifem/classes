!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Construct 2D monomials with the function Monomial2D
!
! Monomial2D(n1, n2, varname1, varname2) returns x^n1 * y^n2.
! Monomial2D(f1, f2) returns the product of two 1D monomials.
! Both are elemental.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Monomial1D_Class, ONLY: Monomial1D
USE Monomial1D_Class, ONLY: Monomial1D_
USE Monomial2D_Class, ONLY: Monomial2D
USE Monomial2D_Class, ONLY: Monomial2D_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: from powers and variable names
BLOCK
  TYPE(Monomial2D_) :: obj
  obj = Monomial2D(n1=1, n2=2, varname1="x", varname2="y")
  CALL OK(ALL(obj%GetDegree() .EQ. [1, 2]), "powers: degree")
  ! x * y^2 at (2, 3) is 18
  CALL OK(ABS(obj%EvalScalar(x=2.0_DFP, y=3.0_DFP) - 18.0_DFP) .LT. tol, &
          "powers: value at (2, 3)")
END BLOCK

! Test 2: from two 1D monomials
BLOCK
  TYPE(Monomial2D_) :: obj
  TYPE(Monomial1D_) :: f1, f2
  TYPE(String) :: varname(2)
  f1 = Monomial1D(degree=3, varname="x")
  f2 = Monomial1D(degree=0, varname="y")
  obj = Monomial2D(f1=f1, f2=f2)
  varname = obj%GetVarname()
  CALL OK(ALL(obj%GetDegree() .EQ. [3, 0]), "1D monomials: degree")
  CALL OK(varname(2)%chars() .EQ. "y", "1D monomials: varname 2")
END BLOCK

! Test 3: elemental call gives an array of monomials
BLOCK
  TYPE(Monomial2D_) :: obj(3)
  obj = Monomial2D(n1=[0, 1, 2], n2=[2, 1, 0], varname1="x", &
                   varname2="y")
  CALL OK(ALL(obj(1)%GetDegree() .EQ. [0, 2]), "elemental: obj(1)")
  CALL OK(ALL(obj(3)%GetDegree() .EQ. [2, 0]), "elemental: obj(3)")
END BLOCK

END PROGRAM main

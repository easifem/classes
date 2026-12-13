!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiply two 3D monomials
!
! obj1 * obj2 adds the powers of each variable. The result takes the
! variable names of obj1.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Monomial3D_Class, ONLY: Monomial3D
USE Monomial3D_Class, ONLY: Monomial3D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(Monomial3D_) :: f, g

CALL e%SetQuietMode(math%yes)

! f = x z^2, g = y z
f = Monomial3D(n1=1, n2=0, n3=2, varname1="x", varname2="y", &
               varname3="z")
g = Monomial3D(n1=0, n2=1, n3=1, varname1="x", varname2="y", &
               varname3="z")

! Test 1: the powers add up
BLOCK
  TYPE(Monomial3D_) :: h
  h = f * g
  CALL OK(ALL(h%GetDegree() .EQ. [1, 1, 3]), "f*g = x y z^3")
END BLOCK

! Test 2: the value of the product is the product of the values
BLOCK
  TYPE(Monomial3D_) :: h
  REAL(DFP) :: a, b, c
  h = f * g
  a = h%Eval(x=2.0_DFP, y=3.0_DFP, z=0.5_DFP)
  b = f%Eval(x=2.0_DFP, y=3.0_DFP, z=0.5_DFP)
  c = g%Eval(x=2.0_DFP, y=3.0_DFP, z=0.5_DFP)
  CALL OK(ABS(a - b * c) .LT. tol, "value of f*g")
END BLOCK

! Test 3: multiplication commutes
BLOCK
  TYPE(Monomial3D_) :: h1, h2
  h1 = f * g
  h2 = g * f
  CALL OK(h1%uid .EQ. h2%uid, "f*g and g*f have the same uid")
END BLOCK

END PROGRAM main

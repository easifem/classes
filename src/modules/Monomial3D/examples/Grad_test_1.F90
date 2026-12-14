!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the monomial of a partial derivative
!
! Grad(dim), or the operator .Grad., lowers the power of variable dim
! by one. A power 0 stays 0. The factor n of the derivative is not
! kept: a monomial has no coefficient (GetCoeff is always 1).
! Use EvalGradient for the value of the derivative.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Monomial3D_Class, ONLY: Monomial3D
USE Monomial3D_Class, ONLY: Monomial3D_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(Monomial3D_) :: obj

CALL e%SetQuietMode(math%yes)

! f = x y^2 z^3
obj = Monomial3D(n1=1, n2=2, n3=3, varname1="x", varname2="y", &
                 varname3="z")

! Test 1: Grad lowers the power of the chosen variable
BLOCK
  TYPE(Monomial3D_) :: g
  g = obj%Grad(dim=1)
  CALL OK(ALL(g%GetDegree() .EQ. [0, 2, 3]), "dim 1")
  g = obj%Grad(dim=2)
  CALL OK(ALL(g%GetDegree() .EQ. [1, 1, 3]), "dim 2")
  g = obj%Grad(dim=3)
  CALL OK(ALL(g%GetDegree() .EQ. [1, 2, 2]), "dim 3")
END BLOCK

! Test 2: the operator form gives the same result
BLOCK
  TYPE(Monomial3D_) :: g
  g = obj.Grad.3
  CALL OK(ALL(g%GetDegree() .EQ. [1, 2, 2]), ".Grad. 3")
END BLOCK

! Test 3: a power 0 stays 0, names are kept
BLOCK
  TYPE(Monomial3D_) :: g
  TYPE(String) :: varname(3)
  g = obj%Grad(dim=1)
  g = g%Grad(dim=1)
  varname = g%GetVarname()
  CALL OK(ALL(g%GetDegree() .EQ. [0, 2, 3]), "power 0 stays 0")
  CALL OK(varname(2) .EQ. "y", "varname kept")
END BLOCK

END PROGRAM main

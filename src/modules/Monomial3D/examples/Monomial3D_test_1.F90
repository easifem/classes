!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Construct a 3D monomial with the function Monomial3D
!
! Monomial3D(n1, n2, n3, varname1, varname2, varname3) and
! Monomial3D(f1, f2, f3) return a new Monomial3D_ object. They call
! Initiate.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Monomial1D_Class, ONLY: Monomial1D
USE Monomial3D_Class, ONLY: Monomial3D
USE Monomial3D_Class, ONLY: Monomial3D_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: construct from powers and names
BLOCK
  TYPE(Monomial3D_) :: obj
  TYPE(String) :: varname(3)
  obj = Monomial3D(n1=2, n2=1, n3=0, varname1="x", varname2="y", &
                   varname3="z")
  varname = obj%GetVarname()
  CALL OK(ALL(obj%GetDegree() .EQ. [2, 1, 0]), "powers: degree")
  CALL OK(varname(2) .EQ. "y", "powers: varname 2")
  CALL OK(ABS(obj%Eval(x=3.0_DFP, y=2.0_DFP, z=5.0_DFP) - 18.0_DFP) &
          .LT. tol, "powers: value 3^2 * 2")
END BLOCK

! Test 2: construct from three 1D monomials
BLOCK
  TYPE(Monomial3D_) :: obj
  obj = Monomial3D(f1=Monomial1D(degree=1, varname="x"), &
                   f2=Monomial1D(degree=1, varname="y"), &
                   f3=Monomial1D(degree=1, varname="z"))
  CALL OK(ALL(obj%GetDegree() .EQ. [1, 1, 1]), "1D: degree")
  CALL OK(ABS(obj%Eval(x=2.0_DFP, y=3.0_DFP, z=4.0_DFP) - 24.0_DFP) &
          .LT. tol, "1D: value xyz")
END BLOCK

END PROGRAM main

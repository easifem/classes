!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a 3D Lagrange polynomial from its points
!
! obj%Initiate1(i, xij, order, varname1, varname2, varname3, elemType)
! sets obj to the i-th Lagrange polynomial of the points xij. On the
! unit tetrahedron of order 1 the second polynomial is x.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Tetrahedron
USE Lagrange3D_Class, ONLY: Lagrange3D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: xij(3, 4)
TYPE(Lagrange3D_) :: obj

CALL e%SetQuietMode(math%yes)

xij = RESHAPE([0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, &
               0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP], &
              [3, 4])

CALL obj%Initiate1(i=2_I4B, xij=xij, order=1_I4B, varname1="x", &
                   varname2="y", varname3="z", elemType=Tetrahedron)

! Test 1: the polynomial is 1 at point 2 and 0 at the others
BLOCK
  CALL OK(ABS(obj%EvalScalar(1.0_DFP, 0.0_DFP, 0.0_DFP) - 1.0_DFP) &
          .LT. tol, "L2(1, 0, 0) = 1")
  CALL OK(ABS(obj%EvalScalar(0.0_DFP, 0.0_DFP, 0.0_DFP)) .LT. tol, &
          "L2(0, 0, 0) = 0")
  CALL OK(ABS(obj%EvalScalar(0.0_DFP, 1.0_DFP, 0.0_DFP)) .LT. tol, &
          "L2(0, 1, 0) = 0")
END BLOCK

! Test 2: L2 = x inside the element, and the variable names
BLOCK
  CALL OK(ABS(obj%EvalScalar(0.1_DFP, 0.2_DFP, 0.3_DFP) - 0.1_DFP) &
          .LT. tol, "L2(0.1, 0.2, 0.3) = 0.1")
  CALL OK(obj%varname(1)%chars() .EQ. "x", "varname1 is x")
  CALL OK(obj%varname(2)%chars() .EQ. "y", "varname2 is y")
  CALL OK(obj%varname(3)%chars() .EQ. "z", "varname3 is z")
END BLOCK

! Test 3: Initiate1 again replaces the polynomial
BLOCK
  CALL obj%Initiate1(i=3_I4B, xij=xij, order=1_I4B, varname1="x", &
                     varname2="y", varname3="z", elemType=Tetrahedron)
  CALL OK(ABS(obj%EvalScalar(0.1_DFP, 0.2_DFP, 0.3_DFP) - 0.2_DFP) &
          .LT. tol, "re-initiate: L3(0.1, 0.2, 0.3) = 0.2")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main

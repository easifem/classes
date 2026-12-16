!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Multiply two monomials where Polynomial3D_Class is in use
!
! The product of two Monomial3D_ is a Monomial3D_, also in a scope that
! imports OPERATOR(*) from Polynomial3D_Class. Assign the product to a
! Polynomial3D_ to get a polynomial with one term.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Monomial3D_Class, ONLY: Monomial3D
USE Monomial3D_Class, ONLY: Monomial3D_
USE Polynomial3D_Class, ONLY: OPERATOR(*)
USE Polynomial3D_Class, ONLY: Polynomial3D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(Monomial3D_) :: m1, m2

CALL e%SetQuietMode(math%yes)

! m1 = x z^2, m2 = y z
m1 = Monomial3D(n1=1, n2=0, n3=2, varname1="x", varname2="y", &
                varname3="z")
m2 = Monomial3D(n1=0, n2=1, n3=1, varname1="x", varname2="y", &
                varname3="z")

! Test 1: the product of two monomials is a monomial
BLOCK
  TYPE(Monomial3D_) :: m
  m = m1 * m2
  CALL OK(ALL(m%GetDegree() .EQ. [1, 1, 3]), "m1*m2 = x y z^3")
END BLOCK

! Test 2: assign the product to a polynomial
BLOCK
  TYPE(Polynomial3D_) :: p
  INTEGER(I4B), ALLOCATABLE :: degree(:, :)
  p = m1 * m2
  degree = p%GetDegree()
  CALL OK(SIZE(degree, 1) .EQ. 1, "p = m1*m2: one term")
  CALL OK(ALL(degree(1, :) .EQ. [1, 1, 3]), "p = m1*m2: powers")
  CALL OK(ALL(ABS(p%GetCoeff() - 1.0_DFP) .LT. tol), &
          "p = m1*m2: coefficient 1")
  CALL p%DEALLOCATE()
END BLOCK

! Test 3: the product of a monomial and a scalar is a polynomial
BLOCK
  TYPE(Polynomial3D_) :: p
  p = 2.0_DFP * (m1 * m2)
  CALL OK(ALL(ABS(p%GetCoeff() - 2.0_DFP) .LT. tol), &
          "2*(m1*m2): coefficient 2")
  CALL OK(p%GetOrder() .EQ. 5, "2*(m1*m2): order 5")
  CALL p%DEALLOCATE()
END BLOCK

END PROGRAM main

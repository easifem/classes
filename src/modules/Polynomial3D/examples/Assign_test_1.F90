!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Assign a polynomial, a monomial or a scalar to a 3D polynomial
!
! ASSIGNMENT(=) copies a Polynomial3D_, turns a Monomial3D_ into a
! one-term polynomial, or turns a real or integer scalar into a
! constant polynomial with the variable names "x", "y" and "z".

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Monomial3D_Class, ONLY: Monomial3D
USE Monomial3D_Class, ONLY: Monomial3D_
USE Polynomial3D_Class, ONLY: Polynomial3D
USE Polynomial3D_Class, ONLY: Polynomial3D_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(Polynomial3D_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: copy a polynomial; the copy does not share storage
BLOCK
  TYPE(Polynomial3D_) :: f
  INTEGER(I4B) :: degree(2, 3)
  degree(1, :) = [1, 0, 2]
  degree(2, :) = [0, 0, 0]
  f = Polynomial3D(coeff=[2.0_DFP, 1.0_DFP], degree=degree, &
                   varname1="u", varname2="v", varname3="w")
  obj = f
  CALL f%DEALLOCATE()
  CALL OK(SIZE(obj%GetCoeff()) .EQ. 2, "copy: two terms")
  CALL OK(obj%GetOrder() .EQ. 3, "copy: order 3")
  CALL OK(ABS(SUM(obj%GetCoeff()) - 3.0_DFP) .LT. tol, &
          "copy: coefficients")
END BLOCK

! Test 2: the copy keeps the variable names
BLOCK
  TYPE(String) :: varname(3)
  varname = obj%GetVarname()
  CALL OK(varname(1)%chars() .EQ. "u" .AND. &
          varname(3)%chars() .EQ. "w", "copy: variable names")
END BLOCK

! Test 3: assign a monomial
BLOCK
  TYPE(Monomial3D_) :: m
  INTEGER(I4B), ALLOCATABLE :: degree(:, :)
  m = Monomial3D(n1=1, n2=2, n3=3, varname1="x", varname2="y", &
                 varname3="z")
  obj = m
  degree = obj%GetDegree()
  CALL OK(SIZE(degree, 1) .EQ. 1, "monomial: one term")
  CALL OK(ALL(degree(1, :) .EQ. [1, 2, 3]), "monomial: powers")
  CALL OK(ALL(ABS(obj%GetCoeff() - 1.0_DFP) .LT. tol), &
          "monomial: coefficient 1")
END BLOCK

! Test 4: assign a real scalar
BLOCK
  TYPE(String) :: varname(3)
  INTEGER(I4B), ALLOCATABLE :: degree(:, :)
  obj = 2.5_DFP
  degree = obj%GetDegree()
  varname = obj%GetVarname()
  CALL OK(ALL(degree .EQ. 0), "real: constant term")
  CALL OK(ALL(ABS(obj%GetCoeff() - 2.5_DFP) .LT. tol), "real: value")
  CALL OK(varname(1)%chars() .EQ. "x" .AND. &
          varname(2)%chars() .EQ. "y" .AND. &
          varname(3)%chars() .EQ. "z", "real: default names")
END BLOCK

! Test 5: assign an integer scalar
BLOCK
  obj = 4_I4B
  CALL OK(ALL(ABS(obj%GetCoeff() - 4.0_DFP) .LT. tol), "integer: value")
  CALL OK(obj%GetOrder() .EQ. 0, "integer: order 0")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main

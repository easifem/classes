!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Subtract 3D polynomials, monomials and scalars
!
! OPERATOR(-) returns a Polynomial3D_. Each operand may be a
! Polynomial3D_, a Monomial3D_ or a real or integer scalar; at least
! one operand is a polynomial or a monomial. Like terms are merged;
! terms that cancel stay in the result with a zero coefficient.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Monomial3D_Class, ONLY: Monomial3D
USE Monomial3D_Class, ONLY: Monomial3D_
USE Polynomial3D_Class, ONLY: OPERATOR(-)
USE Polynomial3D_Class, ONLY: Polynomial3D
USE Polynomial3D_Class, ONLY: Polynomial3D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B) :: degree(2, 3)
TYPE(Polynomial3D_) :: f, g
TYPE(Monomial3D_) :: m

CALL e%SetQuietMode(math%yes)

! f = x y + 2, g = 3 x y + z, m = z^2
degree(1, :) = [1, 1, 0]
degree(2, :) = [0, 0, 0]
f = Polynomial3D(coeff=[1.0_DFP, 2.0_DFP], degree=degree, &
                 varname1="x", varname2="y", varname3="z")
degree(2, :) = [0, 0, 1]
g = Polynomial3D(coeff=[3.0_DFP, 1.0_DFP], degree=degree, &
                 varname1="x", varname2="y", varname3="z")
m = Monomial3D(n1=0, n2=0, n3=2, varname1="x", varname2="y", &
               varname3="z")

! Test 1: f - g = -2 x y + 2 - z
BLOCK
  TYPE(Polynomial3D_) :: h
  h = f - g
  CALL OK(ABS(CoeffOf(h, [1, 1, 0]) + 2.0_DFP) .LT. tol, "f-g: x y")
  CALL OK(ABS(CoeffOf(h, [0, 0, 0]) - 2.0_DFP) .LT. tol, "f-g: const")
  CALL OK(ABS(CoeffOf(h, [0, 0, 1]) + 1.0_DFP) .LT. tol, "f-g: z")
END BLOCK

! Test 2: f - f has only zero coefficients
BLOCK
  TYPE(Polynomial3D_) :: h
  h = f - f
  CALL OK(ALL(ABS(h%GetCoeff()) .LT. tol), "f-f = 0")
END BLOCK

! Test 3: polynomial - monomial and monomial - polynomial
BLOCK
  TYPE(Polynomial3D_) :: h
  h = f - m
  CALL OK(ABS(CoeffOf(h, [0, 0, 2]) + 1.0_DFP) .LT. tol, "f-m: z^2")
  CALL OK(ABS(CoeffOf(h, [1, 1, 0]) - 1.0_DFP) .LT. tol, "f-m: x y")
  h = m - f
  CALL OK(ABS(CoeffOf(h, [0, 0, 2]) - 1.0_DFP) .LT. tol, "m-f: z^2")
  CALL OK(ABS(CoeffOf(h, [1, 1, 0]) + 1.0_DFP) .LT. tol, "m-f: x y")
  CALL OK(ABS(CoeffOf(h, [0, 0, 0]) + 2.0_DFP) .LT. tol, "m-f: const")
END BLOCK

! Test 4: polynomial - scalar and scalar - polynomial
BLOCK
  TYPE(Polynomial3D_) :: h
  h = f - 3.0_DFP
  CALL OK(ABS(CoeffOf(h, [0, 0, 0]) + 1.0_DFP) .LT. tol, "f-3.0")
  h = f - 3_I4B
  CALL OK(ABS(CoeffOf(h, [0, 0, 0]) + 1.0_DFP) .LT. tol, "f-3")
  h = 3.0_DFP - f
  CALL OK(ABS(CoeffOf(h, [0, 0, 0]) - 1.0_DFP) .LT. tol, "3.0-f: const")
  CALL OK(ABS(CoeffOf(h, [1, 1, 0]) + 1.0_DFP) .LT. tol, "3.0-f: x y")
  h = 3_I4B - f
  CALL OK(ABS(CoeffOf(h, [0, 0, 0]) - 1.0_DFP) .LT. tol, "3-f: const")
END BLOCK

! Test 5: monomial - monomial
BLOCK
  TYPE(Polynomial3D_) :: h
  TYPE(Monomial3D_) :: m2
  m2 = Monomial3D(n1=1, n2=0, n3=0, varname1="x", varname2="y", &
                  varname3="z")
  h = m - m2
  CALL OK(ABS(CoeffOf(h, [0, 0, 2]) - 1.0_DFP) .LT. tol, "m-m2: z^2")
  CALL OK(ABS(CoeffOf(h, [1, 0, 0]) + 1.0_DFP) .LT. tol, "m-m2: x")
END BLOCK

! Test 6: monomial - scalar and scalar - monomial
BLOCK
  TYPE(Polynomial3D_) :: h
  h = m - 1.5_DFP
  CALL OK(ABS(CoeffOf(h, [0, 0, 0]) + 1.5_DFP) .LT. tol, "m-1.5: const")
  CALL OK(ABS(CoeffOf(h, [0, 0, 2]) - 1.0_DFP) .LT. tol, "m-1.5: z^2")
  h = 2_I4B - m
  CALL OK(ABS(CoeffOf(h, [0, 0, 0]) - 2.0_DFP) .LT. tol, "2-m: const")
  CALL OK(ABS(CoeffOf(h, [0, 0, 2]) + 1.0_DFP) .LT. tol, "2-m: z^2")
END BLOCK

CALL f%DEALLOCATE()
CALL g%DEALLOCATE()

CONTAINS

! Sum of the coefficients of the terms with powers d
FUNCTION CoeffOf(p, d) RESULT(ans)
  TYPE(Polynomial3D_), INTENT(IN) :: p
  INTEGER(I4B), INTENT(IN) :: d(3)
  REAL(DFP) :: ans
  REAL(DFP), ALLOCATABLE :: c(:)
  INTEGER(I4B), ALLOCATABLE :: deg(:, :)
  INTEGER(I4B) :: ii
  c = p%GetCoeff()
  deg = p%GetDegree()
  ans = 0.0_DFP
  DO ii = 1, SIZE(c)
    IF (ALL(deg(ii, :) .EQ. d)) ans = ans + c(ii)
  END DO
END FUNCTION CoeffOf

END PROGRAM main

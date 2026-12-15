!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: BasisEval uses the coefficients of the object, for any order
!
! BasisEval takes only the points. The coefficients and scales come from
! the object. The test uses the Chebyshev polynomials, whose scales are
! not 1:
!
! T_0 = 1, T_1 = x, T_2 = 2x^2 - 1, T_3 = 4x^3 - 3x
!
! For order 0 the result holds only T_0. For order -1 the result is empty
! and nothing is written to it. BasisEvalGradient behaves the same way.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ChebyshevFirst1D_Class, ONLY: ChebyshevFirst1D_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 3
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: x(3) = [-1.0_DFP, 0.4_DFP, 1.0_DFP]
TYPE(ChebyshevFirst1D_) :: obj
REAL(DFP) :: cf(0:n - 1, 2), sc(0:n - 1, 2)
REAL(DFP), ALLOCATABLE :: vec(:), mat(:, :)

CALL e%SetQuietMode(math%yes)

CALL obj%GetCoeffScale(n=n, coeff=cf, scale=sc)

! Test 1: order 3, the scales stored in the object are used
CALL obj%Initiate(varname="x", n=n, coeff=cf, scale=sc)

vec = obj%BasisEval(x=x(2))
CALL OK(SIZE(vec) .EQ. n + 1, "order 3: scalar version returns 4 values")
CALL OK(ALL(ABS(vec - [1.0_DFP, x(2), 2.0_DFP * x(2)**2 - 1.0_DFP, &
                       4.0_DFP * x(2)**3 - 3.0_DFP * x(2)]) .LT. tol), &
        "order 3: scalar version gives T_0 to T_3")

mat = obj%BasisEval(x=x)
CALL OK(ALL(SHAPE(mat) .EQ. [SIZE(x), n + 1]), "order 3: shape is 3 by 4")
CALL OK(ALL(ABS(mat(:, 1) - 1.0_DFP) .LT. tol), "column 1 is T_0")
CALL OK(ALL(ABS(mat(:, 2) - x) .LT. tol), "column 2 is T_1")
CALL OK(ALL(ABS(mat(:, 3) - (2.0_DFP * x**2 - 1.0_DFP)) .LT. tol), &
        "column 3 is T_2")
CALL OK(ALL(ABS(mat(:, 4) - (4.0_DFP * x**3 - 3.0_DFP * x)) .LT. tol), &
        "column 4 is T_3")

! Test 2: order 0 gives only T_0
CALL obj%Initiate(varname="x", n=0_I4B, coeff=cf, scale=sc)

vec = obj%BasisEval(x=x(2))
CALL OK(SIZE(vec) .EQ. 1, "order 0: scalar version returns one value")
CALL OK(ALL(ABS(vec - 1.0_DFP) .LT. tol), "order 0: the value is 1")

mat = obj%BasisEval(x=x)
CALL OK(ALL(SHAPE(mat) .EQ. [SIZE(x), 1]), "order 0: shape is 3 by 1")
CALL OK(ALL(ABS(mat - 1.0_DFP) .LT. tol), "order 0: all values are 1")

! Test 3: order -1 gives an empty result
CALL obj%Initiate(varname="x", n=-1_I4B, coeff=cf, scale=sc)

vec = obj%BasisEval(x=x(2))
CALL OK(SIZE(vec) .EQ. 0, "order -1: scalar version is empty")
mat = obj%BasisEval(x=x)
CALL OK(ALL(SHAPE(mat) .EQ. [SIZE(x), 0]), "order -1: shape is 3 by 0")

vec = obj%BasisEvalGradient(x=x(2), coeff=cf, scale=sc)
CALL OK(SIZE(vec) .EQ. 0, "order -1: scalar gradient is empty")
mat = obj%BasisEvalGradient(x=x, coeff=cf, scale=sc)
CALL OK(ALL(SHAPE(mat) .EQ. [SIZE(x), 0]), &
        "order -1: shape of gradient is 3 by 0")

CALL obj%DEALLOCATE()

END PROGRAM main

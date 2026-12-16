!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Initiate a 3D element with two entries in the basis parameters

PROGRAM main
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypePolynomialOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE
TYPE(BasisOpt_) :: obj
INTEGER(I4B) :: basisType(3), intBuffer(3)
REAL(DFP) :: alpha(3), beta(3), lambda(3), realBuffer(3)
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Only the first two entries are passed below. The third entry comes after
! them in memory, so it shows up in the result if the routine reads past
! the argument.
intBuffer = [TypePolynomialOpt%Jacobi, TypePolynomialOpt%Legendre, 99_I4B]
realBuffer = [1.0_DFP, 2.0_DFP, 99.0_DFP]

CALL obj%Initiate(elemType=TypeElemNameOpt%Hexahedron, nsd=3_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, basisType=intBuffer(1:2), &
                  alpha=realBuffer(1:2), beta=realBuffer(1:2), &
                  lambda=realBuffer(1:2))
CALL obj%GetParam(basisType=basisType, alpha=alpha, beta=beta, &
                  lambda=lambda)

! Test 1: the first two directions get the given values
BLOCK
  CALL OK(ALL(basisType(1:2) .EQ. intBuffer(1:2)), "given: basisType")
  CALL OK(ALL(ABS(alpha(1:2) - realBuffer(1:2)) .LT. tol), "given: alpha")
  CALL OK(ALL(ABS(beta(1:2) - realBuffer(1:2)) .LT. tol), "given: beta")
  CALL OK(ALL(ABS(lambda(1:2) - realBuffer(1:2)) .LT. tol), &
          "given: lambda")
END BLOCK

! Test 2: the third direction keeps the default values
BLOCK
  CALL OK(basisType(3) .EQ. TypePolynomialOpt%Monomial, &
          "default: basisType")
  CALL OK(ABS(alpha(3)) .LT. tol, "default: alpha")
  CALL OK(ABS(beta(3)) .LT. tol, "default: beta")
  CALL OK(ABS(lambda(3) - 0.5_DFP) .LT. tol, "default: lambda")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main

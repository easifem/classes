!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Jacobi1D_Pointer with orthonormal polynomials

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Jacobi1D_Class, ONLY: Jacobi1D_
USE Jacobi1D_Class, ONLY: Jacobi1D_Pointer
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: orthonormal Legendre, P0 = 1/sqrt(2) and P1 = sqrt(3/2) x
BLOCK
  CLASS(Jacobi1D_), POINTER :: obj
  REAL(DFP) :: vals(2)

  obj => Jacobi1D_Pointer(varname="x", n=1_I4B, alpha=0.0_DFP, &
                          beta=0.0_DFP, isOrthonormal=math%yes)

  vals = obj%BasisEval(0.5_DFP)
  CALL OK(ABS(vals(1) - SQRT(0.5_DFP)) .LT. tol, "Legendre: P0")
  CALL OK(ABS(vals(2) - 0.5_DFP * SQRT(1.5_DFP)) .LT. tol, &
          "Legendre: P1(0.5) from BasisEval")
  CALL OK(ABS(obj%Eval(0.5_DFP) - vals(2)) .LT. tol, &
          "Legendre: P1(0.5) from Eval")
  CALL OK(ABS(obj%EvalGradient(0.5_DFP) - SQRT(1.5_DFP)) .LT. tol, &
          "Legendre: gradient of P1")

  CALL obj%DEALLOCATE()
  DEALLOCATE (obj)
END BLOCK

! Test 2: the integrals of w Pi Pj give the identity matrix
CALL CheckGram(alpha=0.0_DFP, beta=0.0_DFP, label="alpha = beta = 0")
CALL CheckGram(alpha=1.0_DFP, beta=1.0_DFP, label="alpha = beta = 1")

! Test 3: without isOrthonormal the polynomial of order 0 is 1
BLOCK
  CLASS(Jacobi1D_), POINTER :: obj

  obj => Jacobi1D_Pointer(varname="x", n=1_I4B, alpha=0.0_DFP, &
                          beta=0.0_DFP, isMonic=math%yes)
  CALL OK(ABS(obj%P0(0.5_DFP) - 1.0_DFP) .LT. tol, "monic: P0 = 1")

  CALL obj%DEALLOCATE()
  DEALLOCATE (obj)
END BLOCK

CONTAINS

SUBROUTINE CheckGram(alpha, beta, label)
  REAL(DFP), INTENT(IN) :: alpha
  !! first Jacobi parameter
  REAL(DFP), INTENT(IN) :: beta
  !! second Jacobi parameter
  CHARACTER(LEN=*), INTENT(IN) :: label
  !! label of the check

  INTEGER(I4B), PARAMETER :: n = 3
  !! order of the polynomial
  INTEGER(I4B), PARAMETER :: nq = 5
  !! number of Gauss points, exact up to degree 9

  CLASS(Jacobi1D_), POINTER :: obj
  CLASS(Jacobi1D_), POINTER :: rule
  REAL(DFP), ALLOCATABLE :: quad(:, :)
  REAL(DFP) :: vals(nq, n + 1), gram(n + 1, n + 1), expected
  INTEGER(I4B) :: ii, jj
  LOGICAL :: isok

  obj => Jacobi1D_Pointer(varname="x", n=n, alpha=alpha, beta=beta, &
                          isOrthonormal=math%yes)
  rule => Jacobi1D_Pointer(varname="x", n=nq, alpha=alpha, beta=beta)

  quad = rule%GaussQuadrature()
  vals = obj%BasisEval(quad(:, 1))

  isok = .TRUE.
  DO jj = 1, n + 1
    DO ii = 1, n + 1
      gram(ii, jj) = SUM(quad(:, 2) * vals(:, ii) * vals(:, jj))
      expected = MERGE(1.0_DFP, 0.0_DFP, ii .EQ. jj)
      isok = isok .AND. ABS(gram(ii, jj) - expected) .LT. tol
    END DO
  END DO
  CALL OK(isok, "orthonormal up to order 3: "//label)

  CALL obj%DEALLOCATE()
  DEALLOCATE (obj)
  CALL rule%DEALLOCATE()
  DEALLOCATE (rule)
END SUBROUTINE CheckGram

END PROGRAM main

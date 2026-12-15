!> author: Shion Shimizu
! date: 2026-11-25
! summary: Elastic compliance of the parameters of a point
!
! The compliance times the tangent of the same parameters is the identity.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: invCe Ce = I for K = 100, G = 60
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP) :: Ce(6, 6), invCe(6, 6), prod(6, 6)
  INTEGER(I4B) :: ii

  CALL obj%GetElasticTangent(props=[100.0_DFP, 60.0_DFP], Ce=Ce)
  CALL obj%GetElasticCompliance(props=[100.0_DFP, 60.0_DFP], invCe=invCe)
  prod = MATMUL(invCe, Ce)
  DO ii = 1, 6
    prod(ii, ii) = prod(ii, ii) - math%one
  END DO

  CALL OK(MAXVAL(ABS(prod)) .LT. tol, &
          "GetElasticCompliance: inverse of the tangent")
END BLOCK
END PROGRAM main

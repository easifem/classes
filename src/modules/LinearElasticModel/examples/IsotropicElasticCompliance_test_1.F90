!> author: Shion Shimizu
! date: 2026-11-23
! summary: Isotropic elastic compliance
!
! The compliance is the inverse of the tangent.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinearElasticModel_Class, ONLY: IsotropicElasticCompliance
USE LinearElasticModel_Class, ONLY: IsotropicElasticTangent
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: the inverse of the tangent
BLOCK
  REAL(DFP) :: Ce(6, 6), invCe(6, 6), eye(6, 6)
  INTEGER(I4B) :: ii

  Ce = IsotropicElasticTangent(bulkModulus=100.0_DFP, shearModulus=60.0_DFP)
  invCe = IsotropicElasticCompliance(bulkModulus=100.0_DFP, &
                                     shearModulus=60.0_DFP)
  eye = math%zero
  DO ii = 1, 6
    eye(ii, ii) = math%one
  END DO

  CALL OK(MAXVAL(ABS(MATMUL(Ce, invCe) - eye)) .LT. tol, &
          "IsotropicElasticCompliance: inverse of the tangent")
END BLOCK
END PROGRAM main

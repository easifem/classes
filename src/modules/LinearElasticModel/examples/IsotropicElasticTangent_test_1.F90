!> author: Shion Shimizu
! date: 2026-11-23
! summary: Isotropic elastic tangent
!
! K = 100 and G = 60 give C11 = 180, C12 = 60 and C44 = 60.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinearElasticModel_Class, ONLY: IsotropicElasticTangent
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: the entries of the tangent
BLOCK
  REAL(DFP) :: Ce(6, 6)

  Ce = IsotropicElasticTangent(bulkModulus=100.0_DFP, shearModulus=60.0_DFP)

  CALL OK(ABS(Ce(1, 1) - 180.0_DFP) .LT. tol .AND. &
          ABS(Ce(2, 3) - 60.0_DFP) .LT. tol .AND. &
          ABS(Ce(5, 5) - 60.0_DFP) .LT. tol .AND. &
          ABS(Ce(1, 5)) .LT. tol, "IsotropicElasticTangent: entries")
END BLOCK
END PROGRAM main

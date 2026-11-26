!> author: Shion Shimizu
! date: 2026-11-23
! summary: Elastic tangent of a point
!
! K = 100 and G = 60 give C11 = K + 4G/3 = 180,
! C12 = K - 2G/3 = 60 and C44 = G = 60.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: the entries of the isotropic tangent
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP) :: Ce(6, 6)

  CALL obj%GetElasticTangent(props=[100.0_DFP, 60.0_DFP], Ce=Ce)

  CALL OK(ABS(Ce(1, 1) - 180.0_DFP) .LT. tol, "GetElasticTangent: C11")
  CALL OK(ABS(Ce(1, 2) - 60.0_DFP) .LT. tol, "GetElasticTangent: C12")
  CALL OK(ABS(Ce(4, 4) - 60.0_DFP) .LT. tol, "GetElasticTangent: C44")
  CALL OK(ABS(Ce(1, 4)) .LT. tol, "GetElasticTangent: C14 is zero")
  CALL OK(MAXVAL(ABS(Ce - TRANSPOSE(Ce))) .LT. tol, &
          "GetElasticTangent: symmetric")
END BLOCK
END PROGRAM main

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Elastic compliance of the default parameters
!
! The inverse of the tangent of GetC.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE PlasticTestModel_Class, ONLY: PlasticTestModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: 3D
BLOCK
  TYPE(PlasticTestModel_) :: obj
  TYPE(LinearElasticModel_) :: linear
  REAL(DFP) :: C(6, 6), invC(6, 6)
  INTEGER(I4B) :: nrow, ncol, ii

  CALL linear%SetBulkShearModulus(bulkModulus=100.0_DFP, &
                                  shearModulus=60.0_DFP)
  CALL obj%SetElasticModel(linear)

  CALL obj%GetC(C=C, nrow=nrow, ncol=ncol)
  CALL obj%GetInvC(invC=invC, nrow=nrow, ncol=ncol)
  C = MATMUL(invC, C)
  DO ii = 1, 6
    C(ii, ii) = C(ii, ii) - math%one
  END DO
  CALL OK(nrow .EQ. 6 .AND. MAXVAL(ABS(C)) .LT. tol, &
          "GetInvC: inverse of GetC")
END BLOCK
END PROGRAM main

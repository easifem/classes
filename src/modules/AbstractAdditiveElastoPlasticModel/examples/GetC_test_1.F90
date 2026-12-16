!> author: Shion Shimizu
! date: 2026-11-25
! summary: Elastic tangent of the default parameters
!
! 6x6 in 3D and 3x3 in plane strain, with the flags of the model.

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

! Test 1: 3D and plane strain
BLOCK
  TYPE(PlasticTestModel_) :: obj
  TYPE(LinearElasticModel_) :: linear
  REAL(DFP) :: C(6, 6)
  INTEGER(I4B) :: nrow, ncol

  CALL linear%SetBulkShearModulus(bulkModulus=100.0_DFP, &
                                  shearModulus=60.0_DFP)
  CALL obj%SetElasticModel(linear)

  CALL obj%GetC(C=C, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 6 .AND. ncol .EQ. 6, "GetC: 6x6 in 3D")
  CALL OK(ABS(C(1, 1) - 180.0_DFP) .LT. tol, "GetC: K + 4G/3")
  CALL obj%SetPlaneStrain(.TRUE.)
  CALL obj%GetC(C=C, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 3 .AND. ABS(C(3, 3) - 60.0_DFP) .LT. tol, &
          "GetC: plane strain")
END BLOCK
END PROGRAM main

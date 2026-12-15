!> author: Shion Shimizu
! date: 2026-11-23
! summary: Elastic tangent of the default parameters
!
! 3D gives the 6x6 tangent. Plane strain gives the 3x3 part
! [11, 22, 12]. Plane stress gives the condensed 3x3 tangent.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: 3D
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP) :: C(6, 6)
  INTEGER(I4B) :: nrow, ncol

  CALL obj%SetBulkShearModulus(bulkModulus=100.0_DFP, &
                               shearModulus=60.0_DFP)
  CALL obj%GetC(C=C, nrow=nrow, ncol=ncol)

  CALL OK(nrow .EQ. 6 .AND. ncol .EQ. 6, "GetC: 6x6 in 3D")
  CALL OK(ABS(C(1, 1) - 180.0_DFP) .LT. tol .AND. &
          ABS(C(4, 4) - 60.0_DFP) .LT. tol, "GetC: 3D entries")
END BLOCK

! Test 2: plane strain
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP) :: C(6, 6)
  INTEGER(I4B) :: nrow, ncol

  CALL obj%SetBulkShearModulus(bulkModulus=100.0_DFP, &
                               shearModulus=60.0_DFP)
  CALL obj%SetPlaneStrain(.TRUE.)
  CALL obj%GetC(C=C, nrow=nrow, ncol=ncol)

  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 3, "GetC: 3x3 in plane strain")
  CALL OK(ABS(C(1, 1) - 180.0_DFP) .LT. tol .AND. &
          ABS(C(1, 2) - 60.0_DFP) .LT. tol .AND. &
          ABS(C(3, 3) - 60.0_DFP) .LT. tol, "GetC: plane strain entries")
END BLOCK

! Test 3: plane stress, C11 = E / (1 - nu**2) = 160, C12 = nu C11
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP) :: C(6, 6)
  INTEGER(I4B) :: nrow, ncol

  CALL obj%SetBulkShearModulus(bulkModulus=100.0_DFP, &
                               shearModulus=60.0_DFP)
  CALL obj%SetPlaneStress(.TRUE.)
  CALL obj%GetC(C=C, nrow=nrow, ncol=ncol)

  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 3, "GetC: 3x3 in plane stress")
  CALL OK(ABS(C(1, 1) - 160.0_DFP) .LT. tol .AND. &
          ABS(C(1, 2) - 40.0_DFP) .LT. tol .AND. &
          ABS(C(3, 3) - 60.0_DFP) .LT. tol, "GetC: plane stress entries")
END BLOCK
END PROGRAM main

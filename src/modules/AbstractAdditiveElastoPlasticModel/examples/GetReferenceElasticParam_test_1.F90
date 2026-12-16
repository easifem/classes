!> author: Shion Shimizu
! date: 2026-11-25
! summary: Reference bulk and shear modulus
!
! From the elastic block.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE PlasticTestModel_Class, ONLY: PlasticTestModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: K and G
BLOCK
  TYPE(PlasticTestModel_) :: obj
  TYPE(LinearElasticModel_) :: linear
  REAL(DFP) :: KK, GG

  CALL linear%SetBulkShearModulus(bulkModulus=100.0_DFP, &
                                  shearModulus=60.0_DFP)
  CALL obj%SetElasticModel(linear)

  CALL obj%GetReferenceElasticParam(props=[100.0_DFP, 60.0_DFP, math%two], &
                                    bulkModulus=KK, shearModulus=GG)
  CALL OK(ABS(KK - 100.0_DFP) .LT. tol .AND. ABS(GG - 60.0_DFP) .LT. tol, &
          "GetReferenceElasticParam: K and G")
END BLOCK
END PROGRAM main

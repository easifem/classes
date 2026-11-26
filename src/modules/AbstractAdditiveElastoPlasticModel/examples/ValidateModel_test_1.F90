!> author: Shion Shimizu
! date: 2026-11-25
! summary: Check the model before use
!
! An elastic model is needed, and it must be supported.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE PlasticTestModel_Class, ONLY: AnisotropicTestElastic_
USE PlasticTestModel_Class, ONLY: PlasticTestModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: no elastic model, a linear one, an anisotropic one
BLOCK
  TYPE(PlasticTestModel_) :: obj
  TYPE(LinearElasticModel_) :: linear
  TYPE(AnisotropicTestElastic_) :: aniso
  LOGICAL(LGT) :: isok
  CHARACTER(:), ALLOCATABLE :: msg

  CALL linear%SetBulkShearModulus(bulkModulus=100.0_DFP, &
                                  shearModulus=60.0_DFP)

  CALL obj%ValidateModel(isok=isok, msg=msg)
  CALL OK(.NOT. isok .AND. LEN(msg) .GT. 0, "ValidateModel: not set")
  CALL obj%SetElasticModel(linear)
  CALL obj%ValidateModel(isok=isok, msg=msg)
  CALL OK(isok, "ValidateModel: linear")
  CALL obj%SetElasticModel(aniso)
  CALL obj%ValidateModel(isok=isok, msg=msg)
  CALL OK(.NOT. isok, "ValidateModel: anisotropic")
END BLOCK
END PROGRAM main

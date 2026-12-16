!> author: Shion Shimizu
! date: 2026-11-25
! summary: Check the model before use
!
! The model needs an elastic model. Its own `ValidateModel` must pass,
! and the model must support it.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticityOpt_Class, ONLY: TypeElasticityOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE PlasticTestModel_Class, ONLY: PlasticTestModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: no elastic model, an isotropic one, an orthotropic one
BLOCK
  TYPE(PlasticTestModel_) :: obj
  TYPE(LinearElasticModel_) :: linear, ortho
  LOGICAL(LGT) :: isok
  CHARACTER(:), ALLOCATABLE :: msg

  CALL linear%SetBulkShearModulus(bulkModulus=100.0_DFP, &
                                  shearModulus=60.0_DFP)
  CALL ortho%SetElasticityType(TypeElasticityOpt%orthotropic)

  CALL obj%ValidateModel(isok=isok, msg=msg)
  CALL OK(.NOT. isok .AND. LEN(msg) .GT. 0, "ValidateModel: not set")
  CALL obj%SetElasticModel(linear)
  CALL obj%ValidateModel(isok=isok, msg=msg)
  CALL OK(isok .AND. LEN(msg) .EQ. 0, "ValidateModel: isotropic")
  CALL obj%SetElasticModel(ortho)
  CALL obj%ValidateModel(isok=isok, msg=msg)
  CALL OK(.NOT. isok .AND. INDEX(msg, "not supported") .GT. 0, &
          "ValidateModel: orthotropic is not supported")
END BLOCK

! Test 2: the ValidateModel of the elastic model fails first
BLOCK
  TYPE(PlasticTestModel_) :: obj
  TYPE(LinearElasticModel_) :: linear
  LOGICAL(LGT) :: isok
  CHARACTER(:), ALLOCATABLE :: msg

  ! transverse isotropy without symmetryAxis
  CALL linear%SetElasticityType(TypeElasticityOpt%transIsotropic)
  CALL obj%SetElasticModel(linear)
  CALL obj%ValidateModel(isok=isok, msg=msg)
  CALL OK(.NOT. isok .AND. INDEX(msg, "symmetryAxis") .GT. 0, &
          "ValidateModel: message of the elastic model")
END BLOCK
END PROGRAM main

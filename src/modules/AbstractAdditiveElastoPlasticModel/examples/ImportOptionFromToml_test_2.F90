!> author: Shion Shimizu
! date: 2026-11-26
! summary: Import the options of the elastic model
!
! The keys `elasticity` and `symmetryAxis` configure the
! `LinearElasticModel_` before `SetElasticModel`, so the elastic block
! has the size of the type. The test model supports no elasticity but
! isotropic, so `ValidateModel` refuses the other types. It also reports
! an unknown name.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticityOpt_Class, ONLY: TypeElasticityOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: LGT
USE PlasticTestModel_Class, ONLY: PlasticTestModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: orthotropic
BLOCK
  TYPE(PlasticTestModel_) :: obj
  LOGICAL(LGT) :: isok
  CHARACTER(:), ALLOCATABLE :: msg

  CALL obj%ImportFromToml(tomlName="orthotropic", &
                          filename="./toml/model.toml")
  CALL OK(obj%GetElasticityType() .EQ. TypeElasticityOpt%orthotropic, &
          "ImportOptionFromToml: orthotropic type")
  CALL OK(ALL([obj%GetElasticPropsSize(), SIZE(obj%GetDefaultProps()), &
               obj%GetTotalInputs(), obj%GetInputSize(1)] .EQ. &
              [9, 10, 4, 3]), "ImportOptionFromToml: orthotropic sizes")
  CALL OK(obj%GetInputPropName(3) .EQ. "G" .AND. &
          obj%GetInputPropName(4) .EQ. "sy", &
          "ImportOptionFromToml: orthotropic input names")

  CALL obj%ValidateModel(isok=isok, msg=msg)
  CALL OK(.NOT. isok .AND. INDEX(msg, "not supported") .GT. 0, &
          "ImportOptionFromToml: orthotropic is not supported")
END BLOCK

! Test 2: transversely isotropic about y
BLOCK
  TYPE(PlasticTestModel_) :: obj

  CALL obj%ImportFromToml(tomlName="transverse", &
                          filename="./toml/model.toml")
  CALL OK(ALL([obj%GetElasticityType(), obj%GetElasticPropsSize()] .EQ. &
              [TypeElasticityOpt%transIsotropic, 5]), &
          "ImportOptionFromToml: transversely isotropic")
  CALL OK(ALL([obj%GetInputSize(1), obj%GetInputSize(3), &
               obj%GetTotalInputValues()] .EQ. [2, 1, 6]), &
          "ImportOptionFromToml: transversely isotropic inputs")
END BLOCK

! Test 3: unknown elasticity
BLOCK
  TYPE(PlasticTestModel_) :: obj
  LOGICAL(LGT) :: isok
  CHARACTER(:), ALLOCATABLE :: msg

  CALL obj%ImportFromToml(tomlName="unknown", filename="./toml/model.toml")
  CALL obj%ValidateModel(isok=isok, msg=msg)
  CALL OK(.NOT. isok .AND. INDEX(msg, "not known") .GT. 0, &
          "ImportOptionFromToml: unknown elasticity")
END BLOCK
END PROGRAM main

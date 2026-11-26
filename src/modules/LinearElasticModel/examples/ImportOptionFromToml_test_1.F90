!> author: Shion Shimizu
! date: 2026-11-26
! summary: Import the options elasticity and symmetryAxis
!
! The options set the elasticity type before the import reads the
! property name of each input. An unknown name gives an unknown type, and
! ValidateModel reports it.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticityOpt_Class, ONLY: TypeElasticityOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: LGT
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./toml/model.toml"

CALL e%SetQuietMode(math%yes)

! Test 1: isotropic by default
BLOCK
  TYPE(LinearElasticModel_) :: obj

  CALL obj%ImportFromToml(tomlName="isotropic", filename=filename)
  CALL OK(obj%GetElasticityType() .EQ. TypeElasticityOpt%isotropic, &
          "ImportOptionFromToml: isotropic")
  CALL OK(obj%GetInputPropName(1) .EQ. "E" .AND. &
          obj%GetInputPropName(2) .EQ. "nu", &
          "ImportOptionFromToml: isotropic input names")
END BLOCK

! Test 2: orthotropic
BLOCK
  TYPE(LinearElasticModel_) :: obj

  CALL obj%ImportFromToml(tomlName="orthotropic", filename=filename)
  CALL OK(obj%GetElasticityType() .EQ. TypeElasticityOpt%orthotropic, &
          "ImportOptionFromToml: orthotropic")
  CALL OK(obj%GetInputPropName(3) .EQ. "G" .AND. &
          SIZE(obj%GetDefaultProps()) .EQ. 9, &
          "ImportOptionFromToml: orthotropic inputs and parameters")
END BLOCK

! Test 3: transversely isotropic, names in any case
BLOCK
  TYPE(LinearElasticModel_) :: obj
  LOGICAL(LGT) :: isok

  CALL obj%ImportFromToml(tomlName="transverse", filename=filename)
  CALL obj%ValidateModel(isok=isok)
  CALL OK(obj%GetElasticityType() .EQ. TypeElasticityOpt%transIsotropic &
          .AND. isok, "ImportOptionFromToml: transversely isotropic")
END BLOCK

! Test 4: transversely isotropic without symmetryAxis
BLOCK
  TYPE(LinearElasticModel_) :: obj
  LOGICAL(LGT) :: isok

  CALL obj%ImportFromToml(tomlName="transverseNoAxis", filename=filename)
  CALL obj%ValidateModel(isok=isok)
  CALL OK(.NOT. isok, "ImportOptionFromToml: no symmetryAxis")
END BLOCK

! Test 5: anisotropic
BLOCK
  TYPE(LinearElasticModel_) :: obj

  CALL obj%ImportFromToml(tomlName="anisotropic", filename=filename)
  CALL OK(obj%GetElasticityType() .EQ. TypeElasticityOpt%anisotropic &
          .AND. obj%GetInputPropName(1) .EQ. "C", &
          "ImportOptionFromToml: anisotropic")
END BLOCK

! Test 6: unknown elasticity
BLOCK
  TYPE(LinearElasticModel_) :: obj
  LOGICAL(LGT) :: isok
  CHARACTER(:), ALLOCATABLE :: msg

  CALL obj%ImportFromToml(tomlName="unknown", filename=filename)
  CALL obj%ValidateModel(isok=isok, msg=msg)
  CALL OK(.NOT. isok .AND. INDEX(msg, "not known") .GT. 0, &
          "ImportOptionFromToml: unknown elasticity")
END BLOCK
END PROGRAM main

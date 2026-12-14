!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import a linear elastic model from a toml file
!
! ImportFromToml reads the name of the model, its options and, for each
! input, the name of a property of the material. The table holds no
! value of a parameter. The file ImportFromToml_test_1.toml has two
! tables:
!
! - [iso]: isotropic, E and nu are the properties "E" and "nu".
! - [aniso]: anisotropic, the stiffness is the property "C".
!
! The test calls the file version (tomlName and filename), which reads
! the table and calls the type-bound ImportFromToml1.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticityOpt_Class, ONLY: TypeElasticityOpt
USE ExceptionHandler_Class, ONLY: e
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "ImportFromToml_test_1.toml"

CALL e%SetQuietMode(math%yes)

! Test 1: isotropic
BLOCK
  TYPE(LinearElasticModel_) :: obj

  CALL obj%ImportFromToml(tomlName="iso", filename=filename)

  CALL OK(obj%GetName() .EQ. "iso", "iso: name")
  CALL OK(obj%GetElasticityType() .EQ. TypeElasticityOpt%isotropic, &
          "iso: type")
  CALL OK(obj%GetInputPropName(1) .EQ. "E" .AND. &
          obj%GetInputPropName(2) .EQ. "nu", "iso: names of properties")
END BLOCK

! Test 2: anisotropic
BLOCK
  TYPE(LinearElasticModel_) :: obj

  CALL obj%ImportFromToml(tomlName="aniso", filename=filename)

  CALL OK(obj%GetElasticityType() .EQ. TypeElasticityOpt%anisotropic, &
          "aniso: type")
  CALL OK(obj%GetInputPropName(1) .EQ. "C", "aniso: name of property")
  CALL OK(SIZE(obj%GetDefaultProps()) .EQ. 21, "aniso: 21 parameters")
END BLOCK
END PROGRAM main

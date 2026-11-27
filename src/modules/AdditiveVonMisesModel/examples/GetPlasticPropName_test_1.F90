!> author: Shion Shimizu
! date: 2026-11-26
! summary: Name of a plastic parameter
!
! The plastic names, and their place after the elastic block in the names of
! the model and of its inputs.

PROGRAM main
USE AdditiveVonMisesModel_Class, ONLY: AdditiveVonMisesModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: plastic names
BLOCK
  TYPE(AdditiveVonMisesModel_) :: obj

  CALL OK(obj%GetPlasticPropName(1) .EQ. "yieldStress", &
          "GetPlasticPropName: 1")
  CALL OK(obj%GetPlasticPropName(2) .EQ. "hardeningModulus", &
          "GetPlasticPropName: 2")
  CALL OK(obj%GetPlasticPropName(3) .EQ. "kinematicHardeningModulus", &
          "GetPlasticPropName: 3")
  CALL OK(LEN(obj%GetPlasticPropName(4)) .EQ. 0, &
          "GetPlasticPropName: out of range")
END BLOCK

! Test 2: names of the model with its elastic block
BLOCK
  TYPE(AdditiveVonMisesModel_) :: obj
  TYPE(LinearElasticModel_) :: linear

  CALL obj%SetElasticModel(linear)
  CALL OK(obj%GetPropName(2) .EQ. "shearModulus" .AND. &
          obj%GetPropName(3) .EQ. "yieldStress", &
          "GetPlasticPropName: after the elastic block")
  CALL OK(obj%GetInputName(6) .EQ. "yieldStress", &
          "GetPlasticPropName: input after the elastic inputs")
END BLOCK
END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the elasticity type of a linear elastic model
!
! GetElasticityType returns the integer code of the elasticity type,
! one of TypeElasticityOpt%isotropic, %anisotropic, %orthotropic and
! %transIsotropic.
!
! The tests check the code for an isotropic model, and after
! SetElasticityType changes it to orthotropic.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticityOpt_Class, ONLY: TypeElasticityOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(LinearElasticModel_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: isotropic
CALL obj%SetElasticParam(youngsModulus=2.5_DFP, poissonRatio=0.25_DFP)
CALL OK(obj%GetElasticityType() .EQ. TypeElasticityOpt%isotropic, &
        "isotropic")

! Test 2: changed by SetElasticityType
CALL obj%SetElasticityType(TypeElasticityOpt%orthotropic)
CALL OK(obj%GetElasticityType() .EQ. TypeElasticityOpt%orthotropic, &
        "orthotropic")

CALL obj%DEALLOCATE()

END PROGRAM main

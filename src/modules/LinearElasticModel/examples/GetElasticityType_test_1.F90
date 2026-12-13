!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the elasticity type of a linear elastic model
!
! GetElasticityType returns the integer code of the elasticity type,
! one of TypeElasticityOpt%isotropic, %anisotropic, %orthotropic and
! %transIsotropic.
!
! The tests check the code for an isotropic model, after SetParam
! changes it to orthotropic, and after DEALLOCATE (-1).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE LinearElasticModel_Class, ONLY: TypeElasticityOpt
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(LinearElasticModel_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: isotropic
CALL obj%Initiate(elasticityType=TypeElasticityOpt%isotropic, &
                  youngsModulus=2.5_DFP, poissonRatio=0.25_DFP)
CALL OK(obj%GetElasticityType() .EQ. TypeElasticityOpt%isotropic, &
        "isotropic")

! Test 2: changed by SetParam
CALL obj%SetParam(elasticityType=TypeElasticityOpt%orthotropic)
CALL OK(obj%GetElasticityType() .EQ. TypeElasticityOpt%orthotropic, &
        "orthotropic")

! Test 3: after DEALLOCATE
CALL obj%DEALLOCATE()
CALL OK(obj%GetElasticityType() .EQ. -1, "-1 after DEALLOCATE")

END PROGRAM main

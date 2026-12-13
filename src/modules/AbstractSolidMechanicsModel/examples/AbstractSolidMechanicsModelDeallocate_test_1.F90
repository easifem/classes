!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Reset the data of the abstract solid model
!
! AbstractSolidMechanicsModelDeallocate resets the data that
! AbstractSolidMechanicsModel_ and its parent AbstractMaterialModel_
! hold. It does not touch the data of the child type. The test uses
! the child LinearElasticModel_, initiated as a plane-stress model.
!
! The tests check that, after the call:
!
! - the model is not initiated,
! - the plane-stress and plane-strain flags are false.

PROGRAM main
USE AbstractSolidMechanicsModel_Class, ONLY: &
  AbstractSolidMechanicsModelDeallocate
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE LinearElasticModel_Class, ONLY: TypeElasticityOpt
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(LinearElasticModel_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elasticityType=TypeElasticityOpt%isotropic, &
                  isPlaneStress=math%yes, poissonRatio=0.3_DFP, &
                  youngsModulus=1.0_DFP)
CALL obj%SetPlaneStrain(math%yes)

! Test 1: data before the call
CALL OK(obj%isInitiated() .AND. obj%isPlaneStress() .AND. &
        obj%isPlaneStrain(), "before the call")

CALL AbstractSolidMechanicsModelDeallocate(obj)

! Test 2: the model is not initiated
CALL OK(.NOT. obj%isInitiated(), "isInitiated is false")

! Test 3: the flags are reset
CALL OK(.NOT. obj%isPlaneStress(), "isPlaneStress is false")
CALL OK(.NOT. obj%isPlaneStrain(), "isPlaneStrain is false")

END PROGRAM main

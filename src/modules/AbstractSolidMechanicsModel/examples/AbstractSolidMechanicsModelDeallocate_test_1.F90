!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Reset the data of the abstract solid model
!
! AbstractSolidMechanicsModelDeallocate resets the data that
! AbstractSolidMechanicsModel_ and its parent AbstractMaterialModel_
! hold. It does not touch the data of the child type. The test uses
! the child LinearElasticModel_, set up with SetElasticParam.
!
! A model is either plane stress or plane strain, so each flag is
! checked in its own case. The tests check that, after the call:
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
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(LinearElasticModel_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: a plane-stress model
CALL obj%SetElasticParam(youngsModulus=1.0_DFP, poissonRatio=0.3_DFP)
CALL obj%SetPlaneStress(math%yes)
CALL OK(obj%isInitiated() .AND. obj%isPlaneStress(), &
        "plane stress: before the call")

CALL AbstractSolidMechanicsModelDeallocate(obj)
CALL OK(.NOT. obj%isInitiated(), "plane stress: isInitiated is false")
CALL OK(.NOT. (obj%isPlaneStress() .OR. obj%isPlaneStrain()), &
        "plane stress: flags are false")

! Test 2: a plane-strain model
CALL obj%SetElasticParam(youngsModulus=1.0_DFP, poissonRatio=0.3_DFP)
CALL obj%SetPlaneStrain(math%yes)
CALL OK(obj%isInitiated() .AND. obj%isPlaneStrain(), &
        "plane strain: before the call")

CALL AbstractSolidMechanicsModelDeallocate(obj)
CALL OK(.NOT. obj%isInitiated(), "plane strain: isInitiated is false")
CALL OK(.NOT. (obj%isPlaneStress() .OR. obj%isPlaneStrain()), &
        "plane strain: flags are false")

CALL obj%DEALLOCATE()
END PROGRAM main

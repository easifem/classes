!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the stress strain model of a solid material
!
! GetStressStrainModelPointer returns the model pointer stored in the
! material. It is null when the material has no model.
!
! Initiate creates the model but does not initiate it. The usual next
! step is to get the pointer and initiate the model through it.
!
! The tests check:
!
! - the pointer is null without a model,
! - two calls return the same model,
! - a model initiated through the pointer is initiated in obj.

PROGRAM main
USE AbstractSolidMechanicsModel_Class, ONLY: AbstractSolidMechanicsModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE LinearElasticModel_Class, ONLY: TypeElasticityOpt
USE SolidMaterial_Class, ONLY: SolidMaterial_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: no model
BLOCK
  TYPE(SolidMaterial_) :: obj
  CALL obj%Initiate(name="steel")
  CALL OK(.NOT. ASSOCIATED(obj%GetStressStrainModelPointer()), &
          "GetStressStrainModelPointer: null without model")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2 and 3: model created by Initiate
BLOCK
  TYPE(SolidMaterial_) :: obj
  CLASS(AbstractSolidMechanicsModel_), POINTER :: p1, p2

  CALL obj%Initiate(name="steel", stressStrainModel="LinearElasticModel")
  p1 => obj%GetStressStrainModelPointer()
  p2 => obj%GetStressStrainModelPointer()

  ! Test 2: two calls return the same model
  CALL OK(ASSOCIATED(p1, p2), "GetStressStrainModelPointer: same model")

  ! Test 3: initiate the model through the pointer
  SELECT TYPE (p1)
  TYPE IS (LinearElasticModel_)
    CALL p1%Initiate(elasticityType=TypeElasticityOpt%isotropic, &
                     isPlaneStrain=.TRUE., youngsModulus=2.6_DFP, &
                     poissonRatio=0.3_DFP)
  END SELECT
  CALL OK(p2%isInitiated(), &
          "GetStressStrainModelPointer: model initiated in obj")

  p1 => NULL()
  p2 => NULL()
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main

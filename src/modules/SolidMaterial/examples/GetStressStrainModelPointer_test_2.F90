!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the stress strain model of a solid material
!
! GetStressStrainModelPointer returns the model pointer stored in the
! material. It is null when the material has no model.
!
! Initiate creates the model. The usual next step is to get the
! pointer and set the model through it.
!
! The tests check:
!
! - the pointer is null without a model,
! - two calls return the same model,
! - a model set through the pointer is set in obj: E = 2.6 and
!   nu = 0.3 give G = 1 and lambda = 1.5.

PROGRAM main
USE AbstractSolidMechanicsModel_Class, ONLY: AbstractSolidMechanicsModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE SolidMaterial_Class, ONLY: SolidMaterial_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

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
  REAL(DFP) :: G, lambda
  LOGICAL :: isok

  CALL obj%Initiate(name="steel", stressStrainModel="LinearElasticModel")
  p1 => obj%GetStressStrainModelPointer()
  p2 => obj%GetStressStrainModelPointer()

  ! Test 2: two calls return the same model
  CALL OK(ASSOCIATED(p1, p2), "GetStressStrainModelPointer: same model")

  ! Test 3: set the model through the pointer
  SELECT TYPE (p1)
  TYPE IS (LinearElasticModel_)
    CALL p1%SetElasticParam(youngsModulus=2.6_DFP, poissonRatio=0.3_DFP)
  END SELECT

  isok = .FALSE.
  SELECT TYPE (p2)
  TYPE IS (LinearElasticModel_)
    CALL p2%GetElasticParam(shearModulus=G, lambda=lambda)
    isok = ABS(G - 1.0_DFP) .LT. tol .AND. ABS(lambda - 1.5_DFP) .LT. tol
  END SELECT
  CALL OK(isok, "GetStressStrainModelPointer: model set in obj")

  p1 => NULL()
  p2 => NULL()
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main

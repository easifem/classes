!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the stress-strain model of a porous material
!
! GetStressStrainModelPointer (obj_GetStressStrainModelPointer) returns
! the pointer to the stress-strain model stored in the material. The
! material keeps ownership of the model.
!
! The tests check that:
!
! - the pointer is null when no model was given,
! - the pointer can initiate the model, and the material sees the change.

PROGRAM main
USE AbstractSolidMechanicsModel_Class, ONLY: AbstractSolidMechanicsModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinearElasticModel_Class, ONLY: TypeElasticityOpt
USE LinearPoroElasticModel_Class, ONLY: LinearPoroElasticModel_
USE PorousMaterial_Class, ONLY: PorousMaterial_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
CLASS(AbstractSolidMechanicsModel_), POINTER :: sptr

CALL e%SetQuietMode(math%yes)

! Test 1: no model
BLOCK
  TYPE(PorousMaterial_) :: obj
  CALL obj%Initiate(name="sand")
  sptr => obj%GetStressStrainModelPointer()
  CALL OK(.NOT. ASSOCIATED(sptr), "GetStressStrainModelPointer: null")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: initiate the model through the pointer
BLOCK
  TYPE(PorousMaterial_) :: obj
  REAL(DFP) :: G
  LOGICAL :: isok

  CALL obj%Initiate(name="sand", &
                    stressStrainModel="LinearPoroElasticModel")
  sptr => obj%GetStressStrainModelPointer()
  CALL OK(ASSOCIATED(sptr), "GetStressStrainModelPointer: associated")

  SELECT TYPE (sptr)
  TYPE IS (LinearPoroElasticModel_)
    CALL sptr%Initiate(elasticityType=TypeElasticityOpt%isotropic, &
                       youngsModulus=2.5_DFP, poissonRatio=0.25_DFP)
  END SELECT

  ! A second call returns the same, now initiated, model
  sptr => obj%GetStressStrainModelPointer()
  isok = .FALSE.
  SELECT TYPE (sptr)
  TYPE IS (LinearPoroElasticModel_)
    CALL sptr%GetParam(G=G)
    isok = ABS(G - 1.0_DFP) .LT. tol
  END SELECT
  CALL OK(isok, "GetStressStrainModelPointer: G = E / (2 (1 + nu)) = 1")

  sptr => NULL()
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main

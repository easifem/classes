!> author: Shion Shimizu
! date: 2026-12-02
! summary: Pointer to the model as an infinitesimal strain model
!
! The pointer has the type of the infinitesimal strain family. Without a
! model the pointer is null.

PROGRAM main
USE AbstractInfinitesimalStrainModel_Class, ONLY: &
  AbstractInfinitesimalStrainModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE SolidMaterial_Class, ONLY: SolidMaterial_
USE Test_Method, ONLY: OK

IMPLICIT NONE

TYPE(SolidMaterial_) :: obj
CLASS(AbstractInfinitesimalStrainModel_), POINTER :: model

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(name="steel")
model => obj%GetInfinitesimalStrainModelPointer()
CALL OK(.NOT. ASSOCIATED(model), &
        "GetInfinitesimalStrainModelPointer: no model")

CALL obj%Initiate(name="steel", stressStrainModel="mohrCoulomb")
model => obj%GetInfinitesimalStrainModelPointer()
CALL OK(ASSOCIATED(model), "GetInfinitesimalStrainModelPointer: the model")
IF (ASSOCIATED(model)) THEN
  CALL OK(model%GetTotalInternal() .EQ. 1, &
          "GetInfinitesimalStrainModelPointer: Mohr-Coulomb methods")
END IF

NULLIFY (model)
CALL obj%DEALLOCATE()
END PROGRAM main

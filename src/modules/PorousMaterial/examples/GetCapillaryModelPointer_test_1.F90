!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the capillary model of a porous material
!
! GetCapillaryModelPointer (obj_GetCapillaryModelPointer) returns the
! pointer to the capillary model stored in the material. The material
! keeps ownership of the model.
!
! The tests check that:
!
! - the pointer is null when no model was given,
! - the pointer gives a model of the type named in Initiate.

PROGRAM main
USE AbstractCapillaryModel_Class, ONLY: AbstractCapillaryModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GardnerModel_Class, ONLY: GardnerModel_
USE PorousMaterial_Class, ONLY: PorousMaterial_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CLASS(AbstractCapillaryModel_), POINTER :: cptr

CALL e%SetQuietMode(math%yes)

! Test 1: no model
BLOCK
  TYPE(PorousMaterial_) :: obj
  CALL obj%Initiate(name="sand")
  cptr => obj%GetCapillaryModelPointer()
  CALL OK(.NOT. ASSOCIATED(cptr), "GetCapillaryModelPointer: null")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: Gardner model
BLOCK
  TYPE(PorousMaterial_) :: obj
  LOGICAL :: isok

  CALL obj%Initiate(name="sand", capillaryModel="Gardner")
  cptr => obj%GetCapillaryModelPointer()
  CALL OK(ASSOCIATED(cptr), "GetCapillaryModelPointer: associated")
  isok = .FALSE.
  SELECT TYPE (cptr)
  TYPE IS (GardnerModel_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "GetCapillaryModelPointer: type is GardnerModel_")

  cptr => NULL()
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main

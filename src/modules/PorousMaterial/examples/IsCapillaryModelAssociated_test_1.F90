!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Check if a porous material has a capillary model
!
! IsCapillaryModelAssociated (obj_IsCapillaryModelAssociated) returns
! true when the capillary model pointer of the material is associated.
!
! The tests check the result:
!
! - for a new material,
! - after Initiate without and with capillaryModel,
! - after DEALLOCATE.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE PorousMaterial_Class, ONLY: PorousMaterial_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(PorousMaterial_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: new material
BLOCK
  CALL OK(.NOT. obj%IsCapillaryModelAssociated(), &
          "IsCapillaryModelAssociated: new material")
END BLOCK

! Test 2: Initiate without capillaryModel
BLOCK
  CALL obj%Initiate(name="sand")
  CALL OK(.NOT. obj%IsCapillaryModelAssociated(), &
          "IsCapillaryModelAssociated: no capillaryModel")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: Initiate with capillaryModel
BLOCK
  CALL obj%Initiate(name="sand", capillaryModel="VanGenuchtenMualem")
  CALL OK(obj%IsCapillaryModelAssociated(), &
          "IsCapillaryModelAssociated: with capillaryModel")
END BLOCK

! Test 4: after DEALLOCATE
BLOCK
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%IsCapillaryModelAssociated(), &
          "IsCapillaryModelAssociated: after DEALLOCATE")
END BLOCK

END PROGRAM main

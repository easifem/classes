!> author: Shion Shimizu
! date: 2026-11-27
! summary: False, the elastic laws are part of the model
!
! The model has no elastic block.

PROGRAM main
USE AdditiveCamClayModel_Class, ONLY: AdditiveCamClayModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: false and no elastic block
BLOCK
  TYPE(AdditiveCamClayModel_) :: obj

  CALL OK(.NOT. obj%UsesElasticModel(), "UsesElasticModel: false")
  CALL OK(obj%GetElasticPropsSize() .EQ. 0, &
          "UsesElasticModel: no elastic block")
END BLOCK
END PROGRAM main

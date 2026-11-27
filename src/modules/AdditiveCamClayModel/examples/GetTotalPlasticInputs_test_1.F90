!> author: Shion Shimizu
! date: 2026-11-27
! summary: Number of inputs: the 11 parameters and frictionAngle
!
! Twelve plastic inputs; the model has no elastic block.

PROGRAM main
USE AdditiveCamClayModel_Class, ONLY: AdditiveCamClayModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: twelve
BLOCK
  TYPE(AdditiveCamClayModel_) :: obj

  CALL OK(obj%GetTotalPlasticInputs() .EQ. 12, "GetTotalPlasticInputs: 12")
  CALL OK(obj%GetTotalInputs() .EQ. 12, &
          "GetTotalPlasticInputs: no elastic inputs")
END BLOCK
END PROGRAM main

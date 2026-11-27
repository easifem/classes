!> author: Shion Shimizu
! date: 2026-11-27
! summary: Number of parameters, 11
!
! The plastic parameters are all the parameters of the model.

PROGRAM main
USE AdditiveCamClayModel_Class, ONLY: AdditiveCamClayModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: eleven
BLOCK
  TYPE(AdditiveCamClayModel_) :: obj

  CALL OK(obj%GetTotalPlasticProps() .EQ. 11, "GetTotalPlasticProps: 11")
  CALL OK(obj%GetTotalProps() .EQ. 11, &
          "GetTotalPlasticProps: no elastic block")
END BLOCK
END PROGRAM main

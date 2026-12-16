!> author: Shion Shimizu
! date: 2026-11-27
! summary: False, the elastic moduli depend on the pressure
!
! The kernels use GetElasticTangentAt for such a model.

PROGRAM main
USE AdditiveCamClayModel_Class, ONLY: AdditiveCamClayModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: false
BLOCK
  TYPE(AdditiveCamClayModel_) :: obj

  CALL OK(.NOT. obj%IsElasticityConstant(), "IsElasticityConstant: false")
END BLOCK
END PROGRAM main

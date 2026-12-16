!> author: Shion Shimizu
! date: 2026-11-27
! summary: Isotropic
!
! The reference moduli form an isotropic linear elastic model.

PROGRAM main
USE AdditiveCamClayModel_Class, ONLY: AdditiveCamClayModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticityOpt_Class, ONLY: TypeElasticityOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: isotropic
BLOCK
  TYPE(AdditiveCamClayModel_) :: obj

  CALL OK(obj%GetElasticityType() .EQ. TypeElasticityOpt%isotropic, &
          "GetElasticityType: isotropic")
END BLOCK
END PROGRAM main

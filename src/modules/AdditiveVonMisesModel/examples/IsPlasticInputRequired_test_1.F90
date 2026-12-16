!> author: Shion Shimizu
! date: 2026-11-26
! summary: True for the plastic inputs that the material must give
!
! The material must give the yield stress, but not the hardening moduli.

PROGRAM main
USE AdditiveVonMisesModel_Class, ONLY: AdditiveVonMisesModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: the three plastic inputs
BLOCK
  TYPE(AdditiveVonMisesModel_) :: obj

  CALL OK(obj%IsPlasticInputRequired(1), &
          "IsPlasticInputRequired: yieldStress")
  CALL OK(.NOT. obj%IsPlasticInputRequired(2), &
          "IsPlasticInputRequired: hardeningModulus")
  CALL OK(.NOT. obj%IsPlasticInputRequired(3), &
          "IsPlasticInputRequired: kinematicHardeningModulus")
END BLOCK
END PROGRAM main

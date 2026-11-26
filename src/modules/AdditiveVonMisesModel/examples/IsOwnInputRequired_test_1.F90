!> author: Shion Shimizu
! date: 2026-11-26
! summary: True for the own inputs that the material must give
!
! The material must give the yield stress, but not the hardening moduli.

PROGRAM main
USE AdditiveVonMisesModel_Class, ONLY: AdditiveVonMisesModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: the three own inputs
BLOCK
  TYPE(AdditiveVonMisesModel_) :: obj

  CALL OK(obj%IsOwnInputRequired(1), "IsOwnInputRequired: yieldStress")
  CALL OK(.NOT. obj%IsOwnInputRequired(2), &
          "IsOwnInputRequired: hardeningModulus")
  CALL OK(.NOT. obj%IsOwnInputRequired(3), &
          "IsOwnInputRequired: kinematicHardeningModulus")
END BLOCK
END PROGRAM main

!> author: Shion Shimizu
! date: 2026-11-26
! summary: Name of an internal variable
!
! `equivalentPlasticStrain`, then `backStress11` to `backStress13` in
! Voigt order.

PROGRAM main
USE AdditiveVonMisesModel_Class, ONLY: AdditiveVonMisesModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: names
BLOCK
  TYPE(AdditiveVonMisesModel_) :: obj

  CALL OK(obj%GetInternalName(1) .EQ. "equivalentPlasticStrain", &
          "GetInternalName: 1")
  CALL OK(obj%GetInternalName(2) .EQ. "backStress11", &
          "GetInternalName: 2")
  CALL OK(obj%GetInternalName(5) .EQ. "backStress12", &
          "GetInternalName: 5")
  CALL OK(obj%GetInternalName(7) .EQ. "backStress13", &
          "GetInternalName: 7")
  CALL OK(LEN(obj%GetInternalName(8)) .EQ. 0, &
          "GetInternalName: out of range")
END BLOCK
END PROGRAM main

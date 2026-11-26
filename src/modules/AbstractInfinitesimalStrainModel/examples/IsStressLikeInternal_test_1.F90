!> author: Shion Shimizu
! date: 2026-11-23
! summary: True if an internal variable has the unit of stress
!
! The default is false for every internal variable. It does not look at
! the names. The test model does not override the method. Its
! `backStress11` is therefore not stress like.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticTestModel_Class, ONLY: ElasticTestModel_
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: the default is false for every internal variable
BLOCK
  TYPE(ElasticTestModel_) :: obj

  CALL OK(.NOT. obj%IsStressLikeInternal(1), &
          "IsStressLikeInternal: equivalentPlasticStrain")
  CALL OK(.NOT. obj%IsStressLikeInternal(2), &
          "IsStressLikeInternal: backStress11, names are not used")
END BLOCK
END PROGRAM main

!> author: Shion Shimizu
! date: 2026-11-26
! summary: True for the components of the back stress
!
! The equivalent plastic strain is not stress like; indices 2 to 7 are.

PROGRAM main
USE AdditiveVonMisesModel_Class, ONLY: AdditiveVonMisesModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: each index
BLOCK
  TYPE(AdditiveVonMisesModel_) :: obj

  CALL OK(.NOT. obj%IsStressLikeInternal(1), &
          "IsStressLikeInternal: equivalent plastic strain")
  CALL OK(obj%IsStressLikeInternal(2) .AND. obj%IsStressLikeInternal(7), &
          "IsStressLikeInternal: back stress")
  CALL OK(.NOT. obj%IsStressLikeInternal(8), &
          "IsStressLikeInternal: out of range")
END BLOCK
END PROGRAM main

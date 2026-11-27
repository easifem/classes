!> author: Shion Shimizu
! date: 2026-11-27
! summary: True for the preconsolidation pressure
!
! The internal variable 2 is stress like. The others are not.

PROGRAM main
USE AdditiveCamClayModel_Class, ONLY: AdditiveCamClayModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: only p_c
BLOCK
  TYPE(AdditiveCamClayModel_) :: obj
  INTEGER(I4B) :: ii

  CALL OK(obj%IsStressLikeInternal(2), "IsStressLikeInternal: p_c")
  CALL OK(.NOT. ANY([(obj%IsStressLikeInternal(ii), ii=3, 10)]) .AND. &
          .NOT. obj%IsStressLikeInternal(1), &
          "IsStressLikeInternal: the others")
END BLOCK
END PROGRAM main

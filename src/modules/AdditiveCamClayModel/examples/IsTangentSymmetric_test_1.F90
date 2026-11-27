!> author: Shion Shimizu
! date: 2026-11-27
! summary: False, the consistent tangent is unsymmetric
!
! The flow direction depends on `p_c`.

PROGRAM main
USE AdditiveCamClayModel_Class, ONLY: AdditiveCamClayModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: false
BLOCK
  TYPE(AdditiveCamClayModel_) :: obj
  REAL(DFP) :: props(11)

  props = math%zero
  CALL OK(.NOT. obj%IsTangentSymmetric(props), "IsTangentSymmetric: false")
END BLOCK
END PROGRAM main

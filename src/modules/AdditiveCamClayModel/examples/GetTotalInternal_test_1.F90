!> author: Shion Shimizu
! date: 2026-11-27
! summary: Number of internal variables, 10
!
! Equivalent plastic strain, `p_c`, plastic volumetric strain, void ratio and
! six components of the elastic strain.

PROGRAM main
USE AdditiveCamClayModel_Class, ONLY: AdditiveCamClayModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: ten
BLOCK
  TYPE(AdditiveCamClayModel_) :: obj

  CALL OK(obj%GetTotalInternal() .EQ. 10, "GetTotalInternal: 10")
END BLOCK
END PROGRAM main

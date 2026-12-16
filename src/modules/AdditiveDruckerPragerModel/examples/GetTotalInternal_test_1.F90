!> author: Shion Shimizu
! date: 2026-11-27
! summary: Number of internal variables
!
! One internal variable, the equivalent plastic strain.

PROGRAM main
USE AdditiveDruckerPragerModel_Class, ONLY: AdditiveDruckerPragerModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: one
BLOCK
  TYPE(AdditiveDruckerPragerModel_) :: obj

  CALL OK(obj%GetTotalInternal() .EQ. 1, "GetTotalInternal: 1")
END BLOCK
END PROGRAM main

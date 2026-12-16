!> author: Shion Shimizu
! date: 2026-11-26
! summary: Number of internal variables
!
! The equivalent plastic strain and six components of the back stress.

PROGRAM main
USE AdditiveVonMisesModel_Class, ONLY: AdditiveVonMisesModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: seven internal variables, a plastic model
BLOCK
  TYPE(AdditiveVonMisesModel_) :: obj

  CALL OK(obj%GetTotalInternal() .EQ. 7, "GetTotalInternal: 7")
  CALL OK(obj%IsPlastic(), "GetTotalInternal: plastic model")
END BLOCK
END PROGRAM main

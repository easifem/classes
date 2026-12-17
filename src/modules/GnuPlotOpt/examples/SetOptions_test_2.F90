!> author: Shion Shimizu
! date: 2026-12-17
! summary: SetOptions with `index`: no old options, short `index`
!
! The tests check that:
!
! - `index` works when the object has no options,
! - entries that no piece fills are empty,
! - a short `index` raises an error in a debug build, and the routine
!   stores only the pieces that have an index.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: I4B
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlotOpt_) :: obj

#ifdef DEBUG_VER
INTEGER(I4B), PARAMETER :: expectedErrors = 1
#else
INTEGER(I4B), PARAMETER :: expectedErrors = 0
#endif

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

! Test 1: the object has no options
BLOCK
  CALL obj%SetOptions(String("set grid"), index=[2])
  CALL OK(SIZE(obj%options) .EQ. 2, "no options: size")
  CALL OK(obj%options(1)%LEN() .EQ. 0, "no options: options(1) empty")
  CALL OK(obj%options(2)%chars() .EQ. "set grid", &
          "no options: options(2)")
END BLOCK

! Test 2: two pieces, one index
BLOCK
  INTEGER(I4B) :: nerr

  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%SetOptions(String("set key left;set border 3"), index=[1])
  nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
  CALL OK(nerr .EQ. expectedErrors, "short index: errors")
  CALL OK(SIZE(obj%options) .EQ. 2, "short index: size")
  CALL OK(obj%options(1)%chars() .EQ. "set key left", &
          "short index: options(1)")
  CALL OK(obj%options(2)%chars() .EQ. "set grid", &
          "short index: options(2) kept")
END BLOCK

END PROGRAM main

!> author: Shion Shimizu
! date: 2026-12-17
! summary: Set the gnuplot scripts without the optional `reset`
!
! The tests check that a call without `reset` replaces the scripts, as
! `SetOptions` does for the options:
!
! - when the object has no scripts,
! - when the object has old scripts.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlotOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: no old scripts
BLOCK
  CALL obj%SetScripts(String("f(x)=x**2;plot f(x)"))
  CALL OK(SIZE(obj%scripts) .EQ. 2, "no reset, first call: size")
  CALL OK(obj%scripts(1)%chars() .EQ. "f(x)=x**2", &
          "no reset, first call: scripts(1)")
  CALL OK(obj%scripts(2)%chars() .EQ. "plot f(x)", &
          "no reset, first call: scripts(2)")
END BLOCK

! Test 2: the old scripts are replaced
BLOCK
  CALL obj%SetScripts(String("plot sin(x)"))
  CALL OK(SIZE(obj%scripts) .EQ. 1, "no reset, second call: size")
  CALL OK(obj%scripts(1)%chars() .EQ. "plot sin(x)", &
          "no reset, second call: scripts(1)")
END BLOCK

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set and append gnuplot script lines
!
! The tests check that:
!
! - `reset=.TRUE.` splits the string at `;` and replaces the scripts,
! - an empty string changes nothing,
! - `reset=.FALSE.` appends the new lines.
!
! The tests pass `reset` in every call. `SetScripts_test_2.F90` tests the
! calls without it.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlotOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: replace the scripts
BLOCK
  CALL obj%SetScripts(String("f(x)=x**2;plot f(x)"), reset=.TRUE.)
  CALL OK(SIZE(obj%scripts) .EQ. 2, "reset: size")
  CALL OK(obj%scripts(1)%chars() .EQ. "f(x)=x**2", "reset: scripts(1)")
  CALL OK(obj%scripts(2)%chars() .EQ. "plot f(x)", "reset: scripts(2)")
END BLOCK

! Test 2: an empty string changes nothing
BLOCK
  CALL obj%SetScripts(String(""), reset=.TRUE.)
  CALL OK(SIZE(obj%scripts) .EQ. 2, "empty: size unchanged")
END BLOCK

! Test 3: append the scripts
BLOCK
  CALL obj%SetScripts(String("replot"), reset=.FALSE.)
  CALL OK(SIZE(obj%scripts) .EQ. 3, "append: size")
  CALL OK(obj%scripts(1)%chars() .EQ. "f(x)=x**2", "append: scripts(1)")
  CALL OK(obj%scripts(3)%chars() .EQ. "replot", "append: scripts(3)")
END BLOCK

END PROGRAM main

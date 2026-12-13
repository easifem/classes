!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the scale of the x axis
!
! The tests check that:
!
! - "log" sets a log scale (plotscale 2) with base 10 by default,
! - "L" with `logBase` sets the given base,
! - "auto" and "A" set autoscale (plotscale 1),
! - an unknown name sets no scale (plotscale 0).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlotOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: log scale with the default base
BLOCK
  CALL obj%SetXScale("log")
  CALL OK(obj%xaxis%tick%isConfigured, "log: isConfigured")
  CALL OK(obj%xaxis%tick%plotscale .EQ. 2, "log: plotscale")
  CALL OK(obj%xaxis%tick%logBase .EQ. 10, "log: base 10")
END BLOCK

! Test 2: log scale with a given base
BLOCK
  CALL obj%SetXScale("L", logBase=2)
  CALL OK(obj%xaxis%tick%plotscale .EQ. 2, "L: plotscale")
  CALL OK(obj%xaxis%tick%logBase .EQ. 2, "L: base 2")
END BLOCK

! Test 3: autoscale
BLOCK
  CALL obj%SetXScale("auto")
  CALL OK(obj%xaxis%tick%plotscale .EQ. 1, "auto: plotscale")
  CALL obj%SetXScale("A")
  CALL OK(obj%xaxis%tick%plotscale .EQ. 1, "A: plotscale")
END BLOCK

! Test 4: unknown name
BLOCK
  CALL obj%SetXScale("linear")
  CALL OK(obj%xaxis%tick%plotscale .EQ. 0, "unknown: plotscale 0")
END BLOCK

END PROGRAM main

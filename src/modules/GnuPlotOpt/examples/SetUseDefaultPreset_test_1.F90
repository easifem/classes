!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Turn the default gnuplot preset on and off
!
! The tests check that the preset is on by default and that
! SetUseDefaultPreset turns it off and on again.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlotOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: the preset is on by default
BLOCK
  CALL OK(obj%useDefaultPreset, "default: on")
END BLOCK

! Test 2: turn it off and on
BLOCK
  CALL obj%SetUseDefaultPreset(.FALSE.)
  CALL OK(.NOT. obj%useDefaultPreset, "SetUseDefaultPreset: off")
  CALL obj%SetUseDefaultPreset(.TRUE.)
  CALL OK(obj%useDefaultPreset, "SetUseDefaultPreset: on")
END BLOCK

END PROGRAM main

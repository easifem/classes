!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate the gnuplot options
!
! The test checks that Initiate sets the default file name and command
! line, marks the object as initiated and removes the old options.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlotOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: Initiate sets the defaults
BLOCK
  CALL obj%SetFilename("my_plot")
  CALL obj%SetOptions(String("set grid"))
  CALL obj%Initiate()
  CALL OK(obj%isInitiated, "Initiate: isInitiated")
  CALL OK(obj%filename%chars() .EQ. "gnuplot_script", &
          "Initiate: default filename")
  CALL OK(obj%commandline%chars() .EQ. "gnuplot --persist", &
          "Initiate: default commandline")
  CALL OK(obj%useDefaultPreset, "Initiate: default preset")
  CALL OK(.NOT. ALLOCATED(obj%options), "Initiate: old options removed")
END BLOCK

END PROGRAM main

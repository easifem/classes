!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the gnuplot terminal
!
! The tests check that:
!
! - SetTerm stores the given terminal settings and turns off the
!   default terminal,
! - a call without arguments sets the default settings
!   (wxt, 640x480, Times New Roman, 10).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlotOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: all arguments given
BLOCK
  CALL obj%SetTerm(termType="pngcairo", termSize=[800, 600], &
                   termFont="Arial", termFontSize=12)
  CALL OK(.NOT. obj%useDefaultTerm, "given: useDefaultTerm off")
  CALL OK(obj%termType%chars() .EQ. "pngcairo", "given: termType")
  CALL OK(ALL(obj%termSize .EQ. [800, 600]), "given: termSize")
  CALL OK(obj%termFont%chars() .EQ. "Arial", "given: termFont")
  CALL OK(obj%termFontSize .EQ. 12, "given: termFontSize")
END BLOCK

! Test 2: no arguments sets the defaults
BLOCK
  CALL obj%SetTerm()
  CALL OK(.NOT. obj%useDefaultTerm, "default: useDefaultTerm off")
  CALL OK(TRIM(obj%termType%chars()) .EQ. "wxt", "default: termType")
  CALL OK(ALL(obj%termSize .EQ. [640, 480]), "default: termSize")
  CALL OK(obj%termFont%chars() .EQ. "Times New Roman", &
          "default: termFont")
  CALL OK(obj%termFontSize .EQ. 10, "default: termFontSize")
END BLOCK

END PROGRAM main

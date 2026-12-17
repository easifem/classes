!> author: Shion Shimizu
! date: 2026-12-17
! summary: The default names have no trailing blanks
!
! The tests check the length of the default file name and terminal type
! after `Reset`, `SetTerm` and `ImportFromToml`.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlotOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: Reset
BLOCK
  CALL obj%Reset()
  CALL OK(obj%filename%LEN() .EQ. 14, "Reset: length of filename")
  CALL OK(obj%filename//".plt" .EQ. "gnuplot_script.plt", &
          "Reset: name of the script file")
END BLOCK

! Test 2: SetTerm
BLOCK
  CALL obj%SetTerm()
  CALL OK(obj%termType%LEN() .EQ. 3, "SetTerm: length of termType")
END BLOCK

! Test 3: ImportFromToml, the table has no filename and no termType
BLOCK
  CALL obj%ImportFromToml(tomlName="plot", &
                          filename="GnuPlotOpt_data_5.toml")
  CALL OK(obj%filename%LEN() .EQ. 14, "toml: length of filename")
  CALL OK(obj%termType%LEN() .EQ. 3, "toml: length of termType")
END BLOCK

END PROGRAM main

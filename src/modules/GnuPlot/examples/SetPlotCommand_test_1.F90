!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing SetPlotCommand of GnuPlot_
!
! SetPlotCommand builds the part of the plot command for one curve and
! stores it in obj%plotCommand(order). Order 1 starts with "plot";
! other orders start with ", ". The data source is the inline file
! "-" unless dataBlockName is given.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GnuPlot_Class, ONLY: GnuPlot_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlot_) :: obj

CALL e%SetQuietMode(math%yes)
! The tests check the script without a figure preset
CALL obj%SetPreset("none")

! Test 1: first curve with lspec and axes
BLOCK
  CALL obj%SetPlotCommand(order=1, lspec="w l", axes="x1y2")
  CALL OK(obj%plotCommand(1)%chars() .EQ. 'plot "-" w l axes x1y2', &
          "order 1 with lspec and axes")
END BLOCK

! Test 2: second curve from a named data block
BLOCK
  CALL obj%SetPlotCommand(order=2, lspec="w p", dataBlockName="$data")
  CALL OK(obj%plotCommand(2)%chars() .EQ. ", $data w p", &
          "order 2 with dataBlockName")
END BLOCK

! Test 3: an unknown axes name is ignored
BLOCK
  CALL obj%SetPlotCommand(order=1, lspec="w l", axes="x3y1")
  CALL OK(obj%plotCommand(1)%chars() .EQ. 'plot "-" w l', &
          "unknown axes ignored")
END BLOCK

! Test 4: scaled data adds a using statement
BLOCK
  obj%opts%plotOpts%scaleData = .TRUE.
  obj%opts%plotOpts%dataScale(1) = "2"
  obj%opts%plotOpts%dataScale(2) = "3"
  CALL obj%SetPlotCommand(order=1, lspec="w l")
  CALL OK(obj%plotCommand(1)%chars() .EQ. &
          'plot "-" using ($1*2):($2*3) w l', "using statement")
END BLOCK

END PROGRAM main

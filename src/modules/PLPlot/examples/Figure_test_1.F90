!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Figure starts pages; two figures go to a family of files

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE PLPlot_Class, ONLY: PLPlot_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(PLPlot_) :: plt
LOGICAL :: isok

CALL e%SetQuietMode(math%yes)
CALL plt%Initiate()

! `%n` in the file name is replaced by the page number when
! isFileFamily is true.
CALL plt%Set(device="svg", fileName="Figure_test_1_%n.svg", &
             isFileFamily=.TRUE.)

! Test 1: two figures, each with one line
BLOCK
  CALL plt%Figure()
  CALL plt%Subplot(ncol=1, nrow=1, i=1)
  CALL plt%SetXYlim(x=[0.0_DFP, 1.0_DFP], y=[0.0_DFP, 1.0_DFP])
  CALL plt%Plot2D(x=[0.0_DFP, 1.0_DFP], y=[0.0_DFP, 1.0_DFP])

  CALL plt%Figure()
  CALL plt%Subplot(ncol=1, nrow=1, i=1)
  CALL plt%SetXYlim(x=[0.0_DFP, 1.0_DFP], y=[0.0_DFP, 1.0_DFP])
  CALL plt%Plot2D(x=[0.0_DFP, 1.0_DFP], y=[1.0_DFP, 0.0_DFP])

  CALL plt%Show()

  INQUIRE (file="Figure_test_1_1.svg", exist=isok)
  CALL OK(isok, "first figure is written")
  INQUIRE (file="Figure_test_1_2.svg", exist=isok)
  CALL OK(isok, "second figure is written")
END BLOCK

CALL plt%DEALLOCATE()
END PROGRAM main

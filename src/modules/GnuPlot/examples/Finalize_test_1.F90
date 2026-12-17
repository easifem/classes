!> author: Shion Shimizu
! date: 2026-12-17
! summary: Testing the finalizer of GnuPlot_
!
! An object goes out of scope while its script file is open. The test
! checks that the file is closed and that the command does not run.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: LGT
USE GnuPlot_Class, ONLY: GnuPlot_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "gp_finalize1"
CHARACTER(*), PARAMETER :: flag = "gp_finalize1_ran"
LOGICAL(LGT) :: abool

CALL e%SetQuietMode(math%yes)

! Test 1: an open script
BLOCK
  CALL LeaveScriptOpen()
  INQUIRE (file=fname//".plt", exist=abool)
  CALL OK(abool, "Finalize: the script exists")
  INQUIRE (file=fname//".plt", opened=abool)
  CALL OK(.NOT. abool, "Finalize: the script is closed")
  INQUIRE (file=flag, exist=abool)
  CALL OK(.NOT. abool, "Finalize: the command does not run")
END BLOCK

CONTAINS

!> Opens a script and returns without calling DEALLOCATE
SUBROUTINE LeaveScriptOpen()
  TYPE(GnuPlot_) :: obj

  CALL obj%SetFilename(fname)
  CALL obj%SetCommandLine("touch "//flag//" #")
  CALL obj%Initiate()
  CALL OK(obj%pltfile%IsOpen(), "the script is open")
END SUBROUTINE LeaveScriptOpen

END PROGRAM main

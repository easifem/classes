!> author: Shion Shimizu
! date: 2026-12-17
! summary: Display the state and settings of GnuPlot_
!
! The tests write the display output to a text file and check that
! it shows the message, the state of the script file and the options.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GnuPlot_Class, ONLY: GnuPlot_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "gp_display1"
CHARACTER(*), PARAMETER :: outname = "./Display_test_1_out.txt"
TYPE(GnuPlot_) :: obj
TYPE(String), ALLOCATABLE :: lines(:)

CALL e%SetQuietMode(math%yes)

CALL obj%SetFilename(fname)
CALL obj%SetCommandLine("")
CALL obj%SetTitle("my title")

! Test 1: before the plot
BLOCK
  CALL Capture("my plot")
  CALL OK(HasText("my plot"), "closed: message")
  CALL OK(HasText("isInitiated: F"), "closed: isInitiated")
  CALL OK(HasText("script file is open: F"), "closed: script file")
  CALL OK(HasText("filename: "//fname), "closed: filename")
  CALL OK(HasText("title: my title"), "closed: title")
END BLOCK

! Test 2: with an open script
BLOCK
  CALL obj%Initiate()
  CALL Capture("my plot")
  CALL OK(HasText("isInitiated: T"), "open: isInitiated")
  CALL OK(HasText("script file is open: T"), "open: script file")
  CALL obj%DEALLOCATE()
END BLOCK

CONTAINS

!> Displays obj in a text file and reads the file into lines
SUBROUTINE Capture(msg)
  CHARACTER(*), INTENT(IN) :: msg
  TYPE(TxtFile_) :: afile

  CALL afile%Initiate(filename=outname, status="REPLACE", action="WRITE")
  CALL afile%OPEN()
  CALL obj%Display(msg, unitno=afile%GetUnitNo())
  CALL afile%DEALLOCATE()

  CALL afile%Initiate(filename=outname, status="OLD", action="READ")
  CALL afile%OPEN()
  CALL afile%READ(val=lines)
  CALL afile%DEALLOCATE(Delete=math%yes)
END SUBROUTINE Capture

!> True if a line of the displayed text contains text
FUNCTION HasText(text) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: text
  LOGICAL :: ans
  INTEGER(I4B) :: ii

  ans = .FALSE.
  IF (.NOT. ALLOCATED(lines)) RETURN
  DO ii = 1, SIZE(lines)
    IF (INDEX(lines(ii)%chars(), text) .GT. 0) ans = .TRUE.
  END DO
END FUNCTION HasText

END PROGRAM main

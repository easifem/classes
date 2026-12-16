!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Display a QuadratureOpt with and without a message
!
! Display writes the message once, or not at all if msg is absent. The
! numbers of points have the labels nips(1), nips(2) and nips(3). This
! test writes to a file and counts the lines that contain a text.

PROGRAM main
USE BaseType, ONLY: elemopt => TypeElemNameOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE QuadratureOpt_Class, ONLY: QuadratureOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./Display_test_2.txt"
CHARACTER(*), PARAMETER :: msg = "my quadrature"
TYPE(QuadratureOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: options that are not initiated
BLOCK
  CALL OK(CountLines(obj, msg, msg) .EQ. 1, &
          "Display: not initiated, message once")
  CALL OK(CountLines(obj, "isInit:") .EQ. 1, &
          "Display: not initiated, no message")
END BLOCK

CALL obj%Initiate(isHomogeneous=math%yes, order=[2, 2, 2], &
                  topoType=elemopt%line, nsd=1, xidim=1)

! Test 2: the message appears once
BLOCK
  CALL OK(CountLines(obj, msg, msg) .EQ. 1, "Display: message once")
END BLOCK

! Test 3: without a message, the options are still written
BLOCK
  CALL OK(CountLines(obj, "isInit: TRUE") .EQ. 1, &
          "Display: no message, isInit")
  CALL OK(CountLines(obj, "isHomogeneous: TRUE") .EQ. 1, &
          "Display: no message, isHomogeneous")
END BLOCK

! Test 4: labels of the number of points
BLOCK
  CALL OK(CountLines(obj, "nips(1):") .EQ. 1, "Display: nips(1)")
  CALL OK(CountLines(obj, "nips(2):") .EQ. 1, "Display: nips(2)")
  CALL OK(CountLines(obj, "nips(3):") .EQ. 1, "Display: nips(3)")
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

! Display the options and count the lines that contain key.
FUNCTION CountLines(opt, key, header) RESULT(ans)
  TYPE(QuadratureOpt_), INTENT(IN) :: opt
  !! options to display
  CHARACTER(*), INTENT(IN) :: key
  !! text to look for
  CHARACTER(*), OPTIONAL, INTENT(IN) :: header
  !! message passed to Display
  INTEGER(I4B) :: ans
  !! number of lines
  CHARACTER(4096) :: aline
  CHARACTER(256) :: iomsg
  INTEGER(I4B) :: unitNo, iostat

  ans = 0
  OPEN (NEWUNIT=unitNo, FILE=filename, STATUS="REPLACE", &
        ACTION="READWRITE")
  CALL opt%Display(msg=header, unitNo=unitNo)
  REWIND (unitNo)
  readLoop: DO
    READ (unitNo, "(A)", IOSTAT=iostat, IOMSG=iomsg) aline
    IF (iostat .NE. 0) EXIT readLoop
    IF (INDEX(aline, key) .GT. 0) ans = ans + 1
  END DO readLoop
  CLOSE (unitNo, STATUS="DELETE")
END FUNCTION CountLines

END PROGRAM main

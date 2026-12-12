!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display the content of an EquationParser
!
! Display writes the message, the sizes, the expression as given and
! as compiled (without blanks), the arrays and the variable names.
! This test writes to a file and reads the file back.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE EquationParser_Class, ONLY: EquationParser_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./Display_test_1.txt"
TYPE(EquationParser_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(funcStr="x + 2*y", var=["x", "y"])

BLOCK
  INTEGER(I4B) :: unitNo
  OPEN (NEWUNIT=unitNo, FILE=filename, STATUS="REPLACE", ACTION="WRITE")
  CALL obj%Display(msg="my parser", unitNo=unitNo)
  CLOSE (unitNo)
END BLOCK

! Test 1: the message comes first
BLOCK
  INTEGER(I4B) :: n1, n2
  n1 = FindLine(filename, "my parser")
  n2 = FindLine(filename, "byteCodeSize")
  CALL OK(n1 .GT. 0, "Display: message is written")
  CALL OK(n2 .GT. n1, "Display: message comes first")
END BLOCK

! Test 2: the expression as given and without blanks
BLOCK
  INTEGER(I4B) :: n
  CHARACTER(4096) :: aline

  n = FindLine(filename, "funcStringOrig:")
  aline = GetLine(filename, n)
  CALL OK(INDEX(aline, "x + 2*y") .GT. 0, "Display: funcStringOrig")
  n = FindLine(filename, "funcString:")
  aline = GetLine(filename, n)
  CALL OK(INDEX(aline, "x+2*y") .GT. 0, "Display: funcString")
END BLOCK

! Test 3: the arrays are allocated
BLOCK
  CALL OK(FindLine(filename, "byteCode ALLOCATED: TRUE") .GT. 0, &
          "Display: byteCode allocated")
  CALL OK(FindLine(filename, "variableNames ALLOCATED: TRUE") .GT. 0, &
          "Display: variableNames allocated")
END BLOCK

! Test 4: the variable names
BLOCK
  INTEGER(I4B) :: n
  CHARACTER(4096) :: aline

  n = FindLine(filename, "variableNames(2)")
  aline = GetLine(filename, n)
  CALL OK(INDEX(aline, "y", back=.TRUE.) .GT. &
          INDEX(aline, ":"), "Display: variableNames(2) is y")
END BLOCK

CALL obj%DEALLOCATE()

BLOCK
  INTEGER(I4B) :: unitNo
  OPEN (NEWUNIT=unitNo, FILE=filename, STATUS="OLD", ACTION="READWRITE")
  CLOSE (unitNo, STATUS="DELETE")
END BLOCK

CONTAINS

! Return the number of the first line that contains key; 0 if none.
FUNCTION FindLine(fname, key) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: fname
  !! file name
  CHARACTER(*), INTENT(IN) :: key
  !! text to look for
  INTEGER(I4B) :: ans
  !! line number
  CHARACTER(4096) :: aline
  CHARACTER(256) :: iomsg
  INTEGER(I4B) :: unitNo, iostat, lineNo

  ans = 0
  lineNo = 0
  OPEN (NEWUNIT=unitNo, FILE=fname, STATUS="OLD", ACTION="READ")
  readLoop: DO
    READ (unitNo, "(A)", IOSTAT=iostat, IOMSG=iomsg) aline
    IF (iostat .NE. 0) EXIT readLoop
    lineNo = lineNo + 1
    IF (INDEX(aline, key) .GT. 0) THEN
      ans = lineNo
      EXIT readLoop
    END IF
  END DO readLoop
  CLOSE (unitNo)
END FUNCTION FindLine

! Return line lineNo of a file.
FUNCTION GetLine(fname, lineNo) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: fname
  !! file name
  INTEGER(I4B), INTENT(IN) :: lineNo
  !! line number
  CHARACTER(4096) :: ans
  !! the line
  INTEGER(I4B) :: unitNo, ii

  ans = ""
  OPEN (NEWUNIT=unitNo, FILE=fname, STATUS="OLD", ACTION="READ")
  DO ii = 1, lineNo
    READ (unitNo, "(A)") ans
  END DO
  CLOSE (unitNo)
END FUNCTION GetLine

END PROGRAM main

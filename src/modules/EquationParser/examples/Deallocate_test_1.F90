!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate an EquationParser
!
! Deallocate frees the byte code, the constants, the stack and the
! variable names, and clears the expression. The parser can then be
! initiated again. This test writes the parser with Display to a file
! and reads the file back.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE EquationParser_Class, ONLY: EquationParser_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./Deallocate_test_1.txt"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(EquationParser_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(funcStr="x+1", var=["x"])
CALL obj%DEALLOCATE()
CALL WriteParser(obj, filename)

! Test 1: the arrays are not allocated after Deallocate
BLOCK
  CALL OK(FindLine(filename, "byteCode ALLOCATED: FALSE") .GT. 0, &
          "Deallocate: byteCode")
  CALL OK(FindLine(filename, "immed ALLOCATED: FALSE") .GT. 0, &
          "Deallocate: immed")
  CALL OK(FindLine(filename, "stack ALLOCATED: FALSE") .GT. 0, &
          "Deallocate: stack")
  CALL OK(FindLine(filename, "variableNames ALLOCATED: FALSE") .GT. 0, &
          "Deallocate: variableNames")
END BLOCK

! Test 2: the expression is cleared
BLOCK
  CALL OK(FindLine(filename, "x+1") .EQ. 0, "Deallocate: no expression")
END BLOCK

! Test 3: the parser can be initiated again
BLOCK
  REAL(DFP) :: ans
  CALL obj%Initiate(funcStr="3*y", var=["y"])
  ans = obj%Evaluate([2.0_DFP])
  CALL OK(ABS(ans - 6.0_DFP) .LT. tol, "Deallocate: initiate again")
END BLOCK

! Test 4: Deallocate of a parser that was never initiated
BLOCK
  TYPE(EquationParser_) :: obj2
  CALL obj2%DEALLOCATE()
  CALL WriteParser(obj2, filename)
  CALL OK(FindLine(filename, "byteCode ALLOCATED: FALSE") .GT. 0, &
          "Deallocate: empty parser")
END BLOCK

CALL obj%DEALLOCATE()
CALL DeleteFile(filename)

CONTAINS

! Write the parser with Display to the file fname.
SUBROUTINE WriteParser(parser, fname)
  TYPE(EquationParser_), INTENT(IN) :: parser
  !! parser to write
  CHARACTER(*), INTENT(IN) :: fname
  !! file name
  INTEGER(I4B) :: unitNo

  OPEN (NEWUNIT=unitNo, FILE=fname, STATUS="REPLACE", ACTION="WRITE")
  CALL parser%Display(msg="parser", unitNo=unitNo)
  CLOSE (unitNo)
END SUBROUTINE WriteParser

! Delete the file fname.
SUBROUTINE DeleteFile(fname)
  CHARACTER(*), INTENT(IN) :: fname
  !! file name
  INTEGER(I4B) :: unitNo

  OPEN (NEWUNIT=unitNo, FILE=fname, STATUS="OLD", ACTION="READWRITE")
  CLOSE (unitNo, STATUS="DELETE")
END SUBROUTINE DeleteFile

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

END PROGRAM main

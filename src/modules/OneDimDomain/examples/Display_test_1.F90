!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display the content of a OneDimDomain
!
! Display writes the message, the flags, the domain, the numbers of
! elements and nodes, and the arrays elemLength and nodeCoord.
! This test writes to a file and reads the file back.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimDomain_Class, ONLY: OneDimDomain_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./Display_test_1.txt"
TYPE(OneDimDomain_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(domain=[0.0_DFP, 2.0_DFP], totalElements=4)

BLOCK
  INTEGER(I4B) :: unitNo
  OPEN (NEWUNIT=unitNo, FILE=filename, STATUS="REPLACE", ACTION="WRITE")
  CALL obj%Display(msg="my domain", unitno=unitNo)
  CLOSE (unitNo)
END BLOCK

! Test 1: the message comes first
BLOCK
  INTEGER(I4B) :: n1, n2
  n1 = FindLine(filename, "my domain")
  n2 = FindLine(filename, "isInit:")
  CALL OK(n1 .GT. 0, "Display: message is written")
  CALL OK(n2 .GT. n1, "Display: message comes first")
END BLOCK

! Test 2: the flags
BLOCK
  CALL OK(FindLine(filename, "isInit: TRUE") .GT. 0, &
          "Display: isInit")
  CALL OK(FindLine(filename, "isElemLengthUniform: TRUE") .GT. 0, &
          "Display: isElemLengthUniform")
END BLOCK

! Test 3: the numbers of elements and nodes
BLOCK
  CHARACTER(4096) :: aline
  aline = GetLine(filename, FindLine(filename, "totalElements:"))
  CALL OK(INDEX(aline, "4", back=.TRUE.) .GT. INDEX(aline, ":"), &
          "Display: totalElements")
  aline = GetLine(filename, FindLine(filename, "totalNodes:"))
  CALL OK(INDEX(aline, "5", back=.TRUE.) .GT. INDEX(aline, ":"), &
          "Display: totalNodes")
END BLOCK

! Test 4: the arrays are allocated
BLOCK
  CALL OK(FindLine(filename, "elemLength is ALLOCATED: TRUE") .GT. 0, &
          "Display: elemLength allocated")
  CALL OK(FindLine(filename, "nodeCoord is ALLOCATED: TRUE") .GT. 0, &
          "Display: nodeCoord allocated")
END BLOCK

! Test 5: without a message
BLOCK
  INTEGER(I4B) :: unitNo
  OPEN (NEWUNIT=unitNo, FILE=filename, STATUS="REPLACE", ACTION="WRITE")
  CALL obj%Display(unitno=unitNo)
  CLOSE (unitNo)
  CALL OK(FindLine(filename, "isElemLengthUniform:") .GT. 0, &
          "Display: without a message")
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

! Return line lineNo of a file; blank if lineNo < 1.
FUNCTION GetLine(fname, lineNo) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: fname
  !! file name
  INTEGER(I4B), INTENT(IN) :: lineNo
  !! line number
  CHARACTER(4096) :: ans
  !! the line
  INTEGER(I4B) :: unitNo, ii

  ans = ""
  IF (lineNo .LT. 1) RETURN
  OPEN (NEWUNIT=unitNo, FILE=fname, STATUS="OLD", ACTION="READ")
  DO ii = 1, lineNo
    READ (unitNo, "(A)") ans
  END DO
  CLOSE (unitNo)
END FUNCTION GetLine

END PROGRAM main

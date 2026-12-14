!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display the options of a QuadratureOpt
!
! Display writes the message, the flags, the topology and the options
! of each direction. This test writes to a file and reads it back.

PROGRAM main
USE BaseType, ONLY: elemopt => TypeElemNameOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE QuadratureOpt_Class, ONLY: QuadratureOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./Display_test_1.txt"
TYPE(QuadratureOpt_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(isHomogeneous=math%yes, &
                  quadratureType=[ipopt%GaussLegendre], order=[2], &
                  topoType=elemopt%line, nsd=1, xidim=1)

BLOCK
  INTEGER(I4B) :: unitNo
  OPEN (NEWUNIT=unitNo, FILE=filename, STATUS="REPLACE", ACTION="WRITE")
  CALL obj%Display(msg="my quadrature", unitNo=unitNo)
  CLOSE (unitNo)
END BLOCK

! Test 1: the message and the flags
BLOCK
  CALL OK(FindLine(filename, "my quadrature") .GT. 0, &
          "Display: message is written")
  CALL OK(FindLine(filename, "isInit: TRUE") .GT. 0, "Display: isInit")
  CALL OK(FindLine(filename, "isHomogeneous: TRUE") .GT. 0, &
          "Display: isHomogeneous")
  CALL OK(FindLine(filename, "isOrder: TRUE") .GT. 0, "Display: isOrder")
END BLOCK

! Test 2: the options of each direction
BLOCK
  CALL OK(FindLine(filename, "quadratureType_char(3)") .GT. 0, &
          "Display: three directions")
  CALL OK(FindLine(filename, "GAUSSLEGENDRE") .GT. 0, &
          "Display: quadrature name")
  CALL OK(FindLine(filename, "refelemDomain") .GT. 0, &
          "Display: refelemDomain")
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

END PROGRAM main

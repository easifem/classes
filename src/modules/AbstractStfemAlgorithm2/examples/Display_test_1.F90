!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display writes the content of the object to a unit

PROGRAM main
USE AbstractStfemAlgorithm2_Class, ONLY: AbstractStfemAlgorithm2_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(AbstractStfemAlgorithm2_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: an object that is not initiated shows only msg and isInit
BLOCK
  INTEGER(I4B) :: unitno, nlines
  CHARACTER(256) :: line

  OPEN (NEWUNIT=unitno, STATUS="SCRATCH", ACTION="READWRITE")
  CALL obj%Display(msg="my algorithm", unitno=unitno)
  REWIND (unitno)
  READ (unitno, "(A)") line
  CALL OK(INDEX(line, "my algorithm") .GT. 0, "first line is msg")
  nlines = CountLines(unitno)
  CLOSE (unitno)
  CALL OK(nlines .EQ. 2, "not initiated: two lines written")
END BLOCK

! Test 2: an initiated object also shows its coefficients
BLOCK
  INTEGER(I4B) :: unitno, nlines

  CALL obj%AllocateData(nnt=2)
  CALL obj%MakeZeros()
  obj%isInit = math%yes
  obj%nrow = 2
  obj%ncol = 2

  OPEN (NEWUNIT=unitno, STATUS="SCRATCH", ACTION="READWRITE")
  CALL obj%Display(msg="my algorithm", unitno=unitno)
  nlines = CountLines(unitno)
  CLOSE (unitno)
  CALL OK(nlines .GT. 2, "initiated: coefficients are written")
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

! Count the lines of a unit from its start
FUNCTION CountLines(unitno) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: unitno
  INTEGER(I4B) :: ans
  INTEGER(I4B) :: ios
  CHARACTER(1) :: c
  CHARACTER(256) :: msg

  REWIND (unitno)
  ans = 0
  readloop: DO
    READ (unitno, "(A)", IOSTAT=ios, IOMSG=msg) c
    IF (ios .NE. 0) EXIT readloop
    ans = ans + 1
  END DO readloop
END FUNCTION CountLines

END PROGRAM main

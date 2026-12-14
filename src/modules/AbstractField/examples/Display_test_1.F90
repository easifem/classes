!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Display the data common to all fields
!
! AbstractFieldDisplay writes msg and isInitiated. For an initiated
! field it also writes name, fieldType, engine and the sizes. Here the
! output goes to a scratch file, which is read back. ScalarField_ is the
! concrete field.

PROGRAM main
USE AbstractField_Class, ONLY: AbstractFieldDeallocate
USE AbstractField_Class, ONLY: AbstractFieldDisplay
USE AbstractField_Class, ONLY: AbstractFieldInitiate
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(ScalarField_) :: x
INTEGER(I4B) :: unitNo

CALL e%SetQuietMode(math%yes)

! Test 1: a field that is not initiated shows msg and isInitiated only
BLOCK
  OPEN (newunit=unitNo, status="SCRATCH", action="READWRITE")
  CALL AbstractFieldDisplay(obj=x, msg="field x", unitNo=unitNo)
  REWIND (unitNo)
  CALL OK(HasLine(unitNo, "field x"), "Display not init: msg")
  REWIND (unitNo)
  CALL OK(.NOT. HasLine(unitNo, "name : "), "Display not init: no name")
  CLOSE (unitNo)
END BLOCK

! Test 2: an initiated field shows its name and engine
BLOCK
  CALL AbstractFieldInitiate(obj=x, name="u", engine="NATIVE_SERIAL", &
                             local_n=4, global_n=4)
  OPEN (newunit=unitNo, status="SCRATCH", action="READWRITE")
  CALL AbstractFieldDisplay(obj=x, msg="field x", unitNo=unitNo)
  REWIND (unitNo)
  CALL OK(HasLine(unitNo, "name : u"), "Display: name")
  REWIND (unitNo)
  CALL OK(HasLine(unitNo, "engine : NATIVE_SERIAL"), "Display: engine")
  REWIND (unitNo)
  CALL OK(HasLine(unitNo, "global_n"), "Display: global_n")
  CLOSE (unitNo)
END BLOCK

CALL AbstractFieldDeallocate(x)

CONTAINS

! Returns true if a line of the file contains text
FUNCTION HasLine(iunit, text) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: iunit
  !! unit of the file, positioned at the start
  CHARACTER(*), INTENT(IN) :: text
  !! text to find
  LOGICAL(LGT) :: ans
  CHARACTER(256) :: line, iomsg
  INTEGER(I4B) :: ios

  ans = .FALSE.
  lineloop: DO
    READ (iunit, '(A)', iostat=ios, iomsg=iomsg) line
    IF (ios .NE. 0) EXIT lineloop
    IF (INDEX(line, text) .GT. 0) THEN
      ans = .TRUE.
      EXIT lineloop
    END IF
  END DO lineloop
END FUNCTION HasLine

END PROGRAM main

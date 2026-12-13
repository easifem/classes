!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display a material
!
! AbstractMaterial_ is abstract. The test uses an empty child type.
! Display writes to a scratch file, whose lines are read back.
!
! The tests check that Display writes:
!
! - only the message and isInitiated FALSE for a new object,
! - the message, name and number of properties when initiated,
! - one line per property name, with its index,
! - whether the property storage is allocated.

PROGRAM main
USE AbstractMaterial_Class, ONLY: AbstractMaterial_
USE AbstractMaterial_Class, ONLY: AbstractMaterialInitiate
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE, EXTENDS(AbstractMaterial_) :: TestMaterial_
END TYPE TestMaterial_

TYPE(TestMaterial_) :: obj
CHARACTER(80) :: lines(100)
INTEGER(I4B) :: n

CALL e%SetQuietMode(math%yes)

! Test 1: new object
BLOCK
  CALL DisplayLines(obj, lines, n)
  CALL OK(n .EQ. 2, "Display: two lines for a new object")
  CALL OK(lines(1) .EQ. "material", "Display: message")
  CALL OK(lines(2) .EQ. "isInitiated: FALSE", "Display: not initiated")
END BLOCK

CALL AbstractMaterialInitiate(obj, name="steel")
CALL obj%AddMaterial(name="density")
CALL obj%AddMaterial(name="youngsModulus")
CALL DisplayLines(obj, lines, n)

! Test 2: name and number of properties
BLOCK
  CALL OK(FindLine(lines, n, "isInitiated: TRUE") .GT. 0, &
          "Display: initiated")
  CALL OK(FindLine(lines, n, "name: steel") .GT. 0, "Display: name")
  CALL OK(HasText(lines, n, "tProperties") .GT. 0, &
          "Display: tProperties")
END BLOCK

! Test 3: one line per property
BLOCK
  CALL OK(FindLine(lines, n, "property (1): density") .GT. 0, &
          "Display: property 1")
  CALL OK(FindLine(lines, n, "property (2): youngsModulus") .GT. 0, &
          "Display: property 2")
END BLOCK

! Test 4: storage allocated
BLOCK
  CALL OK(FindLine(lines, n, "matProps ALLOCATED: TRUE") .GT. 0, &
          "Display: matProps allocated")
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

! Displays mat to a scratch file and reads its lines back
SUBROUTINE DisplayLines(mat, buf, nline)
  CLASS(AbstractMaterial_), INTENT(INOUT) :: mat
  CHARACTER(80), INTENT(OUT) :: buf(:)
  INTEGER(I4B), INTENT(OUT) :: nline
  CHARACTER(80) :: line, iomsg
  INTEGER(I4B) :: iunit, ios

  OPEN (NEWUNIT=iunit, STATUS="SCRATCH", ACTION="READWRITE")
  CALL mat%Display(msg="material", unitNo=iunit)
  REWIND (iunit)
  buf = ""
  nline = 0
  readLoop: DO
    READ (iunit, "(A)", IOSTAT=ios, IOMSG=iomsg) line
    IF (ios .NE. 0) EXIT readLoop
    nline = nline + 1
    IF (nline .LE. SIZE(buf)) buf(nline) = line
  END DO readLoop
  CLOSE (iunit)
END SUBROUTINE DisplayLines

! Returns the index of the first line equal to text, or 0
FUNCTION FindLine(buf, nline, text) RESULT(ans)
  CHARACTER(80), INTENT(IN) :: buf(:)
  INTEGER(I4B), INTENT(IN) :: nline
  CHARACTER(*), INTENT(IN) :: text
  INTEGER(I4B) :: ans
  INTEGER(I4B) :: ii

  ans = 0
  DO ii = 1, MIN(nline, SIZE(buf))
    IF (buf(ii) .EQ. text) THEN
      ans = ii
      RETURN
    END IF
  END DO
END FUNCTION FindLine

! Returns the index of the first line that contains text, or 0
FUNCTION HasText(buf, nline, text) RESULT(ans)
  CHARACTER(80), INTENT(IN) :: buf(:)
  INTEGER(I4B), INTENT(IN) :: nline
  CHARACTER(*), INTENT(IN) :: text
  INTEGER(I4B) :: ans
  INTEGER(I4B) :: ii

  ans = 0
  DO ii = 1, MIN(nline, SIZE(buf))
    IF (INDEX(buf(ii), text) .GT. 0) THEN
      ans = ii
      RETURN
    END IF
  END DO
END FUNCTION HasText

END PROGRAM main

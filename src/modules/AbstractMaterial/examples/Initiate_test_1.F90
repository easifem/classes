!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate an AbstractMaterial_ child with a name
!
! AbstractMaterial_ is abstract. The test uses an empty child type.
! AbstractMaterialInitiate sets the name and marks the object as
! initiated. It does not remove properties added before.
!
! The tests check that, after the call:
!
! - Display shows isInitiated TRUE and the name,
! - AddMaterial works (it needs an initiated object),
! - a second call keeps the properties and changes the name.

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

CALL e%SetQuietMode(math%yes)

! Test 1: name and isInitiated
BLOCK
  CHARACTER(80) :: lines(20)
  INTEGER(I4B) :: n
  CALL AbstractMaterialInitiate(obj, name="steel")
  CALL DisplayLines(obj, lines, n)
  CALL OK(FindLine(lines, n, "isInitiated: TRUE") .GT. 0, &
          "Initiate: isInitiated")
  CALL OK(FindLine(lines, n, "name: steel") .GT. 0, "Initiate: name")
END BLOCK

! Test 2: AddMaterial after Initiate
BLOCK
  CALL obj%AddMaterial(name="density")
  CALL OK(obj%IsMaterialPresent("density"), "Initiate: AddMaterial works")
END BLOCK

! Test 3: second call keeps the properties
BLOCK
  CHARACTER(80) :: lines(20)
  INTEGER(I4B) :: n
  CALL AbstractMaterialInitiate(obj, name="iron")
  CALL DisplayLines(obj, lines, n)
  CALL OK(FindLine(lines, n, "name: iron") .GT. 0, "Initiate: new name")
  CALL OK(obj%IsMaterialPresent("density"), &
          "Initiate: properties are kept")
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

END PROGRAM main

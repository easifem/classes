!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display a solid material
!
! Display writes the data of AbstractMaterial_, then whether the
! material has a stress strain model. If it has one, it also displays
! the model. Display writes to a scratch file, whose lines are read
! back.
!
! The tests check:
!
! - without a model: "stressStrainModel ASSOCIATED: FALSE",
! - with a model: "stressStrainModel ASSOCIATED: TRUE" and the
!   message line of the model.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE SolidMaterial_Class, ONLY: SolidMaterial_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(80) :: lines(100)
INTEGER(I4B) :: n

CALL e%SetQuietMode(math%yes)

! Test 1: no model
BLOCK
  TYPE(SolidMaterial_) :: obj
  CALL obj%Initiate(name="steel")
  CALL DisplayLines(obj, lines, n)
  CALL OK(lines(1) .EQ. "material", "Display: message")
  CALL OK(FindLine(lines, n, "name: steel") .GT. 0, "Display: name")
  CALL OK(FindLine(lines, n, "stressStrainModel ASSOCIATED: FALSE") &
          .GT. 0, "Display: no model")
  CALL OK(FindLine(lines, n, "stressStrainModel:") .EQ. 0, &
          "Display: no model data")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: with a model
BLOCK
  TYPE(SolidMaterial_) :: obj
  CALL obj%Initiate(name="steel", stressStrainModel="LinearElasticModel")
  CALL DisplayLines(obj, lines, n)
  CALL OK(FindLine(lines, n, "stressStrainModel ASSOCIATED: TRUE") &
          .GT. 0, "Display: model associated")
  CALL OK(FindLine(lines, n, "stressStrainModel:") .GT. 0, &
          "Display: model data")
  CALL obj%DEALLOCATE()
END BLOCK

CONTAINS

! Displays mat to a scratch file and reads its lines back
SUBROUTINE DisplayLines(mat, buf, nline)
  TYPE(SolidMaterial_), INTENT(INOUT) :: mat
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

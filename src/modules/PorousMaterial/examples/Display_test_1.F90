!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display a porous material
!
! Display (obj_Display) writes the data of AbstractMaterial_, then one
! line for each model pointer, followed by the model when it is
! associated. The test writes to a scratch file and reads the lines.
!
! The tests check that Display writes:
!
! - the message, isInitiated and the name,
! - "ASSOCIATED: FALSE" for missing models,
! - "ASSOCIATED: TRUE" and the model headers for models read from toml.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE PorousMaterial_Class, ONLY: PorousMaterial_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(80) :: lines(200)
INTEGER(I4B) :: n

CALL e%SetQuietMode(math%yes)

! Test 1: material without models
BLOCK
  TYPE(PorousMaterial_) :: obj
  CALL obj%Initiate(name="sand")
  CALL DisplayLines(obj, lines, n)
  CALL OK(lines(1) .EQ. "material", "Display: message")
  CALL OK(FindLine(lines, n, "isInitiated: TRUE") .GT. 0, &
          "Display: initiated")
  CALL OK(FindLine(lines, n, "name: sand") .GT. 0, "Display: name")
  CALL OK(FindLine(lines, n, "stressStrainModel ASSOCIATED: FALSE") &
          .GT. 0, "Display: no stressStrainModel")
  CALL OK(FindLine(lines, n, "capillaryModel ASSOCIATED: FALSE") &
          .GT. 0, "Display: no capillaryModel")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: material with models
BLOCK
  TYPE(PorousMaterial_) :: obj
  CALL obj%ImportFromToml(tomlName="porous", &
                          filename="./PorousMaterial.toml")
  CALL DisplayLines(obj, lines, n)
  CALL OK(FindLine(lines, n, "stressStrainModel ASSOCIATED: TRUE") &
          .GT. 0, "Display: stressStrainModel associated")
  CALL OK(FindLine(lines, n, "capillaryModel ASSOCIATED: TRUE") &
          .GT. 0, "Display: capillaryModel associated")
  CALL OK(FindLine(lines, n, "stressStrainModel:") .GT. 0, &
          "Display: stressStrainModel header")
  CALL OK(FindLine(lines, n, "capillaryModel:") .GT. 0, &
          "Display: capillaryModel header")
  CALL obj%DEALLOCATE()
END BLOCK

CONTAINS

! Displays mat to a scratch file and reads its lines back
SUBROUTINE DisplayLines(mat, buf, nline)
  TYPE(PorousMaterial_), INTENT(INOUT) :: mat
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

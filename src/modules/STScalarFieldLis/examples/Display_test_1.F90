!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display a LIS space-time scalar field
!
! Display writes msg and whether the LIS vector is available. Then it
! gathers the LIS vector into realVec and calls the Display method of
! STScalarField_. Display writes to a scratch file, whose lines are
! read back.
!
! The tests check:
!
! - the first line is msg,
! - the line "obj%lis_ptr associated: TRUE",
! - the field data follow (the output has more than two lines).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LisOmpEngine_Class, ONLY: LisOmpEngine_
USE STScalarFieldLis_Class, ONLY: STScalarFieldLis_
USE Test_Method, ONLY: OK
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "STScalarFieldLis_test.toml"
TYPE(LisOmpEngine_) :: lis
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(TimeFEDOF_), TARGET :: timefedof
TYPE(STScalarFieldLis_) :: u
CHARACTER(120) :: lines(500)
INTEGER(I4B) :: n

CALL e%SetQuietMode(math%yes)
CALL lis%Initiate()
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(tomlName="u", filename=tomlFileName, &
                      fedof=fedof, geofedof=geofedof, &
                      timefedof=timefedof, dom=dom)
CALL u%SetAll(VALUE=1.0_DFP)
CALL DisplayLines(u, lines, n)

! Test 1: the message comes first
BLOCK
  CALL OK(lines(1) .EQ. "field u", "Display: message")
END BLOCK

! Test 2: the LIS vector is available
BLOCK
  CALL OK(FindLine(lines, n, "obj%lis_ptr associated: TRUE") .GT. 0, &
          "Display: lis_ptr associated")
END BLOCK

! Test 3: the field data follow
BLOCK
  CALL OK(n .GT. 2, "Display: field data written")
END BLOCK

CALL u%DEALLOCATE()
CALL timefedof%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL lis%DEALLOCATE()

CONTAINS

! Displays the field to a scratch file and reads its lines back
SUBROUTINE DisplayLines(fld, buf, nline)
  TYPE(STScalarFieldLis_), INTENT(INOUT) :: fld
  CHARACTER(120), INTENT(OUT) :: buf(:)
  INTEGER(I4B), INTENT(OUT) :: nline
  CHARACTER(120) :: line
  CHARACTER(80) :: iomsg
  INTEGER(I4B) :: iunit, ios

  OPEN (NEWUNIT=iunit, STATUS="SCRATCH", ACTION="READWRITE")
  CALL fld%Display(msg="field u", unitNo=iunit)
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
  CHARACTER(120), INTENT(IN) :: buf(:)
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

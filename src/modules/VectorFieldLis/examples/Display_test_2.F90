!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display prints whether the LIS vector exists
!
! Display prints msg, then the line
! "obj%lis_ptr associated: TRUE" or "... FALSE". Only when the LIS
! vector exists, it gathers the values into realVec and prints the
! field. The output goes to a scratch file whose lines are read back.
!
! The tests check:
!
! - an empty field prints FALSE and nothing more,
! - an initiated field prints TRUE and the field data.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LisOmpEngine_Class, ONLY: LisOmpEngine_
USE Test_Method, ONLY: OK
USE VectorFieldLis_Class, ONLY: VectorFieldLis_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "VectorFieldLis_test.toml"
TYPE(LisOmpEngine_) :: lis
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(VectorFieldLis_) :: u, empty
CHARACTER(80) :: lines(500)
INTEGER(I4B) :: n

CALL e%SetQuietMode(math%yes)
CALL lis%Initiate()

! Test 1: an empty field
BLOCK
  CALL DisplayLines(empty, lines, n)
  CALL OK(n .EQ. 2, "Display empty: two lines")
  CALL OK(lines(1) .EQ. "empty", "Display empty: message")
  CALL OK(lines(2) .EQ. "obj%lis_ptr associated: FALSE", &
          "Display empty: LIS vector not associated")
END BLOCK

CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL u%SetAll(VALUE=1.0_DFP)

! Test 2: an initiated field
BLOCK
  CALL DisplayLines(u, lines, n)
  CALL OK(lines(2) .EQ. "obj%lis_ptr associated: TRUE", &
          "Display: LIS vector associated")
  CALL OK(n .GT. 3, "Display: field data is printed")
END BLOCK

CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL lis%DEALLOCATE()

CONTAINS

! Displays fld to a scratch file and reads its lines back
SUBROUTINE DisplayLines(fld, buf, nline)
  TYPE(VectorFieldLis_), INTENT(INOUT) :: fld
  CHARACTER(80), INTENT(OUT) :: buf(:)
  INTEGER(I4B), INTENT(OUT) :: nline
  CHARACTER(80) :: line, iomsg
  INTEGER(I4B) :: iunit, ios

  OPEN (NEWUNIT=iunit, STATUS="SCRATCH", ACTION="READWRITE")
  IF (fld%IsInitiated()) THEN
    CALL fld%Display(msg="u", unitno=iunit)
  ELSE
    CALL fld%Display(msg="empty", unitno=iunit)
  END IF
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

END PROGRAM main

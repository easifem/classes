!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display a space-time vector field on a unit
!
! Display(msg, unitNo) writes the data of the field, then spaceCompo
! and timeCompo, on unitNo. The test writes to a scratch file and reads
! the lines back: the message comes first, and the lines with
! spaceCompo and timeCompo are present.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE STVectorField_Class, ONLY: STVectorField_
USE Test_Method, ONLY: OK
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "STVectorField_test.toml"
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(TimeFEDOF_), TARGET :: timefedof
TYPE(STVectorField_) :: u
CHARACTER(256) :: aline, iomsg
INTEGER(I4B) :: unitNo, iostat, nlines
LOGICAL(LGT) :: hasMsg, hasSpace, hasTime

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(tomlName="u", filename=tomlFileName, &
                      fedof=fedof, geofedof=geofedof, &
                      timefedof=timefedof, dom=dom)

! Test 1: Display on a scratch file
BLOCK
  OPEN (newunit=unitNo, status="SCRATCH", action="READWRITE")
  CALL u%Display(msg="field u", unitNo=unitNo)
  REWIND (unitNo)

  nlines = 0
  hasMsg = .FALSE.
  hasSpace = .FALSE.
  hasTime = .FALSE.
  readLoop: DO
    READ (unitNo, "(A)", iostat=iostat, iomsg=iomsg) aline
    IF (iostat .NE. 0) EXIT readLoop
    nlines = nlines + 1
    IF (INDEX(aline, "field u") .GT. 0) hasMsg = .TRUE.
    IF (INDEX(aline, "spaceCompo = ") .GT. 0) hasSpace = .TRUE.
    IF (INDEX(aline, "timeCompo = ") .GT. 0) hasTime = .TRUE.
  END DO readLoop
  CLOSE (unitNo)

  CALL OK(nlines .GT. 2, "Display: lines written")
  CALL OK(hasMsg, "Display: message")
  CALL OK(hasSpace, "Display: spaceCompo")
  CALL OK(hasTime, "Display: timeCompo")
END BLOCK

CALL u%DEALLOCATE()
CALL timefedof%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main

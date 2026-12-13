!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display a space-time scalar field
!
! Display writes the message, the node field data and timeCompo. Here
! it writes to a text file, which is then searched for the message and
! for timeCompo.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE STScalarField_Class, ONLY: STScalarField_
USE Test_Method, ONLY: OK
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "STScalarField_test.toml"
CHARACTER(*), PARAMETER :: outFileName = "Display_test_1.txt"
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(TimeFEDOF_), TARGET :: timefedof
TYPE(STScalarField_) :: u

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(tomlName="u", filename=tomlFileName, &
                      fedof=fedof, geofedof=geofedof, &
                      timefedof=timefedof, dom=dom)

! Test 1: the message and timeCompo are written to the unit
BLOCK
  INTEGER(I4B) :: unitno, ios
  CHARACTER(256) :: line, iomsg
  LOGICAL(LGT) :: hasMsg, hasTimeCompo

  OPEN (NEWUNIT=unitno, FILE=outFileName, STATUS="REPLACE", &
        ACTION="READWRITE")
  CALL u%Display(msg="Display_test_1 field u", unitno=unitno)

  REWIND (unitno)
  hasMsg = .FALSE.
  hasTimeCompo = .FALSE.
  readLines: DO
    READ (unitno, "(A)", IOSTAT=ios, IOMSG=iomsg) line
    IF (ios .NE. 0) EXIT readLines
    IF (INDEX(line, "Display_test_1 field u") .GT. 0) hasMsg = .TRUE.
    IF (INDEX(line, "timeCompo") .GT. 0) hasTimeCompo = .TRUE.
  END DO readLines
  CLOSE (unitno, STATUS="DELETE")

  CALL OK(hasMsg, "Display: message written")
  CALL OK(hasTimeCompo, "Display: timeCompo written")
END BLOCK

CALL u%DEALLOCATE()
CALL timefedof%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main

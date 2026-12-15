!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Export to a text file prints nothing to the standard output
!
! The test connects the unit `stdout` to a file during the export. Then
! it connects the unit to the standard output again and counts the lines
! in the file.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: stdout
USE MSHFile_Class, ONLY: MSHFile_
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: mshname = "./meshdata/square_tri3.msh"
CHARACTER(*), PARAMETER :: outname = "Export_test_4.msh"
CHARACTER(*), PARAMETER :: logname = "Export_test_4.log"
TYPE(MSHFile_) :: msh
TYPE(TxtFile_) :: afile
INTEGER(I4B) :: unitNo, ios, tlines
CHARACTER(256) :: line, msg

CALL e%SetQuietMode(math%yes)

CALL msh%Initiate(filename=mshname, status="OLD", action="READ")
CALL msh%OPEN()
CALL msh%READ()

CALL afile%Initiate(filename=outname, status="REPLACE", action="WRITE")
CALL afile%OPEN()

OPEN (UNIT=stdout, FILE=logname, STATUS="REPLACE", ACTION="WRITE")
CALL msh%Export(afile=afile)
CLOSE (stdout)
OPEN (UNIT=stdout, FILE="/dev/stdout", STATUS="OLD", ACTION="WRITE")

CALL afile%DEALLOCATE()
CALL msh%DEALLOCATE()

! Test 1: the export wrote no line to the standard output
tlines = 0
OPEN (NEWUNIT=unitNo, FILE=logname, STATUS="OLD", ACTION="READWRITE")
readLines: DO
  READ (unitNo, "(A)", IOSTAT=ios, IOMSG=msg) line
  IF (ios .NE. 0) EXIT readLines
  tlines = tlines + 1
END DO readLines
CLOSE (unitNo, STATUS="DELETE")
CALL OK(tlines .EQ. 0, "Export: no output to stdout")

! delete the mesh file written by the test
OPEN (NEWUNIT=unitNo, FILE=outname, STATUS="OLD", ACTION="READWRITE")
CLOSE (unitNo, STATUS="DELETE")

END PROGRAM main

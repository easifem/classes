!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: The base64 appended data ends with a new line
!
! With the default dataFormat, VTK_BINARY_APPENDED, Close writes the
! base64 text of all arrays on one line, after an underscore. The end
! tag of AppendedData is on the next line. This test assumes a
! little-endian machine.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT32
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE VTKFile_Class, ONLY: VTKFile_
USE VTKFile_Class, ONLY: VTK_UNSTRUCTUREDGRID
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./WriteDataArray_test_7.vtu"
TYPE(VTKFile_) :: obj
CHARACTER(4096) :: dataLine, nextLine

CALL e%SetQuietMode(math%yes)

CALL obj%InitiateVTKFile(filename=filename, mode="NEW", &
                         dataStructureType=VTK_UNSTRUCTUREDGRID)
CALL obj%WriteDataArray(name=String("ids"), &
                        x=[1_INT32, 2_INT32, 3_INT32])
CALL obj%CLOSE()

CALL ReadDataLine(dataLine, nextLine)

! Test 1: the line has only the data
CALL OK(dataLine .EQ. "_DAAAAAEAAAACAAAAAwAAAA==", &
        "WriteDataArray (appended): line of the data")

! Test 2: the end tag is on the next line
CALL OK(ADJUSTL(nextLine) .EQ. "</AppendedData>", &
        "WriteDataArray (appended): line of the end tag")

CALL obj%DEALLOCATE(delete=math%yes)

CONTAINS

! Read the line that starts with an underscore and the line after it.
! Both are blank if there is no such line.
SUBROUTINE ReadDataLine(line1, line2)
  CHARACTER(*), INTENT(OUT) :: line1
  !! line that starts with an underscore
  CHARACTER(*), INTENT(OUT) :: line2
  !! the next line
  CHARACTER(4096) :: aline
  CHARACTER(256) :: iomsg
  INTEGER(I4B) :: unitNo, iostat

  line1 = ""
  line2 = ""
  OPEN (NEWUNIT=unitNo, FILE=filename, STATUS="OLD", ACTION="READ")
  readLoop: DO
    READ (unitNo, "(A)", IOSTAT=iostat, IOMSG=iomsg) aline
    IF (iostat .NE. 0) EXIT readLoop
    IF (line1 .NE. "") THEN
      line2 = aline
      EXIT readLoop
    END IF
    IF (aline(1:1) .EQ. "_") line1 = aline
  END DO readLoop
  CLOSE (unitNo)
END SUBROUTINE ReadDataLine

END PROGRAM main

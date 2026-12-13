!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: The root tag written by WriteRootTag
!
! InitiateVTKFile calls WriteRootTag. It writes the XML declaration
! and the start tag of VTKFile, with the type of the data structure
! and the byte order of the machine. This test reads these two lines
! back. It assumes a little-endian machine.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE VTKFile_Class, ONLY: VTKFile_
USE VTKFile_Class, ONLY: VTK_ASCII
USE VTKFile_Class, ONLY: VTK_POLYDATA
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./WriteRootTag_test_1.vtp"
TYPE(VTKFile_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%InitiateVTKFile(filename=filename, mode="NEW", &
                         dataFormat=VTK_ASCII, &
                         dataStructureType=VTK_POLYDATA)
CALL obj%CLOSE()

! Test 1: the XML declaration is the first line
BLOCK
  CALL OK(GetLine(filename, 1) .EQ. &
          '<?xml version="1.0" encoding="UTF-8"?>', &
          "WriteRootTag: XML declaration")
END BLOCK

! Test 2: the VTKFile start tag is the second line
BLOCK
  CALL OK(GetLine(filename, 2) .EQ. &
          '<VTKFile type="PolyData" version="1.0" '// &
          'byte_order="LittleEndian">', &
          "WriteRootTag: VTKFile start tag")
END BLOCK

CALL obj%DEALLOCATE(delete=math%yes)

CONTAINS

! Return line lineNo of a file, without leading blanks.
FUNCTION GetLine(fname, lineNo) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: fname
  !! file name
  INTEGER(I4B), INTENT(IN) :: lineNo
  !! line number
  CHARACTER(4096) :: ans
  !! the line
  INTEGER(I4B) :: unitNo, ii

  ans = ""
  OPEN (NEWUNIT=unitNo, FILE=fname, STATUS="OLD", ACTION="READ")
  DO ii = 1, lineNo
    READ (unitNo, "(A)") ans
  END DO
  CLOSE (unitNo)
  ans = ADJUSTL(ans)
END FUNCTION GetLine

END PROGRAM main

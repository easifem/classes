!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display the mesh format to a unit
!
! Display writes the message (when it is not blank) and then the
! format line. The test writes to a text file and reads it back.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE mshFormat_Class, ONLY: mshFormat_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: infile = "./meshdata/mshFormat_v22.msh"
CHARACTER(*), PARAMETER :: outfile = "./Display_mshFormat_test_1_out.txt"
TYPE(mshFormat_) :: obj
TYPE(TxtFile_) :: afile
INTEGER(I4B) :: error

CALL e%SetQuietMode(math%yes)

CALL OpenToRead(afile, infile)
error = 0
CALL obj%READ(mshFile=afile, error=error)
CALL afile%DEALLOCATE()

! Test 1: message line and format line
BLOCK
  CHARACTER(32) :: aline(2)

  CALL OpenToWrite(afile, outfile)
  CALL obj%Display("mesh format:", unitNo=afile%GetUnitNo())
  CALL afile%DEALLOCATE()

  CALL OpenToRead(afile, outfile)
  CALL afile%READ(val=aline(1))
  CALL afile%READ(val=aline(2))
  CALL afile%DEALLOCATE(delete=math%yes)

  CALL OK(TRIM(aline(1)) .EQ. "mesh format:", "Display: message line")
  CALL OK(TRIM(aline(2)) .EQ. "2.2 0 8", "Display: format line")
END BLOCK

! Test 2: a blank message writes only the format line
BLOCK
  TYPE(String) :: aline

  CALL OpenToWrite(afile, outfile)
  CALL obj%Display("", unitNo=afile%GetUnitNo())
  CALL afile%DEALLOCATE()

  CALL OpenToRead(afile, outfile)
  CALL afile%ReadLine(val=aline)
  CALL OK(aline%chars() .EQ. "2.2 0 8", &
          "Display (blank msg): format line")
  CALL afile%ReadLine(val=aline)
  CALL OK(afile%IsEOF(), "Display (blank msg): only one line")
  CALL afile%DEALLOCATE(delete=math%yes)
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

SUBROUTINE OpenToWrite(bfile, filename)
  TYPE(TxtFile_), INTENT(INOUT) :: bfile
  CHARACTER(*), INTENT(IN) :: filename
  CALL bfile%Initiate(filename=filename, status="REPLACE", &
                      action="WRITE")
  CALL bfile%OPEN()
END SUBROUTINE OpenToWrite

SUBROUTINE OpenToRead(bfile, filename)
  TYPE(TxtFile_), INTENT(INOUT) :: bfile
  CHARACTER(*), INTENT(IN) :: filename
  CALL bfile%Initiate(filename=filename, status="OLD", action="READ")
  CALL bfile%OPEN()
END SUBROUTINE OpenToRead

END PROGRAM main

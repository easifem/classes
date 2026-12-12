!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write the $Elements header line to a text file
!
! Write writes one line:
! `numEntityBlocks numElements minElementTag maxElementTag`.
! It does not write the `$Elements` tags or the element blocks.
! The test reads a header from a mesh, writes it to a new file,
! and reads the line back.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE mshElements_Class, ONLY: mshElements_
USE mshFormat_Class, ONLY: mshFormat_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: infile = "./meshdata/two_tri3_sparse.msh"
CHARACTER(*), PARAMETER :: outfile = "./el_Write_test_1_out.txt"
TYPE(mshElements_) :: obj
TYPE(mshFormat_) :: fmt
TYPE(TxtFile_) :: afile

CALL e%SetQuietMode(math%yes)

! Read the header from the mesh file
BLOCK
  INTEGER(I4B) :: error

  CALL afile%Initiate(filename=infile, status="OLD", action="READ")
  CALL afile%OPEN()
  error = 0
  CALL obj%READ(mshFile=afile, mshFormat=fmt, error=error)
  CALL afile%DEALLOCATE()
END BLOCK

! Test 1: Write gives one line with the four header values
BLOCK
  TYPE(String) :: aline

  CALL afile%Initiate(filename=outfile, status="REPLACE", &
                      action="WRITE")
  CALL afile%OPEN()
  CALL obj%WRITE(afile=afile)
  CALL afile%DEALLOCATE()

  CALL afile%Initiate(filename=outfile, status="OLD", action="READ")
  CALL afile%OPEN()
  CALL afile%ReadLine(val=aline)
  CALL afile%DEALLOCATE(delete=math%yes)

  CALL OK(TRIM(aline%chars()) .EQ. "1 2 5 9", "Write: header line")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main

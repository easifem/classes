!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Write the header line of an `INTENT(IN)` object
!
! `WriteHeader` takes the elements object as `INTENT(IN)` and calls
! Write. It compiles if Write does not change the object.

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
CHARACTER(*), PARAMETER :: outfile = "./el_Write_test_2_out.txt"
TYPE(mshElements_) :: obj
TYPE(mshFormat_) :: fmt
TYPE(TxtFile_) :: afile
TYPE(String) :: aline
INTEGER(I4B) :: error

CALL e%SetQuietMode(math%yes)

! Read the header from the mesh file
CALL afile%Initiate(filename=infile, status="OLD", action="READ")
CALL afile%OPEN()
error = 0
CALL obj%READ(mshFile=afile, mshFormat=fmt, error=error)
CALL afile%DEALLOCATE()

! Write the header line
CALL afile%Initiate(filename=outfile, status="REPLACE", action="WRITE")
CALL afile%OPEN()
CALL WriteHeader(obj, afile)
CALL afile%DEALLOCATE()

! Read the line and delete the file
CALL afile%Initiate(filename=outfile, status="OLD", action="READ")
CALL afile%OPEN()
CALL afile%ReadLine(val=aline)
CALL afile%DEALLOCATE(delete=math%yes)

! Test 1: the line has the four header values
CALL OK(TRIM(aline%chars()) .EQ. "1 2 5 9", "Write (INTENT(IN)): header")

CALL obj%DEALLOCATE()

CONTAINS

SUBROUTINE WriteHeader(el, file)
  TYPE(mshElements_), INTENT(IN) :: el
  !! elements object to write
  TYPE(TxtFile_), INTENT(INOUT) :: file
  !! output file, open for writing

  CALL el%WRITE(afile=file)
END SUBROUTINE WriteHeader

END PROGRAM main

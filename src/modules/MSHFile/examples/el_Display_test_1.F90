!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display the header of the $Elements section as a table
!
! Display writes the message and a markdown table with the number
! of elements, the number of entity blocks, the element tag range
! and the sparse flag. The test writes to a file unit and reads
! the lines back.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE mshElements_Class, ONLY: Display
USE mshElements_Class, ONLY: mshElements_
USE mshFormat_Class, ONLY: mshFormat_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: infile = "./meshdata/two_tri3_sparse.msh"
CHARACTER(*), PARAMETER :: outfile = "./el_Display_test_1_out.txt"
INTEGER(I4B), PARAMETER :: maxLines = 20
TYPE(mshElements_) :: obj
TYPE(mshFormat_) :: fmt
TYPE(TxtFile_) :: afile
TYPE(String) :: lines(maxLines)
INTEGER(I4B) :: nlines

CALL e%SetQuietMode(math%yes)

! Read the header "1 2 5 9" from the mesh file
BLOCK
  INTEGER(I4B) :: error

  CALL afile%Initiate(filename=infile, status="OLD", action="READ")
  CALL afile%OPEN()
  error = 0
  CALL obj%READ(mshFile=afile, mshFormat=fmt, error=error)
  CALL afile%DEALLOCATE()
END BLOCK

! Display to a file, then read all lines back
CALL afile%Initiate(filename=outfile, status="REPLACE", action="WRITE")
CALL afile%OPEN()
CALL Display(obj, "mshElements", afile%GetUnitNo())
CALL afile%DEALLOCATE()

CALL afile%Initiate(filename=outfile, status="OLD", action="READ")
CALL afile%OPEN()
nlines = 0
readLoop: DO
  IF (nlines .GE. maxLines) EXIT readLoop
  nlines = nlines + 1
  CALL afile%ReadLine(val=lines(nlines))
  IF (afile%IsEOF()) THEN
    nlines = nlines - 1
    EXIT readLoop
  END IF
END DO readLoop
CALL afile%DEALLOCATE(delete=math%yes)

! Test 1: the message is the first line
CALL OK(TRIM(lines(1)%chars()) .EQ. "mshElements", "Display: message")

! Test 2: the table rows hold the header values
CALL OK(HasLine("| Total Elements    |    2 |"), &
        "Display: total elements")
CALL OK(HasLine("| Total Entities |    1 |"), &
        "Display: total entities")
CALL OK(HasLine("| Min Element Tag   |    5 |"), &
        "Display: min element tag")
CALL OK(HasLine("| Max Element Tag   |    9 |"), &
        "Display: max element tag")

CALL obj%DEALLOCATE()

CONTAINS

FUNCTION HasLine(str) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: str
  LOGICAL(LGT) :: ans
  INTEGER(I4B) :: ii
  ans = .FALSE.
  DO ii = 1, nlines
    IF (INDEX(lines(ii)%chars(), str) .GT. 0) THEN
      ans = .TRUE.
      RETURN
    END IF
  END DO
END FUNCTION HasLine

END PROGRAM main

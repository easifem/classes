!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Write IntVector_ objects that have unused storage
!
! An IntVector_ holds its data in val(1:tsize). The array val can be
! longer, for example after Append. Write puts only the first tsize
! values in the file. The test reads the lines back as strings.

PROGRAM main
USE BaseType, ONLY: IntVector_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE IntVector_AppendMethod, ONLY: Append
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "./Write_test_5_out.txt"
TYPE(TxtFile_) :: obj
TYPE(IntVector_) :: ivecs(2)

CALL e%SetQuietMode(math%yes)

! Append of one value reserves storage for more values
CALL Append(ivecs(1), 1_I4B)
CALL Append(ivecs(1), 2_I4B)
CALL Append(ivecs(1), 3_I4B)
CALL Append(ivecs(2), 4_I4B)

CALL OK(SIZE(ivecs(1)%val) .GT. ivecs(1)%tsize, &
        "Append: val is longer than tsize")

! Test 1: one IntVector_ as a row
BLOCK
  TYPE(String), ALLOCATABLE :: lines(:)
  LOGICAL(LGT) :: isok

  CALL OpenToWrite(obj, fname)
  CALL obj%WRITE(val=ivecs(1), orient="ROW")
  CALL obj%DEALLOCATE()
  CALL ReadBack(obj, fname, lines)

  isok = SIZE(lines) .EQ. 1
  CALL OK(isok, "Write (IntVector_, ROW): 1 line")
  IF (isok) CALL OK(CountValues(lines(1)) .EQ. 3, &
                    "Write (IntVector_, ROW): 3 values")
END BLOCK

! Test 2: one IntVector_ as a column
BLOCK
  TYPE(String), ALLOCATABLE :: lines(:)

  CALL OpenToWrite(obj, fname)
  CALL obj%WRITE(val=ivecs(1), orient="COL")
  CALL obj%DEALLOCATE()
  CALL ReadBack(obj, fname, lines)

  CALL OK(SIZE(lines) .EQ. 3, "Write (IntVector_, COL): 3 lines")
END BLOCK

! Test 3: an array of IntVector_, one vector for each line
BLOCK
  TYPE(String), ALLOCATABLE :: lines(:)
  LOGICAL(LGT) :: isok

  CALL OpenToWrite(obj, fname)
  CALL obj%WRITE(val=ivecs)
  CALL obj%DEALLOCATE()
  CALL ReadBack(obj, fname, lines)

  isok = SIZE(lines) .EQ. 2
  CALL OK(isok, "Write (IntVector_ array): 2 lines")
  IF (isok) THEN
    CALL OK(CountValues(lines(1)) .EQ. 3, &
            "Write (IntVector_ array): 3 values in line 1")
    CALL OK(CountValues(lines(2)) .EQ. 1, &
            "Write (IntVector_ array): 1 value in line 2")
  END IF
END BLOCK

CONTAINS

SUBROUTINE OpenToWrite(afile, filename)
  TYPE(TxtFile_), INTENT(INOUT) :: afile
  CHARACTER(*), INTENT(IN) :: filename
  CALL afile%Initiate(filename=filename, status="REPLACE", &
                      action="WRITE")
  CALL afile%OPEN()
END SUBROUTINE OpenToWrite

! Reads all lines of the file and deletes it
SUBROUTINE ReadBack(afile, filename, lines)
  TYPE(TxtFile_), INTENT(INOUT) :: afile
  CHARACTER(*), INTENT(IN) :: filename
  TYPE(String), ALLOCATABLE, INTENT(INOUT) :: lines(:)
  CALL afile%Initiate(filename=filename, status="OLD", action="READ")
  CALL afile%OPEN()
  CALL afile%ReadLines(val=lines)
  CALL afile%DEALLOCATE(delete=math%yes)
END SUBROUTINE ReadBack

! Returns the number of values in a line, split at spaces
FUNCTION CountValues(aline) RESULT(ans)
  TYPE(String), INTENT(IN) :: aline
  INTEGER(I4B) :: ans
  TYPE(String), ALLOCATABLE :: tokens(:)
  CALL aline%Split(tokens=tokens, sep=" ")
  ans = SIZE(tokens)
END FUNCTION CountValues

END PROGRAM main

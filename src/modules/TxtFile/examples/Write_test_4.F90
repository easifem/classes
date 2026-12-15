!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Write several scalars on one line with advance="NO"
!
! With advance="NO" the line stays open and Write puts the separator
! of the file after the value. The default separator is a space, so
! Read can split the values again. nextRow ends the line.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "./Write_test_4_out.txt"
TYPE(TxtFile_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: integers on one line, with the default separator
BLOCK
  INTEGER(I4B), ALLOCATABLE :: imat(:, :)

  CALL obj%Initiate(filename=fname, status="REPLACE", action="WRITE")
  CALL obj%OPEN()
  CALL obj%WRITE(val=1_I4B, advance="NO")
  CALL obj%WRITE(val=2_I4B, advance="NO")
  CALL obj%nextRow()
  CALL obj%WRITE(val=3_I4B, advance="NO")
  CALL obj%WRITE(val=4_I4B)
  CALL obj%DEALLOCATE()

  CALL obj%Initiate(filename=fname, status="OLD", action="READ")
  CALL obj%OPEN()
  CALL obj%READ(val=imat)
  CALL obj%DEALLOCATE(delete=math%yes)

  CALL OK(ALL(SHAPE(imat) .EQ. [2, 2]), &
          "Write (advance='NO'): 2 lines with 2 values")
  IF (ALL(SHAPE(imat) .EQ. [2, 2])) THEN
    CALL OK(ALL(imat(1, :) .EQ. [1, 2]), "Write (advance='NO'): line 1")
    CALL OK(ALL(imat(2, :) .EQ. [3, 4]), "Write (advance='NO'): line 2")
  END IF
END BLOCK

! Test 2: text on one line, with a comma as separator
BLOCK
  TYPE(String) :: aline

  CALL obj%Initiate(filename=fname, status="REPLACE", action="WRITE", &
                    separator=",")
  CALL obj%OPEN()
  CALL obj%WRITE(val="a", advance="NO")
  CALL obj%WRITE(val="b")
  CALL obj%DEALLOCATE()

  CALL obj%Initiate(filename=fname, status="OLD", action="READ")
  CALL obj%OPEN()
  CALL obj%ReadLine(val=aline)
  CALL obj%DEALLOCATE(delete=math%yes)

  CALL OK(aline%chars() .EQ. "a,b", "Write (advance='NO'): comma")
END BLOCK

END PROGRAM main

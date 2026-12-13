!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read scalar values from a text file
!
! Read with a scalar argument reads the next valid record and
! converts the whole record to the type of the argument. It does
! not rewind the file, so successive calls read successive records.
! `TxtFile_data_3.txt` has a comment line, then 42, 2.5, true and
! a line of text.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

TYPE(TxtFile_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(filename="./TxtFile_data_3.txt", status="OLD", &
                  action="READ")
CALL obj%OPEN()

! Test 1: read an integer, skipping the comment line
BLOCK
  INTEGER(I4B) :: ival, iostat

  ival = 0
  CALL obj%READ(val=ival, iostat=iostat, ignoreComment=math%yes)
  CALL OK(ival .EQ. 42, "Read (INTEGER scalar): 42")
END BLOCK

! Test 2: read a real number from the next record
BLOCK
  REAL(DFP) :: rval
  INTEGER(I4B) :: iostat

  rval = 0.0_DFP
  CALL obj%READ(val=rval, iostat=iostat, ignoreComment=math%yes)
  CALL OK(ABS(rval - 2.5_DFP) .LT. 1.0E-10_DFP, &
          "Read (REAL scalar): 2.5")
END BLOCK

! Test 3: read a logical value from the next record
BLOCK
  LOGICAL(LGT) :: bval
  INTEGER(I4B) :: iostat

  bval = math%no
  CALL obj%READ(val=bval, iostat=iostat, ignoreComment=math%yes)
  CALL OK(bval, "Read (LOGICAL scalar): true")
END BLOCK

! Test 4: the next record is the line of text
BLOCK
  TYPE(String) :: aline

  CALL obj%ReadLine(val=aline)
  CALL OK(aline%chars() .EQ. "hello world", "ReadLine: after scalars")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main

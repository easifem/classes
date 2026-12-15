!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Read scalar values without the iostat argument
!
! The argument iostat of the generic Read is optional for scalars,
! except for INT32 and INT64. `TxtFile_data_3.txt` has a comment line,
! then 42, 2.5, true and a line of text.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

TYPE(TxtFile_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(filename="./TxtFile_data_3.txt", status="OLD", &
                  action="READ")
CALL obj%OPEN()

! Test 1: read an integer
BLOCK
  INTEGER(INT16) :: ival

  ival = 0_INT16
  CALL obj%READ(val=ival, ignoreComment=math%yes)
  CALL OK(ival .EQ. 42_INT16, "Read (INT16 scalar, no iostat): 42")
END BLOCK

! Test 2: read a real number
BLOCK
  REAL(DFP) :: rval

  rval = 0.0_DFP
  CALL obj%READ(val=rval)
  CALL OK(ABS(rval - 2.5_DFP) .LT. 1.0E-10_DFP, &
          "Read (REAL scalar, no iostat): 2.5")
END BLOCK

! Test 3: read a logical value
BLOCK
  LOGICAL(LGT) :: bval

  bval = math%no
  CALL obj%READ(val=bval)
  CALL OK(bval, "Read (LOGICAL scalar, no iostat): true")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main

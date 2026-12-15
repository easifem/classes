!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Set an echo unit that comes from OPEN(NEWUNIT=)
!
! OPEN(NEWUNIT=) gives a negative unit number. SetEchoUnit accepts it,
! and ReadLine writes the lines it reads to this unit. The value -1
! removes the echo unit.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

TYPE(TxtFile_) :: obj
INTEGER(I4B) :: echounit

CALL e%SetQuietMode(math%yes)

OPEN (NEWUNIT=echounit, STATUS="SCRATCH", ACTION="READWRITE", &
      FORM="FORMATTED")

! Test 1: SetEchoUnit stores the negative unit number
BLOCK
  CALL OK(echounit .LT. 0, "NEWUNIT: unit number is negative")
  CALL obj%SetEchoUnit(echounit)
  CALL OK(obj%GetEchoUnit() .EQ. echounit, "SetEchoUnit: NEWUNIT unit")
END BLOCK

! Test 2: ReadLine echoes the line to the unit
BLOCK
  TYPE(String) :: aline
  INTEGER(I4B) :: iostat
  CHARACTER(64) :: echoed

  CALL obj%Initiate(filename="./TxtFile_data_1.txt", status="OLD", &
                    action="READ")
  CALL obj%OPEN()
  CALL obj%SetEchoUnit(echounit)
  CALL obj%SetEchoStat(math%yes)

  CALL obj%ReadLine(val=aline, iostat=iostat)

  REWIND (echounit)
  READ (echounit, "(A)") echoed
  CALL OK(TRIM(echoed) .EQ. &
          "# integer data with comments and a blank line", &
          "ReadLine (echo): first line")
END BLOCK

! Test 3: -1 removes the echo unit
BLOCK
  CALL obj%SetEchoStat(math%no)
  CALL obj%SetEchoUnit(-1)
  CALL OK(obj%GetEchoUnit() .EQ. -1, "SetEchoUnit: -1")
  CALL obj%DEALLOCATE()
END BLOCK

CLOSE (echounit)

END PROGRAM main

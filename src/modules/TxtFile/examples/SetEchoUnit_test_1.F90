!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the echo unit and echo the lines read by ReadLine
!
! The echo unit is -1 by default. SetEchoUnit sets it and
! GetEchoUnit returns it. The unit must be positive and must not
! be stdout or stderr. With the echo status true, ReadLine writes
! each line it reads to the echo unit.
!
! The echo file is opened on the fixed unit 91, because
! SetEchoUnit refuses the negative units that OPEN(NEWUNIT=) gives.
! The echo file is deleted at the end.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: echofile = "./SetEchoUnit_test_1_echo.txt"
INTEGER(I4B), PARAMETER :: echounit = 91
TYPE(TxtFile_) :: obj

CALL e%SetQuietMode(math%yes)

OPEN (UNIT=echounit, FILE=echofile, STATUS="REPLACE", &
      ACTION="READWRITE", FORM="FORMATTED")

! Test 1: default echo unit is -1
BLOCK
  CALL OK(obj%GetEchoUnit() .EQ. -1, "GetEchoUnit: default is -1")
END BLOCK

! Test 2: SetEchoUnit stores the unit number
BLOCK
  CALL obj%SetEchoUnit(echounit)
  CALL OK(obj%GetEchoUnit() .EQ. echounit, "SetEchoUnit: unit number")
END BLOCK

! Test 3: ReadLine echoes the line to the echo unit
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
  CALL obj%ReadLine(val=aline, iostat=iostat)

  REWIND (echounit)
  READ (echounit, "(A)") echoed
  CALL OK(TRIM(echoed) .EQ. &
          "# integer data with comments and a blank line", &
          "ReadLine (echo): first line")
  READ (echounit, "(A)") echoed
  CALL OK(TRIM(echoed) .EQ. "1 2 3", "ReadLine (echo): second line")

  CALL obj%DEALLOCATE()
END BLOCK

CLOSE (echounit, STATUS="DELETE")

END PROGRAM main

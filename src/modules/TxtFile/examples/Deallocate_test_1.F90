!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate closes the file and resets the echo settings
!
! Deallocate closes an open file and sets the echo status to false
! and the echo unit to -1. With delete=.TRUE. it also deletes the
! file from the disk.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: outfile = "./Deallocate_test_1_out.txt"
INTEGER(I4B), PARAMETER :: echounit = 99
TYPE(TxtFile_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: Deallocate keeps the file and resets the echo settings
BLOCK
  LOGICAL :: isexist

  CALL obj%Initiate(filename=outfile, status="REPLACE", action="WRITE")
  CALL obj%OPEN()
  CALL obj%SetEchoStat(math%yes)
  OPEN (UNIT=echounit, STATUS="SCRATCH", ACTION="READWRITE")
  CALL obj%SetEchoUnit(echounit)
  CALL obj%DEALLOCATE()
  CLOSE (echounit)

  CALL OK(.NOT. obj%IsOpen(), "Deallocate: not IsOpen")
  CALL OK(.NOT. obj%IsInitiated(), "Deallocate: not IsInitiated")
  CALL OK(.NOT. obj%GetEchoStat(), "Deallocate: echo status is false")
  CALL OK(obj%GetEchoUnit() .EQ. -1, "Deallocate: echo unit is -1")

  INQUIRE (FILE=outfile, EXIST=isexist)
  CALL OK(isexist, "Deallocate: file is kept")
END BLOCK

! Test 2: Deallocate with delete=.TRUE. removes the file
BLOCK
  LOGICAL :: isexist

  CALL obj%Initiate(filename=outfile, status="OLD", action="READ")
  CALL obj%OPEN()
  CALL obj%DEALLOCATE(delete=math%yes)

  INQUIRE (FILE=outfile, EXIST=isexist)
  CALL OK(.NOT. isexist, "Deallocate (delete): file is removed")
END BLOCK

END PROGRAM main

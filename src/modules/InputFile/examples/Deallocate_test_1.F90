!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Deallocate an input file
!
! The test writes a file with one line and reads it with an
! InputFile_ that echoes the lines it reads.
!
! The tests check that:
!
! - Deallocate closes the file and resets echo status, echo unit and
!   probe,
! - a call through a parent class object resets them too,
! - Deallocate with delete=.TRUE. deletes the file.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranFile_Class, ONLY: FortranFile_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE InputFile_Class, ONLY: InputFile_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "Deallocate_test_1.txt"
INTEGER(I4B), PARAMETER :: echoUnit = 91
TYPE(InputFile_) :: infile
TYPE(String) :: line

CALL e%SetQuietMode(math%yes)

CALL MakeInput(filename)
OPEN (UNIT=echoUnit, STATUS="SCRATCH", ACTION="READWRITE")

! Test 1: Deallocate resets the object
BLOCK
  CALL StartReading()
  CALL infile%DEALLOCATE()
  CALL CheckReset("Deallocate")
END BLOCK

! Test 2: Deallocate called through the parent class
BLOCK
  CALL StartReading()
  CALL DeallocateParent(infile)
  CALL CheckReset("parent class")
END BLOCK

! Test 3: Deallocate with delete removes the file
BLOCK
  LOGICAL(LGT) :: isthere
  CALL StartReading()
  CALL infile%DEALLOCATE(delete=math%yes)
  INQUIRE (FILE=filename, EXIST=isthere)
  CALL OK(.NOT. isthere, "Deallocate: file deleted")
END BLOCK

CLOSE (echoUnit)

CONTAINS

! Opens the file and reads one line with the echo on
SUBROUTINE StartReading()
  CALL infile%Initiate(filename=filename)
  CALL infile%OPEN()
  CALL infile%SetEchoUnit(echoUnit)
  CALL infile%SetEchoStat(math%yes)
  CALL infile%ReadLine(line)
END SUBROUTINE StartReading

! Checks that infile has its default state
SUBROUTINE CheckReset(label)
  CHARACTER(*), INTENT(IN) :: label
  CALL OK(.NOT. infile%IsOpen(), label//": file closed")
  CALL OK(.NOT. infile%IsInitiated(), label//": not initiated")
  CALL OK(.NOT. infile%GetEchoStat(), label//": echo status reset")
  CALL OK(infile%GetEchoUnit() .EQ. -1, label//": echo unit reset")
  CALL OK(infile%GetProbe() .EQ. " ", label//": probe reset")
END SUBROUTINE CheckReset

! Deallocates a file object of any child class
SUBROUTINE DeallocateParent(obj)
  CLASS(FortranFile_), INTENT(INOUT) :: obj
  CALL obj%DEALLOCATE()
END SUBROUTINE DeallocateParent

! Writes the input file of the test
SUBROUTINE MakeInput(fname)
  CHARACTER(*), INTENT(IN) :: fname
  INTEGER(I4B) :: iunit

  OPEN (NEWUNIT=iunit, FILE=fname, STATUS="REPLACE", ACTION="WRITE")
  WRITE (iunit, "(A)") "only line"
  CLOSE (iunit)
END SUBROUTINE MakeInput

END PROGRAM main

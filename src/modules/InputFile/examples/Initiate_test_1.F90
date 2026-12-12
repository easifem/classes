!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate an input file
!
! Initiate always opens the file as an old, sequential, formatted
! file with read access. It ignores the optional arguments that ask
! for something else.
!
! The tests check that:
!
! - Initiate with only the file name gives a read-only formatted file,
! - status, access, form and action given to Initiate are ignored,
! - the file can then be read.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE InputFile_Class, ONLY: InputFile_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "Initiate_test_1.txt"
TYPE(String) :: line

CALL e%SetQuietMode(math%yes)

CALL MakeInput(filename)

! Test 1: only the file name
BLOCK
  TYPE(InputFile_) :: infile
  CALL infile%Initiate(filename=filename)
  CALL infile%OPEN()
  CALL OK(infile%IsInitiated(), "name only: initiated")
  CALL OK(infile%IsOpen(), "name only: open")
  CALL OK(infile%IsRead(), "name only: read access")
  CALL OK(.NOT. infile%IsWrite(), "name only: no write access")
  CALL OK(infile%IsFormatted(), "name only: formatted")
  CALL OK(.NOT. infile%IsDirect(), "name only: sequential")
  CALL infile%Clear()
END BLOCK

! Test 2: the optional arguments are ignored
BLOCK
  TYPE(InputFile_) :: infile
  CALL infile%Initiate(filename=filename, status="NEW", &
                       access="DIRECT", form="UNFORMATTED", &
                       action="WRITE", recl=10)
  CALL infile%OPEN()
  CALL OK(infile%IsOpen(), "options: open")
  CALL OK(infile%IsRead(), "options: read access")
  CALL OK(.NOT. infile%IsWrite(), "options: no write access")
  CALL OK(infile%IsFormatted(), "options: formatted")
  CALL OK(.NOT. infile%IsDirect(), "options: sequential")

  ! Test 3: the file can be read
  CALL infile%ReadLine(line)
  CALL OK(line%chars() .EQ. "first line", "options: read first line")
  CALL infile%Clear(Delete=math%yes)
END BLOCK

CONTAINS

! Writes the input file of the test
SUBROUTINE MakeInput(fname)
  CHARACTER(*), INTENT(IN) :: fname
  INTEGER(I4B) :: iunit

  OPEN (NEWUNIT=iunit, FILE=fname, STATUS="REPLACE", ACTION="WRITE")
  WRITE (iunit, "(A)") "first line"
  WRITE (iunit, "(A)") "second line"
  CLOSE (iunit)
END SUBROUTINE MakeInput

END PROGRAM main

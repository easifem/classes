!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Read errors end the read routines with a positive iostat
!
! The file is open with write access only, so every read fails.
! ReadLine, ReadLines and the generic Read must return and give a
! positive iostat. ReadLine also gives the I/O message in iomsg. In
! debug mode the routines raise an error, so the test switches off the
! stop on error.

PROGRAM main
USE BaseType, ONLY: IntVector_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "./ReadLine_test_2_out.txt"
TYPE(TxtFile_) :: obj

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

CALL obj%Initiate(filename=fname, status="REPLACE", action="WRITE")
CALL obj%OPEN()

! Test 1: ReadLine returns with a positive iostat
BLOCK
  TYPE(String) :: aline
  INTEGER(I4B) :: iostat
  CHARACTER(256) :: iomsg

  iostat = 0
  CALL obj%ReadLine(val=aline, iostat=iostat, iomsg=iomsg)
  CALL OK(iostat .GT. 0, "ReadLine: iostat is positive")
  CALL OK(.NOT. obj%IsEOF(), "ReadLine: end-of-file flag is not set")

  ! iomsg is a text, not only the digits of iostat
  CALL OK(VERIFY(TRIM(iomsg), "-0123456789") .GT. 0, &
          "ReadLine: iomsg is a message")
END BLOCK

! Test 2: ReadLines
BLOCK
  TYPE(String), ALLOCATABLE :: lines(:)
  INTEGER(I4B) :: iostat

  iostat = 0
  CALL obj%ReadLines(val=lines, iostat=iostat)
  CALL OK(iostat .GT. 0, "ReadLines: iostat is positive")
  CALL OK(SIZE(lines) .EQ. 0, "ReadLines: no lines")
END BLOCK

! Test 3: Read a scalar, which keeps its value
BLOCK
  INTEGER(I4B) :: val, iostat

  val = 5
  iostat = 0
  CALL obj%READ(val=val, iostat=iostat)
  CALL OK(iostat .GT. 0, "Read (scalar): iostat is positive")
  CALL OK(val .EQ. 5, "Read (scalar): value is unchanged")
END BLOCK

! Test 4: Read a vector
BLOCK
  REAL(DFP), ALLOCATABLE :: val(:)
  INTEGER(I4B) :: iostat

  iostat = 0
  CALL obj%READ(val=val, iostat=iostat)
  CALL OK(iostat .GT. 0, "Read (vector): iostat is positive")
END BLOCK

! Test 5: Read a matrix
BLOCK
  REAL(DFP), ALLOCATABLE :: val(:, :)
  INTEGER(I4B) :: iostat

  iostat = 0
  CALL obj%READ(val=val, iostat=iostat)
  CALL OK(iostat .GT. 0, "Read (matrix): iostat is positive")
END BLOCK

! Test 6: Read an IntVector_ and an array of IntVector_
BLOCK
  TYPE(IntVector_) :: val
  TYPE(IntVector_), ALLOCATABLE :: vals(:)
  INTEGER(I4B) :: iostat

  iostat = 0
  CALL obj%READ(val=val, iostat=iostat)
  CALL OK(iostat .GT. 0, "Read (IntVector_): iostat is positive")

  iostat = 0
  CALL obj%READ(val=vals, iostat=iostat)
  CALL OK(iostat .GT. 0, "Read (IntVector_ array): iostat is positive")
END BLOCK

CALL e%SetStopOnError(math%yes)
CALL obj%DEALLOCATE(delete=math%yes)

END PROGRAM main

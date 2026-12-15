!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Read numbers from a file with comment and blank lines
!
! The numeric Read, GetTotalData and GetTotalDataBounds skip comment
! and blank lines by default, because these lines hold no data.
! `TxtFile_data_1.txt` has 3 data lines with 3, 3 and 2 values, two
! comment lines and one blank line.

PROGRAM main
USE BaseType, ONLY: IntVector_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

TYPE(TxtFile_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(filename="./TxtFile_data_1.txt", status="OLD", &
                  action="READ")
CALL obj%OPEN()

! Test 1: count the values and the records
BLOCK
  INTEGER(I4B) :: bounds(2)

  CALL OK(obj%GetTotalData() .EQ. 8, "GetTotalData: default options")

  bounds = obj%GetTotalDataBounds()
  CALL OK(ALL(bounds .EQ. [3, 3]), "GetTotalDataBounds: default options")

  ! The arguments replace the default values
  bounds = obj%GetTotalDataBounds(ignoreBlank=math%no)
  CALL OK(bounds(1) .EQ. 4, "GetTotalDataBounds: ignoreBlank is false")

  bounds = obj%GetTotalDataBounds(ignoreComment=math%no)
  CALL OK(bounds(1) .EQ. 5, "GetTotalDataBounds: ignoreComment is false")
END BLOCK

! Test 2: read a vector
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ivec(:)
  LOGICAL(LGT) :: isok

  CALL obj%READ(val=ivec)
  isok = SIZE(ivec) .EQ. 8
  CALL OK(isok, "Read (vector): size")
  IF (isok) CALL OK(ALL(ivec .EQ. [1, 2, 3, 4, 5, 6, 7, 8]), &
                    "Read (vector): values")
END BLOCK

! Test 3: read a matrix
BLOCK
  INTEGER(I4B), ALLOCATABLE :: imat(:, :)
  LOGICAL(LGT) :: isok

  CALL obj%READ(val=imat)
  isok = ALL(SHAPE(imat) .EQ. [3, 3])
  CALL OK(isok, "Read (matrix): shape")
  IF (isok) CALL OK(ALL(imat(2, :) .EQ. [4, 5, 6]), &
                    "Read (matrix): row 2")
END BLOCK

! Test 4: read one IntVector_ for the file and one for each record
BLOCK
  TYPE(IntVector_) :: ivec
  TYPE(IntVector_), ALLOCATABLE :: ivecs(:)
  LOGICAL(LGT) :: isok

  CALL obj%READ(val=ivec)
  isok = ivec%tsize .EQ. 8
  CALL OK(isok, "Read (IntVector_): size")
  IF (isok) CALL OK(ALL(ivec%val(1:8) .EQ. [1, 2, 3, 4, 5, 6, 7, 8]), &
                    "Read (IntVector_): values")

  CALL obj%READ(val=ivecs)
  isok = SIZE(ivecs) .EQ. 3
  CALL OK(isok, "Read (IntVector_ array): 3 records")
  IF (isok) CALL OK(ALL(ivecs(2)%val(1:3) .EQ. [4, 5, 6]), &
                    "Read (IntVector_ array): record 2")
END BLOCK

CALL obj%DEALLOCATE()

! Test 5: read a scalar after a comment line and a blank line
BLOCK
  CHARACTER(*), PARAMETER :: fname = "./Read_test_6_out.txt"
  INTEGER(I4B) :: ival, unitno, iostat

  OPEN (NEWUNIT=unitno, FILE=fname, STATUS="REPLACE", ACTION="WRITE")
  WRITE (unitno, "(A)") "# one value"
  WRITE (unitno, "(A)") ""
  WRITE (unitno, "(A)") "42"
  CLOSE (unitno)

  CALL obj%Initiate(filename=fname, status="OLD", action="READ")
  CALL obj%OPEN()

  ival = 0
  CALL obj%READ(val=ival, iostat=iostat)
  CALL OK(ival .EQ. 42, "Read (scalar): 42")

  CALL obj%DEALLOCATE(delete=math%yes)
END BLOCK

END PROGRAM main

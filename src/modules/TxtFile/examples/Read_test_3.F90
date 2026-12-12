!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read a text file into IntVector_ and RealVector_ objects
!
! Read with a scalar IntVector_ or RealVector_ stores all values of
! the file in one vector. Read with an allocatable array of them
! stores one vector per valid record, so records may have different
! lengths.

PROGRAM main
USE BaseType, ONLY: IntVector_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: RealVector_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

TYPE(TxtFile_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(filename="./TxtFile_data_1.txt", status="OLD", &
                  action="READ")
CALL obj%OPEN()

! Test 1: all values into one IntVector_
BLOCK
  TYPE(IntVector_) :: ivec
  INTEGER(I4B) :: iostat

  CALL obj%READ(val=ivec, iostat=iostat, ignoreComment=math%yes, &
                ignoreBlank=math%yes)

  CALL OK(ivec%tsize .EQ. 8, "Read (IntVector_): size")
  CALL OK(ALL(ivec%val(1:ivec%tsize) .EQ. [1, 2, 3, 4, 5, 6, 7, 8]), &
          "Read (IntVector_): values")
END BLOCK

! Test 2: one IntVector_ per record
BLOCK
  TYPE(IntVector_), ALLOCATABLE :: ivecs(:)
  INTEGER(I4B) :: iostat

  CALL obj%READ(val=ivecs, iostat=iostat, ignoreComment=math%yes, &
                ignoreBlank=math%yes)

  CALL OK(SIZE(ivecs) .EQ. 3, "Read (IntVector_ array): 3 records")
  CALL OK(ALL(ivecs(1)%val(1:ivecs(1)%tsize) .EQ. [1, 2, 3]), &
          "Read (IntVector_ array): record 1")
  CALL OK(ALL(ivecs(3)%val(1:ivecs(3)%tsize) .EQ. [7, 8]), &
          "Read (IntVector_ array): record 3 has 2 values")
END BLOCK

CALL obj%DEALLOCATE()

CALL obj%Initiate(filename="./TxtFile_data_2.txt", status="OLD", &
                  action="READ")
CALL obj%OPEN()

! Test 3: all values into one RealVector_
BLOCK
  TYPE(RealVector_) :: rvec
  INTEGER(I4B) :: iostat

  CALL obj%READ(val=rvec, iostat=iostat)

  CALL OK(SIZE(rvec%val) .EQ. 4, "Read (RealVector_): size")
  CALL OK(ALL(ABS(rvec%val - [1.5_DFP, 2.5_DFP, 3.5_DFP, 4.5_DFP]) &
              .LT. 1.0E-10_DFP), "Read (RealVector_): values")
END BLOCK

! Test 4: one RealVector_ per record
BLOCK
  TYPE(RealVector_), ALLOCATABLE :: rvecs(:)
  INTEGER(I4B) :: iostat

  CALL obj%READ(val=rvecs, iostat=iostat)

  CALL OK(SIZE(rvecs) .EQ. 2, "Read (RealVector_ array): 2 records")
  CALL OK(ALL(ABS(rvecs(2)%val - [3.5_DFP, 4.5_DFP]) .LT. 1.0E-10_DFP), &
          "Read (RealVector_ array): record 2")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main

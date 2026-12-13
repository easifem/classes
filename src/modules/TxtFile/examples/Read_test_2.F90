!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read all values of a text file into a vector
!
! Read with an allocatable rank-1 argument reads every valid record
! from the start of the file. It splits each record at the separator
! and stores the values one after the other. The vector is
! reallocated to the total number of values (see GetTotalData).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

TYPE(TxtFile_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: integer vector, comment and blank lines skipped
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ivec(:)
  INTEGER(I4B) :: iostat

  CALL obj%Initiate(filename="./TxtFile_data_1.txt", status="OLD", &
                    action="READ")
  CALL obj%OPEN()

  CALL obj%READ(val=ivec, iostat=iostat, ignoreComment=math%yes, &
                ignoreBlank=math%yes)

  CALL OK(SIZE(ivec) .EQ. 8, "Read (INTEGER vector): size")
  CALL OK(ALL(ivec .EQ. [1, 2, 3, 4, 5, 6, 7, 8]), &
          "Read (INTEGER vector): values")

  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: real vector
BLOCK
  REAL(DFP), ALLOCATABLE :: rvec(:)
  INTEGER(I4B) :: iostat

  CALL obj%Initiate(filename="./TxtFile_data_2.txt", status="OLD", &
                    action="READ")
  CALL obj%OPEN()

  CALL obj%READ(val=rvec, iostat=iostat)

  CALL OK(SIZE(rvec) .EQ. 4, "Read (REAL vector): size")
  CALL OK(ALL(ABS(rvec - [1.5_DFP, 2.5_DFP, 3.5_DFP, 4.5_DFP]) &
              .LT. 1.0E-10_DFP), "Read (REAL vector): values")

  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: logical vector from a file written here
BLOCK
  CHARACTER(*), PARAMETER :: fname = "./Read_test_2_bool.txt"
  LOGICAL(LGT), ALLOCATABLE :: bvec(:)
  INTEGER(I4B) :: iostat, unitno

  OPEN (NEWUNIT=unitno, FILE=fname, STATUS="REPLACE", ACTION="WRITE")
  WRITE (unitno, "(A)") "true false"
  WRITE (unitno, "(A)") "T"
  CLOSE (unitno)

  CALL obj%Initiate(filename=fname, status="OLD", action="READ")
  CALL obj%OPEN()

  CALL obj%READ(val=bvec, iostat=iostat)

  CALL OK(SIZE(bvec) .EQ. 3, "Read (LOGICAL vector): size")
  CALL OK(bvec(1) .AND. (.NOT. bvec(2)) .AND. bvec(3), &
          "Read (LOGICAL vector): values")

  CALL obj%DEALLOCATE(delete=math%yes)
END BLOCK

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read a text file into a matrix
!
! Read with an allocatable rank-2 argument stores record i in row i.
! The matrix has one row per valid record and as many columns as
! the longest record (see GetTotalDataBounds). Missing values of a
! short record are zero.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

TYPE(TxtFile_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: integer matrix with a short last record
BLOCK
  INTEGER(I4B), ALLOCATABLE :: imat(:, :)
  INTEGER(I4B) :: iostat

  CALL obj%Initiate(filename="./TxtFile_data_1.txt", status="OLD", &
                    action="READ")
  CALL obj%OPEN()

  CALL obj%READ(val=imat, iostat=iostat, ignoreComment=math%yes, &
                ignoreBlank=math%yes)

  CALL OK(ALL(SHAPE(imat) .EQ. [3, 3]), "Read (INTEGER matrix): shape")
  CALL OK(ALL(imat(1, :) .EQ. [1, 2, 3]), "Read (INTEGER matrix): row 1")
  CALL OK(ALL(imat(2, :) .EQ. [4, 5, 6]), "Read (INTEGER matrix): row 2")
  CALL OK(ALL(imat(3, :) .EQ. [7, 8, 0]), &
          "Read (INTEGER matrix): row 3 is padded with zero")

  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: real matrix
BLOCK
  REAL(DFP), ALLOCATABLE :: rmat(:, :)
  INTEGER(I4B) :: iostat

  CALL obj%Initiate(filename="./TxtFile_data_2.txt", status="OLD", &
                    action="READ")
  CALL obj%OPEN()

  CALL obj%READ(val=rmat, iostat=iostat)

  CALL OK(ALL(SHAPE(rmat) .EQ. [2, 2]), "Read (REAL matrix): shape")
  CALL OK(ABS(rmat(1, 2) - 2.5_DFP) .LT. 1.0E-10_DFP, &
          "Read (REAL matrix): (1,2)")
  CALL OK(ABS(rmat(2, 1) - 3.5_DFP) .LT. 1.0E-10_DFP, &
          "Read (REAL matrix): (2,1)")

  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main

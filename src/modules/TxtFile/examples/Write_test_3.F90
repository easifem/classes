!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write a matrix to a TxtFile row by row or column by column
!
! Write with a rank-2 array and orient="ROW" (the default) writes row i
! of the matrix as line i. With orient="COL" it writes column j as
! line j, so the file holds the transpose. Read stores line i in row
! i, so Write and Read with default options give back the same matrix.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "./Write_test_3_out.txt"
TYPE(TxtFile_) :: obj
INTEGER(I4B) :: imat(2, 3)

CALL e%SetQuietMode(math%yes)

imat = RESHAPE([1, 2, 3, 4, 5, 6], [2, 3])

! Test 1: integer matrix, orient="ROW"
BLOCK
  INTEGER(I4B), ALLOCATABLE :: readback(:, :)

  CALL OpenToWrite(obj, fname)
  CALL obj%WRITE(val=imat, orient="ROW")
  CALL obj%DEALLOCATE()

  CALL OpenToRead(obj, fname)
  CALL obj%READ(val=readback)
  CALL obj%DEALLOCATE(delete=math%yes)

  CALL OK(ALL(SHAPE(readback) .EQ. [2, 3]), "Write (matrix, ROW): shape")
  CALL OK(ALL(readback .EQ. imat), "Write (matrix, ROW): values")
END BLOCK

! Test 2: integer matrix, orient="COL" writes the transpose
BLOCK
  INTEGER(I4B), ALLOCATABLE :: readback(:, :)

  CALL OpenToWrite(obj, fname)
  CALL obj%WRITE(val=imat, orient="COL")
  CALL obj%DEALLOCATE()

  CALL OpenToRead(obj, fname)
  CALL obj%READ(val=readback)
  CALL obj%DEALLOCATE(delete=math%yes)

  CALL OK(ALL(SHAPE(readback) .EQ. [3, 2]), "Write (matrix, COL): shape")
  CALL OK(ALL(readback .EQ. TRANSPOSE(imat)), &
          "Write (matrix, COL): values are the transpose")
END BLOCK

! Test 3: real matrix, orient="ROW"
BLOCK
  REAL(DFP) :: rmat(2, 2)
  REAL(DFP), ALLOCATABLE :: readback(:, :)

  rmat = RESHAPE([0.5_DFP, 1.5_DFP, 2.5_DFP, 3.5_DFP], [2, 2])

  CALL OpenToWrite(obj, fname)
  CALL obj%WRITE(val=rmat, orient="ROW")
  CALL obj%DEALLOCATE()

  CALL OpenToRead(obj, fname)
  CALL obj%READ(val=readback)
  CALL obj%DEALLOCATE(delete=math%yes)

  CALL OK(ALL(SHAPE(readback) .EQ. [2, 2]), &
          "Write (REAL matrix, ROW): shape")
  CALL OK(ALL(ABS(readback - rmat) .LT. 1.0E-10_DFP), &
          "Write (REAL matrix, ROW): values")
END BLOCK

! Test 4: integer matrix, default orient round-trips with Read
BLOCK
  INTEGER(I4B), ALLOCATABLE :: readback(:, :)
  LOGICAL :: isok

  CALL OpenToWrite(obj, fname)
  CALL obj%WRITE(val=imat)
  CALL obj%DEALLOCATE()

  CALL OpenToRead(obj, fname)
  CALL obj%READ(val=readback)
  CALL obj%DEALLOCATE(delete=math%yes)

  isok = ALL(SHAPE(readback) .EQ. [2, 3])
  CALL OK(isok, "Write (matrix, default): shape")
  IF (isok) isok = ALL(readback .EQ. imat)
  CALL OK(isok, "Write (matrix, default): values")
END BLOCK

CONTAINS

SUBROUTINE OpenToWrite(afile, filename)
  TYPE(TxtFile_), INTENT(INOUT) :: afile
  CHARACTER(*), INTENT(IN) :: filename
  CALL afile%Initiate(filename=filename, status="REPLACE", &
                      action="WRITE")
  CALL afile%OPEN()
END SUBROUTINE OpenToWrite

SUBROUTINE OpenToRead(afile, filename)
  TYPE(TxtFile_), INTENT(INOUT) :: afile
  CHARACTER(*), INTENT(IN) :: filename
  CALL afile%Initiate(filename=filename, status="OLD", action="READ")
  CALL afile%OPEN()
END SUBROUTINE OpenToRead

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write vectors to a TxtFile as a row or as a column
!
! Write with a rank-1 array writes all values on one line when
! orient="ROW". With orient="COL" (the default) it writes one value
! per line. An IntVector_ or RealVector_ is written like its values.
! An array of IntVector_ or RealVector_ writes one vector per line.
! The test reads the file back as a matrix to check the layout.

PROGRAM main
USE BaseType, ONLY: IntVector_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: RealVector_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE IntVector_ConstructorMethod, ONLY: ASSIGNMENT(=)
USE RealVector_AssignMethods, ONLY: ASSIGNMENT(=)
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "./Write_test_2_out.txt"
TYPE(TxtFile_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: integer vector as a row
BLOCK
  INTEGER(I4B), ALLOCATABLE :: imat(:, :)

  CALL OpenToWrite(obj, fname)
  CALL obj%WRITE(val=[1_I4B, 2_I4B, 3_I4B], orient="ROW")
  CALL obj%DEALLOCATE()

  CALL OpenToRead(obj, fname)
  CALL obj%READ(val=imat)
  CALL obj%DEALLOCATE(delete=math%yes)

  CALL OK(ALL(SHAPE(imat) .EQ. [1, 3]), "Write (vector, ROW): shape")
  CALL OK(ALL(imat(1, :) .EQ. [1, 2, 3]), "Write (vector, ROW): values")
END BLOCK

! Test 2: integer vector as a column (default)
BLOCK
  INTEGER(I4B), ALLOCATABLE :: imat(:, :)

  CALL OpenToWrite(obj, fname)
  CALL obj%WRITE(val=[1_I4B, 2_I4B, 3_I4B])
  CALL obj%DEALLOCATE()

  CALL OpenToRead(obj, fname)
  CALL obj%READ(val=imat)
  CALL obj%DEALLOCATE(delete=math%yes)

  CALL OK(ALL(SHAPE(imat) .EQ. [3, 1]), "Write (vector, COL): shape")
  CALL OK(ALL(imat(:, 1) .EQ. [1, 2, 3]), "Write (vector, COL): values")
END BLOCK

! Test 3: real vector as a row
BLOCK
  REAL(DFP), ALLOCATABLE :: rmat(:, :)

  CALL OpenToWrite(obj, fname)
  CALL obj%WRITE(val=[0.5_DFP, 1.5_DFP], orient="ROW")
  CALL obj%DEALLOCATE()

  CALL OpenToRead(obj, fname)
  CALL obj%READ(val=rmat)
  CALL obj%DEALLOCATE(delete=math%yes)

  CALL OK(ALL(SHAPE(rmat) .EQ. [1, 2]), "Write (REAL vector, ROW): shape")
  CALL OK(ALL(ABS(rmat(1, :) - [0.5_DFP, 1.5_DFP]) .LT. 1.0E-10_DFP), &
          "Write (REAL vector, ROW): values")
END BLOCK

! Test 4: IntVector_ as a row
BLOCK
  TYPE(IntVector_) :: ivec
  INTEGER(I4B), ALLOCATABLE :: imat(:, :)

  ivec = [4_I4B, 5_I4B]

  CALL OpenToWrite(obj, fname)
  CALL obj%WRITE(val=ivec, orient="ROW")
  CALL obj%DEALLOCATE()

  CALL OpenToRead(obj, fname)
  CALL obj%READ(val=imat)
  CALL obj%DEALLOCATE(delete=math%yes)

  CALL OK(ALL(SHAPE(imat) .EQ. [1, 2]), "Write (IntVector_, ROW): shape")
  CALL OK(ALL(imat(1, :) .EQ. [4, 5]), "Write (IntVector_, ROW): values")
END BLOCK

! Test 5: RealVector_ as a column (default)
BLOCK
  TYPE(RealVector_) :: rvec
  REAL(DFP), ALLOCATABLE :: rmat(:, :)

  rvec = [6.0_DFP, 7.0_DFP]

  CALL OpenToWrite(obj, fname)
  CALL obj%WRITE(val=rvec)
  CALL obj%DEALLOCATE()

  CALL OpenToRead(obj, fname)
  CALL obj%READ(val=rmat)
  CALL obj%DEALLOCATE(delete=math%yes)

  CALL OK(ALL(SHAPE(rmat) .EQ. [2, 1]), "Write (RealVector_, COL): shape")
  CALL OK(ALL(ABS(rmat(:, 1) - [6.0_DFP, 7.0_DFP]) .LT. 1.0E-10_DFP), &
          "Write (RealVector_, COL): values")
END BLOCK

! Test 6: an array of IntVector_ writes one vector per line
BLOCK
  TYPE(IntVector_) :: ivecs(2)
  TYPE(IntVector_), ALLOCATABLE :: readback(:)

  ivecs(1) = [1_I4B, 2_I4B, 3_I4B]
  ivecs(2) = [4_I4B]

  CALL OpenToWrite(obj, fname)
  CALL obj%WRITE(val=ivecs)
  CALL obj%DEALLOCATE()

  CALL OpenToRead(obj, fname)
  CALL obj%READ(val=readback)
  CALL obj%DEALLOCATE(delete=math%yes)

  CALL OK(SIZE(readback) .EQ. 2, "Write (IntVector_ array): 2 lines")
  CALL OK(ALL(readback(1)%val(1:readback(1)%tsize) .EQ. [1, 2, 3]), &
          "Write (IntVector_ array): line 1")
  CALL OK(ALL(readback(2)%val(1:readback(2)%tsize) .EQ. [4]), &
          "Write (IntVector_ array): line 2")
END BLOCK

! Test 7: an array of RealVector_ writes one vector per line
BLOCK
  TYPE(RealVector_) :: rvecs(2)
  TYPE(RealVector_), ALLOCATABLE :: readback(:)

  rvecs(1) = [1.0_DFP, 2.0_DFP]
  rvecs(2) = [3.0_DFP, 4.0_DFP]

  CALL OpenToWrite(obj, fname)
  CALL obj%WRITE(val=rvecs)
  CALL obj%DEALLOCATE()

  CALL OpenToRead(obj, fname)
  CALL obj%READ(val=readback)
  CALL obj%DEALLOCATE(delete=math%yes)

  CALL OK(SIZE(readback) .EQ. 2, "Write (RealVector_ array): 2 lines")
  CALL OK(ALL(ABS(readback(2)%val - [3.0_DFP, 4.0_DFP]) &
              .LT. 1.0E-10_DFP), "Write (RealVector_ array): line 2")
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

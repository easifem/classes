!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write integer and real scalars to a TxtFile
!
! Write with a scalar integer or real writes the value as one line.
! The test writes the values, closes the file, and reads them back
! with Read.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "./Write_test_1_out.txt"
TYPE(TxtFile_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: integer scalars, one per line
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ivec(:)
  INTEGER(I4B) :: iostat

  CALL OpenToWrite(obj, fname)
  CALL obj%WRITE(val=5_I4B, iostat=iostat)
  CALL OK(iostat .EQ. 0, "Write (INTEGER scalar): iostat is zero")
  CALL obj%WRITE(val=-7_I4B)
  CALL obj%DEALLOCATE()

  CALL OpenToRead(obj, fname)
  CALL obj%READ(val=ivec, iostat=iostat)
  CALL obj%DEALLOCATE(delete=math%yes)

  CALL OK(SIZE(ivec) .EQ. 2, "Write (INTEGER scalar): 2 values")
  CALL OK(ALL(ivec .EQ. [5, -7]), "Write (INTEGER scalar): values")
END BLOCK

! Test 2: real scalars, one per line
BLOCK
  REAL(DFP), ALLOCATABLE :: rvec(:)
  INTEGER(I4B) :: iostat

  CALL OpenToWrite(obj, fname)
  CALL obj%WRITE(val=2.5_DFP)
  CALL obj%WRITE(val=-0.125_DFP)
  CALL obj%DEALLOCATE()

  CALL OpenToRead(obj, fname)
  CALL obj%READ(val=rvec, iostat=iostat)
  CALL obj%DEALLOCATE(delete=math%yes)

  CALL OK(SIZE(rvec) .EQ. 2, "Write (REAL scalar): 2 values")
  CALL OK(ALL(ABS(rvec - [2.5_DFP, -0.125_DFP]) .LT. 1.0E-10_DFP), &
          "Write (REAL scalar): values")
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

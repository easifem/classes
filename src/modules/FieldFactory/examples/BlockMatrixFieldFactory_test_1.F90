!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: BlockMatrixFieldFactory returns the field type of an engine
!
! NATIVE_SERIAL gives BlockMatrixField_ and LIS_OMP gives
! BlockMatrixFieldLis_. The result is allocated but not initiated; the
! caller deallocates it, which also calls the finalizer of the type.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BlockMatrixField_Class, ONLY: BlockMatrixField_
USE BlockMatrixFieldLis_Class, ONLY: BlockMatrixFieldLis_
USE ExceptionHandler_Class, ONLY: e
USE FieldFactory, ONLY: BlockMatrixFieldFactory
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

CLASS(BlockMatrixField_), POINTER :: field
LOGICAL(LGT) :: isok

CALL e%SetQuietMode(math%yes)

! Test 1: NATIVE_SERIAL gives BlockMatrixField_
BLOCK
  field => BlockMatrixFieldFactory("NATIVE_SERIAL")
  isok = .FALSE.
  SELECT TYPE (field)
  TYPE IS (BlockMatrixField_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "NATIVE_SERIAL gives BlockMatrixField_")
  DEALLOCATE (field)
END BLOCK

! Test 2: LIS_OMP gives BlockMatrixFieldLis_
BLOCK
  field => BlockMatrixFieldFactory("LIS_OMP")
  isok = .FALSE.
  SELECT TYPE (field)
  TYPE IS (BlockMatrixFieldLis_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "LIS_OMP gives BlockMatrixFieldLis_")
  DEALLOCATE (field)
END BLOCK

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: BlockNodeFieldFactory returns the field type of each engine
!
! NATIVE_SERIAL gives BlockNodeField_ and LIS_OMP gives
! BlockNodeFieldLis_. The engine name is not case sensitive. The result is
! allocated but not initiated; the caller deallocates it.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BlockNodeField_Class, ONLY: BlockNodeField_
USE BlockNodeFieldLis_Class, ONLY: BlockNodeFieldLis_
USE ExceptionHandler_Class, ONLY: e
USE FieldFactory, ONLY: BlockNodeFieldFactory
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

CLASS(BlockNodeField_), POINTER :: field
LOGICAL(LGT) :: isok

CALL e%SetQuietMode(math%yes)

! Test 1: NATIVE_SERIAL gives BlockNodeField_
BLOCK
  field => BlockNodeFieldFactory("NATIVE_SERIAL")
  isok = ASSOCIATED(field)
  CALL OK(isok, "NATIVE_SERIAL: associated")
  isok = .FALSE.
  SELECT TYPE (field)
  TYPE IS (BlockNodeField_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "NATIVE_SERIAL gives BlockNodeField_")
  CALL OK(.NOT. field%IsInitiated(), "NATIVE_SERIAL: not initiated")
  DEALLOCATE (field)
END BLOCK

! Test 2: LIS_OMP gives BlockNodeFieldLis_
BLOCK
  field => BlockNodeFieldFactory("lis_omp")
  isok = .FALSE.
  SELECT TYPE (field)
  TYPE IS (BlockNodeFieldLis_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "lis_omp gives BlockNodeFieldLis_")
  DEALLOCATE (field)
END BLOCK

END PROGRAM main

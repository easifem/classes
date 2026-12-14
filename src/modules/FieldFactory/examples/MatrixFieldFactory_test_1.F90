!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: MatrixFieldFactory returns the matrix field type of an engine
!
! NATIVE_SERIAL gives MatrixField_ and LIS_OMP gives MatrixFieldLis_.
! The engine name is not case sensitive. The result is allocated but
! not initiated; the caller deallocates it.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FieldFactory, ONLY: MatrixFieldFactory
USE GlobalData, ONLY: LGT
USE MatrixField_Class, ONLY: MatrixField_
USE MatrixFieldLis_Class, ONLY: MatrixFieldLis_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CLASS(MatrixField_), POINTER :: field
LOGICAL(LGT) :: isok

CALL e%SetQuietMode(math%yes)

! Test 1: NATIVE_SERIAL gives MatrixField_
BLOCK
  field => MatrixFieldFactory("NATIVE_SERIAL")
  isok = .FALSE.
  SELECT TYPE (field)
  TYPE IS (MatrixField_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "NATIVE_SERIAL gives MatrixField_")
  CALL OK(.NOT. field%IsInitiated(), "NATIVE_SERIAL: not initiated")
  DEALLOCATE (field)
END BLOCK

! Test 2: LIS_OMP gives MatrixFieldLis_
BLOCK
  field => MatrixFieldFactory("LIS_OMP")
  isok = .FALSE.
  SELECT TYPE (field)
  TYPE IS (MatrixFieldLis_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "LIS_OMP gives MatrixFieldLis_")
  DEALLOCATE (field)
END BLOCK

! Test 3: the engine name is not case sensitive
BLOCK
  field => MatrixFieldFactory("native_serial")
  isok = .FALSE.
  SELECT TYPE (field)
  TYPE IS (MatrixField_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "native_serial gives MatrixField_")
  DEALLOCATE (field)
END BLOCK

END PROGRAM main

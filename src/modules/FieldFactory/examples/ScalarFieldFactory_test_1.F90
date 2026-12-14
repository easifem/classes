!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: ScalarFieldFactory returns the field type of each engine
!
! NATIVE_SERIAL gives ScalarField_ and LIS_OMP gives ScalarFieldLis_.
! The engine name is not case sensitive. The result is allocated but
! not initiated; the caller deallocates it.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FieldFactory, ONLY: ScalarFieldFactory
USE GlobalData, ONLY: LGT
USE ScalarField_Class, ONLY: ScalarField_
USE ScalarFieldLis_Class, ONLY: ScalarFieldLis_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CLASS(ScalarField_), POINTER :: field
LOGICAL(LGT) :: isok

CALL e%SetQuietMode(math%yes)

! Test 1: NATIVE_SERIAL gives ScalarField_
BLOCK
  field => ScalarFieldFactory("NATIVE_SERIAL")
  isok = .FALSE.
  SELECT TYPE (field)
  TYPE IS (ScalarField_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "NATIVE_SERIAL gives ScalarField_")
  CALL OK(.NOT. field%IsInitiated(), "NATIVE_SERIAL: not initiated")
  DEALLOCATE (field)
END BLOCK

! Test 2: LIS_OMP gives ScalarFieldLis_
BLOCK
  field => ScalarFieldFactory("LIS_OMP")
  isok = .FALSE.
  SELECT TYPE (field)
  TYPE IS (ScalarFieldLis_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "LIS_OMP gives ScalarFieldLis_")
  DEALLOCATE (field)
END BLOCK

! Test 3: the engine name is not case sensitive
BLOCK
  field => ScalarFieldFactory("lis_omp")
  isok = .FALSE.
  SELECT TYPE (field)
  TYPE IS (ScalarFieldLis_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "lis_omp gives ScalarFieldLis_")
  DEALLOCATE (field)
END BLOCK

END PROGRAM main

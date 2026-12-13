!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: AbstractMatrixFieldFactory returns the type of engine and name
!
! The pair engine:name selects the type:
!
!- NATIVE_SERIAL:MATRIX      gives MatrixField_
!- NATIVE_SERIAL:BLOCKMATRIX gives BlockMatrixField_
!- LIS_OMP:MATRIX            gives MatrixFieldLis_
!- LIS_OMP:BLOCKMATRIX       gives BlockMatrixFieldLis_
!
! Both names are not case sensitive. The result is allocated but not
! initiated; the caller deallocates it.

PROGRAM main
USE AbstractMatrixField_Class, ONLY: AbstractMatrixField_
USE BaseType, ONLY: math => TypeMathOpt
USE BlockMatrixField_Class, ONLY: BlockMatrixField_
USE BlockMatrixFieldLis_Class, ONLY: BlockMatrixFieldLis_
USE ExceptionHandler_Class, ONLY: e
USE FieldFactory, ONLY: AbstractMatrixFieldFactory
USE GlobalData, ONLY: LGT
USE MatrixField_Class, ONLY: MatrixField_
USE MatrixFieldLis_Class, ONLY: MatrixFieldLis_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CLASS(AbstractMatrixField_), POINTER :: field
LOGICAL(LGT) :: isok

CALL e%SetQuietMode(math%yes)

! Test 1: NATIVE_SERIAL:MATRIX gives MatrixField_
BLOCK
  field => AbstractMatrixFieldFactory(engine="NATIVE_SERIAL", &
                                      name="MATRIX")
  isok = .FALSE.
  SELECT TYPE (field)
  TYPE IS (MatrixField_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "NATIVE_SERIAL:MATRIX gives MatrixField_")
  DEALLOCATE (field)
END BLOCK

! Test 2: NATIVE_SERIAL:BLOCKMATRIX gives BlockMatrixField_
BLOCK
  field => AbstractMatrixFieldFactory(engine="NATIVE_SERIAL", &
                                      name="BLOCKMATRIX")
  isok = .FALSE.
  SELECT TYPE (field)
  TYPE IS (BlockMatrixField_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "NATIVE_SERIAL:BLOCKMATRIX gives BlockMatrixField_")
  DEALLOCATE (field)
END BLOCK

! Test 3: LIS_OMP:MATRIX gives MatrixFieldLis_
BLOCK
  field => AbstractMatrixFieldFactory(engine="LIS_OMP", name="MATRIX")
  isok = .FALSE.
  SELECT TYPE (field)
  TYPE IS (MatrixFieldLis_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "LIS_OMP:MATRIX gives MatrixFieldLis_")
  DEALLOCATE (field)
END BLOCK

! Test 4: LIS_OMP:BLOCKMATRIX gives BlockMatrixFieldLis_
BLOCK
  field => AbstractMatrixFieldFactory(engine="LIS_OMP", &
                                      name="BLOCKMATRIX")
  isok = .FALSE.
  SELECT TYPE (field)
  TYPE IS (BlockMatrixFieldLis_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "LIS_OMP:BLOCKMATRIX gives BlockMatrixFieldLis_")
  DEALLOCATE (field)
END BLOCK

! Test 5: the names are not case sensitive
BLOCK
  field => AbstractMatrixFieldFactory(engine="native_serial", &
                                      name="matrix")
  isok = .FALSE.
  SELECT TYPE (field)
  TYPE IS (MatrixField_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "native_serial:matrix gives MatrixField_")
  DEALLOCATE (field)
END BLOCK

END PROGRAM main

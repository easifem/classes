!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: NodeFieldFactory returns the node field type of a datatype
!
! With the engine NATIVE_SERIAL the datatype selects the type:
!
!- "SCALAR"    gives ScalarField_
!- "ST_SCALAR" gives STScalarField_
!- "VECTOR"    gives VectorField_
!- "ST_VECTOR" gives STVectorField_
!- "BLOCK"     gives BlockNodeField_
!
! The result is allocated but not initiated; the caller deallocates it.

PROGRAM main
USE AbstractNodeField_Class, ONLY: AbstractNodeField_
USE BaseType, ONLY: math => TypeMathOpt
USE BlockNodeField_Class, ONLY: BlockNodeField_
USE ExceptionHandler_Class, ONLY: e
USE FieldFactory, ONLY: NodeFieldFactory
USE GlobalData, ONLY: LGT
USE ScalarField_Class, ONLY: ScalarField_
USE STScalarField_Class, ONLY: STScalarField_
USE STVectorField_Class, ONLY: STVectorField_
USE Test_Method, ONLY: OK
USE VectorField_Class, ONLY: VectorField_
IMPLICIT NONE

CLASS(AbstractNodeField_), POINTER :: field
LOGICAL(LGT) :: isok

CALL e%SetQuietMode(math%yes)

! Test 1: SCALAR gives ScalarField_
BLOCK
  field => NodeFieldFactory(engine="NATIVE_SERIAL", datatype="SCALAR")
  isok = .FALSE.
  SELECT TYPE (field)
  TYPE IS (ScalarField_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "SCALAR gives ScalarField_")
  DEALLOCATE (field)
END BLOCK

! Test 2: ST_SCALAR gives STScalarField_
BLOCK
  field => NodeFieldFactory(engine="NATIVE_SERIAL", datatype="ST_SCALAR")
  isok = .FALSE.
  SELECT TYPE (field)
  TYPE IS (STScalarField_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "ST_SCALAR gives STScalarField_")
  DEALLOCATE (field)
END BLOCK

! Test 3: VECTOR gives VectorField_
BLOCK
  field => NodeFieldFactory(engine="NATIVE_SERIAL", datatype="VECTOR")
  isok = .FALSE.
  SELECT TYPE (field)
  TYPE IS (VectorField_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "VECTOR gives VectorField_")
  DEALLOCATE (field)
END BLOCK

! Test 4: ST_VECTOR gives STVectorField_
BLOCK
  field => NodeFieldFactory(engine="NATIVE_SERIAL", datatype="ST_VECTOR")
  isok = .FALSE.
  SELECT TYPE (field)
  TYPE IS (STVectorField_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "ST_VECTOR gives STVectorField_")
  DEALLOCATE (field)
END BLOCK

! Test 5: BLOCK gives BlockNodeField_
BLOCK
  field => NodeFieldFactory(engine="NATIVE_SERIAL", datatype="BLOCK")
  isok = .FALSE.
  SELECT TYPE (field)
  TYPE IS (BlockNodeField_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "BLOCK gives BlockNodeField_")
  CALL OK(.NOT. field%IsInitiated(), "BLOCK: not initiated")
  DEALLOCATE (field)
END BLOCK

END PROGRAM main

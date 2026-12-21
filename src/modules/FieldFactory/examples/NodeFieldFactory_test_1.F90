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
! The engine LIS_OMP gives the Lis type. The names are not case sensitive.
! The result is allocated but not initiated; the caller deallocates it.

PROGRAM main
USE AbstractNodeField_Class, ONLY: AbstractNodeField_
USE BaseType, ONLY: math => TypeMathOpt
USE BlockNodeField_Class, ONLY: BlockNodeField_
USE BlockNodeFieldLis_Class, ONLY: BlockNodeFieldLis_
USE ExceptionHandler_Class, ONLY: e
USE FieldFactory, ONLY: NodeFieldFactory
USE GlobalData, ONLY: LGT
USE ScalarField_Class, ONLY: ScalarField_
USE ScalarFieldLis_Class, ONLY: ScalarFieldLis_
USE STScalarField_Class, ONLY: STScalarField_
USE STScalarFieldLis_Class, ONLY: STScalarFieldLis_
USE STVectorField_Class, ONLY: STVectorField_
USE STVectorFieldLis_Class, ONLY: STVectorFieldLis_
USE Test_Method, ONLY: OK
USE VectorField_Class, ONLY: VectorField_
USE VectorFieldLis_Class, ONLY: VectorFieldLis_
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

! Test 6: SCALAR gives ScalarFieldLis_ with LIS_OMP
BLOCK
  field => NodeFieldFactory(engine="LIS_OMP", datatype="SCALAR")
  isok = .FALSE.
  SELECT TYPE (field)
  TYPE IS (ScalarFieldLis_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "LIS_OMP, SCALAR gives ScalarFieldLis_")
  DEALLOCATE (field)
END BLOCK

! Test 7: st_scalar gives STScalarFieldLis_ with lis_omp
BLOCK
  field => NodeFieldFactory(engine="lis_omp", datatype="st_scalar")
  isok = .FALSE.
  SELECT TYPE (field)
  TYPE IS (STScalarFieldLis_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "lis_omp, st_scalar gives STScalarFieldLis_")
  DEALLOCATE (field)
END BLOCK

! Test 8: VECTOR gives VectorFieldLis_ with LIS_OMP
BLOCK
  field => NodeFieldFactory(engine="LIS_OMP", datatype="VECTOR")
  isok = .FALSE.
  SELECT TYPE (field)
  TYPE IS (VectorFieldLis_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "LIS_OMP, VECTOR gives VectorFieldLis_")
  DEALLOCATE (field)
END BLOCK

! Test 9: st_vector gives STVectorFieldLis_ with lis_omp
BLOCK
  field => NodeFieldFactory(engine="lis_omp", datatype="st_vector")
  isok = .FALSE.
  SELECT TYPE (field)
  TYPE IS (STVectorFieldLis_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "lis_omp, st_vector gives STVectorFieldLis_")
  DEALLOCATE (field)
END BLOCK

! Test 10: BLOCK gives BlockNodeFieldLis_ with LIS_OMP
BLOCK
  field => NodeFieldFactory(engine="LIS_OMP", datatype="BLOCK")
  isok = .FALSE.
  SELECT TYPE (field)
  TYPE IS (BlockNodeFieldLis_)
    isok = .TRUE.
  END SELECT
  CALL OK(isok, "LIS_OMP, BLOCK gives BlockNodeFieldLis_")
  DEALLOCATE (field)
END BLOCK

END PROGRAM main

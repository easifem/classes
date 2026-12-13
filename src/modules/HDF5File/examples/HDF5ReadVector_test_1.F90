!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read real and integer vectors with HDF5ReadVector
!
! HDF5ReadVector reads group/fieldname and allocates the vector. If the
! dataset is missing and check is false, the vector is not changed.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE GlobalData, ONLY: DFP
  USE GlobalData, ONLY: I4B
  USE HDF5File_Class, ONLY: HDF5File_
  USE HDF5FileUtility, ONLY: HDF5ReadVector
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CHARACTER(*), PARAMETER :: filename = "HDF5ReadVector_test_1.h5"
  REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
  TYPE(HDF5File_) :: obj

  CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  CALL obj%Initiate(filename=filename, mode="NEW")
  CALL obj%OPEN()
  CALL obj%WRITE(dsetname="/data/x", vals=[1.0_DFP, 2.5_DFP, -3.0_DFP])
  CALL obj%WRITE(dsetname="/data/ids", vals=[4_I4B, 5_I4B, 6_I4B, 7_I4B])
  CALL obj%DEALLOCATE()

  CALL obj%Initiate(filename=filename, mode="READ")
  CALL obj%OPEN()

  ! Test 1: real vector
  BLOCK
    REAL(DFP), ALLOCATABLE :: x(:)
    CALL HDF5ReadVector(hdf5=obj, VALUE=x, group="/data", fieldname="x", &
                        check=math%yes)
    CALL OK(SIZE(x) .EQ. 3, "HDF5ReadVector: real size")
    CALL OK(ALL(ABS(x - [1.0_DFP, 2.5_DFP, -3.0_DFP]) .LT. tol), &
            "HDF5ReadVector: real values")
  END BLOCK

  ! Test 2: integer vector
  BLOCK
    INTEGER(I4B), ALLOCATABLE :: ids(:)
    CALL HDF5ReadVector(hdf5=obj, VALUE=ids, group="/data", &
                        fieldname="ids", check=math%yes)
    CALL OK(ALL(ids .EQ. [4, 5, 6, 7]), "HDF5ReadVector: integer")
  END BLOCK

  ! Test 3: missing dataset with check false keeps the vector
  BLOCK
    INTEGER(I4B), ALLOCATABLE :: ids(:)
    ids = [1, 2]
    CALL HDF5ReadVector(hdf5=obj, VALUE=ids, group="/data", &
                        fieldname="missing", check=math%no)
    CALL OK(ALL(ids .EQ. [1, 2]), "HDF5ReadVector: missing dataset")
  END BLOCK

  CALL obj%DEALLOCATE()
END PROGRAM main

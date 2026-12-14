!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read real and integer matrices with HDF5ReadMatrix
!
! HDF5ReadMatrix reads group/fieldname and allocates the matrix to the
! shape of the dataset.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE GlobalData, ONLY: DFP
  USE GlobalData, ONLY: I4B
  USE HDF5File_Class, ONLY: HDF5File_
  USE HDF5FileUtility, ONLY: HDF5ReadMatrix
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CHARACTER(*), PARAMETER :: filename = "HDF5ReadMatrix_test_1.h5"
  REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
  TYPE(HDF5File_) :: obj
  REAL(DFP) :: xij(3, 2)
  INTEGER(I4B) :: conn(4, 2)

  CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  xij = RESHAPE([0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.5_DFP, 0.0_DFP], &
                [3, 2])
  conn = RESHAPE([1, 2, 3, 4, 5, 6, 7, 8], [4, 2])

  CALL obj%Initiate(filename=filename, mode="NEW")
  CALL obj%OPEN()
  CALL obj%WRITE(dsetname="/mesh/xij", vals=xij)
  CALL obj%WRITE(dsetname="/mesh/conn", vals=conn)
  CALL obj%DEALLOCATE()

  CALL obj%Initiate(filename=filename, mode="READ")
  CALL obj%OPEN()

  ! Test 1: real matrix
  BLOCK
    REAL(DFP), ALLOCATABLE :: rval(:, :)
    CALL HDF5ReadMatrix(hdf5=obj, VALUE=rval, group="/mesh", &
                        fieldname="xij", check=math%yes)
    CALL OK(ALL(SHAPE(rval) .EQ. [3, 2]), "HDF5ReadMatrix: real shape")
    CALL OK(ALL(ABS(rval - xij) .LT. tol), "HDF5ReadMatrix: real values")
  END BLOCK

  ! Test 2: integer matrix
  BLOCK
    INTEGER(I4B), ALLOCATABLE :: ival(:, :)
    CALL HDF5ReadMatrix(hdf5=obj, VALUE=ival, group="/mesh", &
                        fieldname="conn", check=math%yes)
    CALL OK(ALL(SHAPE(ival) .EQ. [4, 2]), "HDF5ReadMatrix: integer shape")
    CALL OK(ALL(ival .EQ. conn), "HDF5ReadMatrix: integer values")
  END BLOCK

  CALL obj%DEALLOCATE()
END PROGRAM main

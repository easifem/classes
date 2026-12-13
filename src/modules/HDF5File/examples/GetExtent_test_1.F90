!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Size of the last dimension of a dataset
!
! GetExtent returns the size of the last (Fortran) dimension. It returns
! 1 for a scalar dataset and 0 for a missing dataset.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE GlobalData, ONLY: DFP
  USE GlobalData, ONLY: I4B
  USE HDF5File_Class, ONLY: HDF5File_
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CHARACTER(*), PARAMETER :: filename = "GetExtent_test_1.h5"
  TYPE(HDF5File_) :: obj
  REAL(DFP) :: vec(5), mat(3, 4)

  CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  vec = 1.0_DFP
  mat = 2.0_DFP
  CALL obj%Initiate(filename=filename, mode="NEW")
  CALL obj%OPEN()
  CALL obj%WRITE(dsetname="/vec", vals=vec)
  CALL obj%WRITE(dsetname="/mat", vals=mat)
  CALL obj%WRITE(dsetname="/scalar", vals=1.0_DFP)

  ! Test 1: rank-1 dataset written by Write
  BLOCK
    CALL OK(obj%GetExtent("/vec") .EQ. 5, "GetExtent: rank-1")
  END BLOCK

  ! Test 2: rank-2 dataset, last dimension
  BLOCK
    CALL OK(obj%GetExtent("/mat") .EQ. 4, "GetExtent: rank-2")
  END BLOCK

  ! Test 3: scalar dataset
  BLOCK
    CALL OK(obj%GetExtent("/scalar") .EQ. 1, "GetExtent: scalar")
  END BLOCK

  ! Test 4: missing dataset
  BLOCK
    CALL OK(obj%GetExtent("/missing") .EQ. 0, "GetExtent: missing")
  END BLOCK

  ! Test 5: extendable dataset grows with Append
  BLOCK
    INTEGER(I4B) :: n0, n1
    CALL obj%Append("/steps", [1.0_DFP, 2.0_DFP])
    n0 = obj%GetExtent("/steps")
    CALL obj%Append("/steps", [3.0_DFP, 4.0_DFP, 5.0_DFP])
    n1 = obj%GetExtent("/steps")
    CALL OK(n0 .EQ. 2 .AND. n1 .EQ. 5, "GetExtent: after Append")
  END BLOCK

  CALL obj%DEALLOCATE()
END PROGRAM main

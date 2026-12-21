!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Read a scalar of an unsupported type with HDF5ReadScalar
!
! HDF5ReadScalar does not read a COMPLEX value. In DEBUG mode, it raises an
! error and leaves the value unchanged.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
  USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE GlobalData, ONLY: DFP
  USE GlobalData, ONLY: I4B
  USE HDF5File_Class, ONLY: HDF5File_
  USE HDF5FileUtility, ONLY: HDF5ReadScalar
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CHARACTER(*), PARAMETER :: filename = "HDF5ReadScalar_test_2.h5"
  TYPE(HDF5File_) :: obj

  CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  CALL obj%Initiate(filename=filename, mode="NEW")
  CALL obj%OPEN()
  CALL obj%WRITE(dsetname="/mesh/xij", vals=2.0_DFP)
  CALL obj%WRITE(dsetname="/mesh/nsd", vals=3_I4B)
  CALL obj%DEALLOCATE()

  CALL obj%Initiate(filename=filename, mode="READ")
  CALL obj%OPEN()

  ! Test 1: a COMPLEX value raises an error and is not changed
  BLOCK
    COMPLEX(DFP) :: cval
    INTEGER(I4B) :: nerr
    cval = (1.0_DFP, 1.0_DFP)
    CALL e%SetStopOnError(math%no)
    nerr = e%GetCounter(EXCEPTION_ERROR)
    CALL HDF5ReadScalar(hdf5=obj, VALUE=cval, group="/mesh", &
                        fieldname="xij", check=math%yes)
    CALL OK(e%GetCounter(EXCEPTION_ERROR) .GT. nerr, &
            "HDF5ReadScalar: error for a complex value")
    CALL OK(cval .EQ. (1.0_DFP, 1.0_DFP), &
            "HDF5ReadScalar: complex value unchanged")
    CALL e%SetStopOnError(math%yes)
  END BLOCK

  ! Test 2: a supported type raises no error
  BLOCK
    INTEGER(I4B) :: nsd, nerr
    nsd = 0
    nerr = e%GetCounter(EXCEPTION_ERROR)
    CALL HDF5ReadScalar(hdf5=obj, VALUE=nsd, group="/mesh", &
                        fieldname="nsd", check=math%yes)
    CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, &
            "HDF5ReadScalar: no error for an integer value")
    CALL OK(nsd .EQ. 3, "HDF5ReadScalar: integer")
  END BLOCK

  CALL obj%DEALLOCATE()
END PROGRAM main

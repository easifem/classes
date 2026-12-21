!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read scalars with HDF5ReadScalar
!
! HDF5ReadScalar reads group/fieldname into an integer, a real, a
! logical or a String. If the dataset is missing and check is false, the
! value is not changed.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE GlobalData, ONLY: DFP
  USE GlobalData, ONLY: I4B
  USE GlobalData, ONLY: LGT
  USE HDF5File_Class, ONLY: HDF5File_
  USE HDF5FileUtility, ONLY: HDF5ReadScalar
  USE String_Class, ONLY: String
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CHARACTER(*), PARAMETER :: filename = "HDF5ReadScalar_test_1.h5"
  REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
  TYPE(HDF5File_) :: obj

  CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  CALL obj%Initiate(filename=filename, mode="NEW")
  CALL obj%OPEN()
  CALL obj%WRITE(dsetname="/mesh/nsd", vals=3_I4B)
  CALL obj%WRITE(dsetname="/mesh/tol", vals=0.25_DFP)
  CALL obj%WRITE(dsetname="/mesh/name", vals=String("unitSquare"))
  CALL obj%WRITE(dsetname="/mesh/isok", vals=math%yes)
  CALL obj%DEALLOCATE()

  CALL obj%Initiate(filename=filename, mode="READ")
  CALL obj%OPEN()

  ! Test 1: integer scalar
  BLOCK
    INTEGER(I4B) :: nsd
    nsd = 0
    CALL HDF5ReadScalar(hdf5=obj, VALUE=nsd, group="/mesh", &
                        fieldname="nsd", check=math%yes)
    CALL OK(nsd .EQ. 3, "HDF5ReadScalar: integer")
  END BLOCK

  ! Test 2: real scalar
  BLOCK
    REAL(DFP) :: rval
    rval = 0.0_DFP
    CALL HDF5ReadScalar(hdf5=obj, VALUE=rval, group="/mesh", &
                        fieldname="tol", check=math%yes)
    CALL OK(ABS(rval - 0.25_DFP) .LT. tol, "HDF5ReadScalar: real")
  END BLOCK

  ! Test 3: String scalar
  BLOCK
    TYPE(String) :: sval
    CALL HDF5ReadScalar(hdf5=obj, VALUE=sval, group="/mesh", &
                        fieldname="name", check=math%yes)
    CALL OK(sval%chars() .EQ. "unitSquare", "HDF5ReadScalar: String")
  END BLOCK

  ! Test 4: missing dataset with check false keeps the value
  BLOCK
    INTEGER(I4B) :: ival
    ival = 7
    CALL HDF5ReadScalar(hdf5=obj, VALUE=ival, group="/mesh", &
                        fieldname="missing", check=math%no)
    CALL OK(ival .EQ. 7, "HDF5ReadScalar: missing dataset")
  END BLOCK

  ! Test 5: logical scalar
  BLOCK
    LOGICAL(LGT) :: isok
    isok = .FALSE.
    CALL HDF5ReadScalar(hdf5=obj, VALUE=isok, group="/mesh", &
                        fieldname="isok", check=math%yes)
    CALL OK(isok, "HDF5ReadScalar: logical")
  END BLOCK

  CALL obj%DEALLOCATE()
END PROGRAM main

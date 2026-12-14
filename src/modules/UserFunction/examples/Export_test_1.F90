!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Export a constant scalar function to HDF5
!
! The program creates Export_test_1.h5 in the working directory.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: varopt => TypeFEVariableOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE HDF5File_Class, ONLY: HDF5File_
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

TYPE(UserFunction_) :: obj
TYPE(HDF5File_) :: hdf5file

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(name="load", returnType=varopt%scalar, &
                  argType=varopt%constant)
CALL obj%SetScalarConstantVal(20.0_DFP)

CALL hdf5file%Initiate(filename="./Export_test_1.h5", mode="NEW")
CALL hdf5file%OPEN()

! Test 1: Export writes the metadata datasets
BLOCK
  CALL obj%Export(hdf5file, "")
  CALL OK(hdf5file%PathExists("/name"), "Export: name")
  CALL OK(hdf5file%PathExists("/isExternalFunc"), "Export: isExternalFunc")
  CALL OK(hdf5file%PathExists("/returnType"), "Export: returnType")
  CALL OK(hdf5file%PathExists("/argType"), "Export: argType")
END BLOCK

! Test 2: Export writes only the dataset of the scalar rank
BLOCK
  CALL OK(hdf5file%PathExists("/scalarValue"), "Export: scalarValue")
  CALL OK(.NOT. hdf5file%PathExists("/vectorValue"), &
          "Export: no vectorValue")
  CALL OK(.NOT. hdf5file%PathExists("/matrixValue"), &
          "Export: no matrixValue")
END BLOCK

CALL hdf5file%DEALLOCATE()
CALL obj%DEALLOCATE()
END PROGRAM main

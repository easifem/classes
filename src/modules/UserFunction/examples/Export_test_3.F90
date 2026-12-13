!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Export a constant matrix function to HDF5
!
! The program creates Export_test_3.h5 in the working directory.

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

CALL obj%Initiate(name="stiffness", returnType=varopt%matrix, &
                  argType=varopt%constant, numReturns=4, &
                  returnShape=[2, 2])
CALL obj%SetMatrixConstantVal(RESHAPE([11.0_DFP, 21.0_DFP, 12.0_DFP, &
                                       22.0_DFP], [2, 2]))

CALL hdf5file%Initiate(filename="./Export_test_3.h5", mode="NEW")
CALL hdf5file%OPEN()

! Test 1: Export writes only the dataset of the matrix rank
BLOCK
  CALL obj%Export(hdf5file, "")
  CALL OK(hdf5file%PathExists("/name"), "Export: name")
  CALL OK(hdf5file%PathExists("/matrixValue"), "Export: matrixValue")
  CALL OK(.NOT. hdf5file%PathExists("/scalarValue"), &
          "Export: no scalarValue")
END BLOCK

CALL hdf5file%DEALLOCATE()
CALL obj%DEALLOCATE()
END PROGRAM main

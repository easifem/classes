!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Export a constant vector function to an HDF5 group
!
! The program creates Export_test_2.h5 in the working directory.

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

CALL obj%Initiate(name="velocity", returnType=varopt%vector, &
                  argType=varopt%constant, numReturns=3)
CALL obj%SetVectorConstantVal([20.0_DFP, 21.0_DFP, 22.0_DFP])

CALL hdf5file%Initiate(filename="./Export_test_2.h5", mode="NEW")
CALL hdf5file%OPEN()

! Test 1: Export writes the datasets under the given group
BLOCK
  CALL obj%Export(hdf5file, "/func")
  CALL OK(hdf5file%PathExists("/func/name"), "Export: name in group")
  CALL OK(hdf5file%PathExists("/func/returnType"), &
          "Export: returnType in group")
  CALL OK(hdf5file%PathExists("/func/argType"), "Export: argType in group")
END BLOCK

! Test 2: Export writes only the dataset of the vector rank
BLOCK
  CALL OK(hdf5file%PathExists("/func/vectorValue"), "Export: vectorValue")
  CALL OK(.NOT. hdf5file%PathExists("/func/scalarValue"), &
          "Export: no scalarValue")
END BLOCK

CALL hdf5file%DEALLOCATE()
CALL obj%DEALLOCATE()
END PROGRAM main

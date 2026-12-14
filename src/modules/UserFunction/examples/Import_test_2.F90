!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Export a constant vector function and import it back
!
! The program creates Import_test_2.h5 in the working directory.
! Import does not restore numReturns or the engine, so the target is
! initiated with matching metadata before the import.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: varopt => TypeFEVariableOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE HDF5File_Class, ONLY: HDF5File_
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./Import_test_2.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! write the file
BLOCK
  TYPE(UserFunction_) :: source
  TYPE(HDF5File_) :: hdf5file
  CALL source%Initiate(name="velocity", returnType=varopt%vector, &
                       argType=varopt%constant, numReturns=3)
  CALL source%SetVectorConstantVal([20.0_DFP, 21.0_DFP, 22.0_DFP])
  CALL hdf5file%Initiate(filename=filename, mode="NEW")
  CALL hdf5file%OPEN()
  CALL source%Export(hdf5file, "")
  CALL hdf5file%DEALLOCATE()
  CALL source%DEALLOCATE()
END BLOCK

! Test 1: Import restores the vector constant
BLOCK
  TYPE(UserFunction_) :: obj
  TYPE(HDF5File_) :: hdf5file
  REAL(DFP), ALLOCATABLE :: val(:)
  CALL obj%Initiate(name="other", returnType=varopt%vector, &
                    argType=varopt%constant, numReturns=3)
  CALL obj%SetVectorConstantVal([0.0_DFP, 0.0_DFP, 0.0_DFP])
  CALL hdf5file%Initiate(filename=filename, mode="READ")
  CALL hdf5file%OPEN()
  CALL obj%IMPORT(hdf5file, "")
  CALL hdf5file%DEALLOCATE()
  CALL OK(obj%GetName() .EQ. "velocity", "Import: name")
  CALL OK(obj%GetReturnType() .EQ. varopt%vector, "Import: returnType")
  CALL obj%Get(val=val)
  CALL OK(ALL(ABS(val - [20.0_DFP, 21.0_DFP, 22.0_DFP]) .LT. tol), &
          "Import: vector value")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main

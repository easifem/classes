!> author: Shion Shimizu
! date: 2026-12-18
! summary: Import into a new function restores a usable function
!
! The program creates Import_test_3.h5 in the working directory. It
! exports a scalar, a vector and a matrix constant function. Each one is
! imported into a new UserFunction_ that was never initiated. Import
! must restore isInit, numReturns, returnShape and the constant backend,
! so that Get returns the stored value.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: varopt => TypeFEVariableOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE HDF5File_Class, ONLY: HDF5File_
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./Import_test_3.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: vec(3) = [20.0_DFP, 21.0_DFP, 22.0_DFP]
REAL(DFP), PARAMETER :: mat(2, 3) = RESHAPE( &
                        [1.0_DFP, 2.0_DFP, 3.0_DFP, &
                         4.0_DFP, 5.0_DFP, 6.0_DFP], [2, 3])

TYPE(HDF5File_) :: hdf5file

CALL e%SetQuietMode(math%yes)

! write the file
BLOCK
  TYPE(UserFunction_) :: s, v, m
  CALL s%Initiate(name="E", returnType=varopt%scalar, &
                  argType=varopt%constant)
  CALL s%SetScalarConstantVal(2.5_DFP)
  CALL v%Initiate(name="velocity", returnType=varopt%vector, &
                  argType=varopt%constant, numReturns=3)
  CALL v%SetVectorConstantVal(vec)
  CALL m%Initiate(name="C", returnType=varopt%matrix, &
                  argType=varopt%constant, numReturns=6, &
                  returnShape=[2, 3])
  CALL m%SetMatrixConstantVal(mat)
  CALL hdf5file%Initiate(filename=filename, mode="NEW")
  CALL hdf5file%OPEN()
  CALL s%Export(hdf5file, "/s")
  CALL v%Export(hdf5file, "/v")
  CALL m%Export(hdf5file, "/m")
  CALL hdf5file%DEALLOCATE()
END BLOCK

CALL hdf5file%Initiate(filename=filename, mode="READ")
CALL hdf5file%OPEN()

! Test 1: scalar
BLOCK
  TYPE(UserFunction_) :: obj
  REAL(DFP) :: val
  CALL obj%IMPORT(hdf5file, "/s")
  CALL OK(obj%IsInitiated(), "scalar: isInit")
  CALL OK(obj%GetNumReturns() .EQ. 1, "scalar: numReturns")
  CALL obj%Get(val=val)
  CALL OK(ABS(val - 2.5_DFP) .LT. tol, "scalar: value")
END BLOCK

! Test 2: vector
BLOCK
  TYPE(UserFunction_) :: obj
  REAL(DFP), ALLOCATABLE :: val(:)
  CALL obj%IMPORT(hdf5file, "/v")
  CALL OK(obj%IsInitiated(), "vector: isInit")
  CALL OK(obj%GetNumReturns() .EQ. 3, "vector: numReturns")
  CALL obj%Get(val=val)
  CALL OK(SIZE(val) .EQ. 3, "vector: size")
  IF (SIZE(val) .EQ. 3) &
    CALL OK(ALL(ABS(val - vec) .LT. tol), "vector: value")
END BLOCK

! Test 3: matrix
BLOCK
  TYPE(UserFunction_) :: obj
  REAL(DFP), ALLOCATABLE :: val(:, :)
  CALL obj%IMPORT(hdf5file, "/m")
  CALL OK(obj%IsInitiated(), "matrix: isInit")
  CALL OK(obj%GetNumReturns() .EQ. 6, "matrix: numReturns")
  CALL OK(ALL(obj%GetReturnShape() .EQ. [2, 3]), "matrix: returnShape")
  CALL obj%Get(val=val)
  CALL OK(ALL(SHAPE(val) .EQ. [2, 3]), "matrix: shape")
  IF (ALL(SHAPE(val) .EQ. [2, 3])) &
    CALL OK(ALL(ABS(val - mat) .LT. tol), "matrix: value")
END BLOCK

CALL hdf5file%DEALLOCATE()
END PROGRAM main

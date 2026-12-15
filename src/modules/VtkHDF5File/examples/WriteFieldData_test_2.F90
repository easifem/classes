!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: The first call fixes the number of components of field data
!
! Step 1 writes the field data "e" with one component. In step 2, a call
! with two components raises an error in a debug build. It writes
! nothing, so step 2 refers to the data of step 1. Step 3 writes one
! component again. The test turns off stop-on-error, so the program goes
! on.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFileOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT8
USE HDF5File_Class, ONLY: HDF5File_
USE Test_Method, ONLY: OK
USE VtkHDF5File_Class, ONLY: VtkHDF5File_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "WriteFieldData_test_2.vtkhdf"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(VtkHDF5File_) :: obj
TYPE(HDF5File_) :: h5
REAL(DFP) :: points(3, 4)
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)

! one quadrangle
points = RESHAPE([0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, &
                  1.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP], &
                 [3, 4])

CALL obj%InitiateVTKHDF5(filename=filename, mode=TypeFileOpt%new, &
                         vtkType="UnstructuredGrid", &
                         isTransient=math%yes)
CALL obj%WriteUnstructuredGrid(points, [0, 1, 2, 3], [0, 4], [9_INT8])
CALL obj%BeginTimeStep(time=1.0_DFP)
CALL obj%WriteFieldData(NAME="e", vals=[1.0_DFP])
CALL obj%EndTimeStep()

! Test 1: another number of components raises one error
CALL obj%BeginTimeStep(time=2.0_DFP)
CALL e%SetStopOnError(math%no)
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%WriteFieldData(NAME="e", vals=[2.0_DFP, 3.0_DFP])
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
        "WriteFieldData: error for another number of components")
CALL e%SetStopOnError(math%yes)
CALL obj%EndTimeStep()

CALL obj%BeginTimeStep(time=3.0_DFP)
CALL obj%WriteFieldData(NAME="e", vals=[4.0_DFP])
CALL obj%EndTimeStep()
CALL obj%DEALLOCATE()

CALL h5%Initiate(filename=filename, mode="READ")
CALL h5%OPEN()

! Test 2: the dataset holds the data of steps 1 and 3
BLOCK
  REAL(DFP), ALLOCATABLE :: rvals2(:, :)
  CALL h5%ReadSlab("/VTKHDF/FieldData/e", 0, 2, rvals2)
  CALL OK(ALL(SHAPE(rvals2) .EQ. [1, 2]), "WriteFieldData: shape (1, 2)")
  CALL OK(MAXVAL(ABS(rvals2(1, :) - [1.0_DFP, 4.0_DFP])) .LT. tol, &
          "WriteFieldData: values of steps 1 and 3")
END BLOCK

! Test 3: the Steps group agrees with the dataset
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ivals(:), ivals2(:, :)
  CALL h5%ReadSlab("/VTKHDF/Steps/FieldDataOffsets/e", 0, 3, ivals)
  CALL OK(ALL(ivals .EQ. [0, 0, 1]), "WriteFieldData: offsets")
  CALL h5%ReadSlab("/VTKHDF/Steps/FieldDataSizes/e", 0, 3, ivals2)
  CALL OK(ALL(ivals2 .EQ. 1), &
          "WriteFieldData: sizes (1 component, 1 tuple)")
END BLOCK

CALL h5%DEALLOCATE()
END PROGRAM main

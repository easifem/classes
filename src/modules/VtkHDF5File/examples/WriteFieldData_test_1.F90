!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write field data in the steps of a transient file
!
! Field data are global values, not attached to points or cells. In a
! transient file with two steps, the field data "residual" with three
! components is written in each step. Each call appends one tuple, so
! /VTKHDF/FieldData/residual has the shape (3, 2), and the offsets in
! the Steps group are 0 and 1. The file is read back with HDF5File_.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFileOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT8
USE HDF5File_Class, ONLY: HDF5File_
USE Test_Method, ONLY: OK
USE VtkHDF5File_Class, ONLY: VtkHDF5File_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "WriteFieldData_test_1.vtkhdf"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(VtkHDF5File_) :: obj
TYPE(HDF5File_) :: h5
REAL(DFP) :: points(3, 4), r1(3), r2(3)

CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

! one quadrangle
points = RESHAPE([0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, &
                  1.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP], &
                 [3, 4])
r1 = [1.0_DFP, 0.5_DFP, 0.25_DFP]
r2 = [0.1_DFP, 0.05_DFP, 0.025_DFP]

CALL obj%InitiateVTKHDF5(filename=filename, mode=TypeFileOpt%new, &
                         vtkType="UnstructuredGrid", &
                         isTransient=math%yes)
CALL obj%WriteUnstructuredGrid(points, [0, 1, 2, 3], [0, 4], [9_INT8])
CALL obj%BeginTimeStep(time=1.0_DFP)
CALL obj%WriteFieldData(NAME="residual", vals=r1)
CALL obj%EndTimeStep()
CALL obj%BeginTimeStep(time=2.0_DFP)
CALL obj%WriteFieldData(NAME="residual", vals=r2)
CALL obj%EndTimeStep()
CALL obj%DEALLOCATE()

CALL h5%Initiate(filename=filename, mode="READ")
CALL h5%OPEN()

! Test 1: one tuple per step
BLOCK
  REAL(DFP), ALLOCATABLE :: rvals2(:, :)
  CALL h5%ReadSlab("/VTKHDF/FieldData/residual", 0, 2, rvals2)
  CALL OK(ALL(SHAPE(rvals2) .EQ. [3, 2]), "WriteFieldData: shape (3, 2)")
  CALL OK(MAXVAL(ABS(rvals2(:, 1) - r1)) .LT. tol, &
          "WriteFieldData: step 1")
  CALL OK(MAXVAL(ABS(rvals2(:, 2) - r2)) .LT. tol, &
          "WriteFieldData: step 2")
END BLOCK

! Test 2: offsets and sizes in the Steps group
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ivals(:), ivals2(:, :)
  CALL h5%ReadSlab("/VTKHDF/Steps/FieldDataOffsets/residual", 0, 2, &
                   ivals)
  CALL OK(ALL(ivals .EQ. [0, 1]), "WriteFieldData: offsets")
  CALL h5%ReadSlab("/VTKHDF/Steps/FieldDataSizes/residual", 0, 2, &
                   ivals2)
  CALL OK(ALL(ivals2(1, :) .EQ. 3) .AND. ALL(ivals2(2, :) .EQ. 1), &
          "WriteFieldData: sizes (3 components, 1 tuple)")
END BLOCK

CALL h5%DEALLOCATE()
END PROGRAM main

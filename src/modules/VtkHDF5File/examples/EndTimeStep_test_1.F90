!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Offsets written in the Steps group by EndTimeStep
!
! A transient file with three steps is written:
!
! - step 1: grid A (one quadrangle, 4 points), point data u
! - step 2: point data u and v (v is new), field data e (2 values)
! - step 3: grid B (four triangles, 5 points), point data u and v
!
! EndTimeStep appends the offsets of the grid and of the data arrays
! to the Steps group. The array v, first written in step 2, gets
! offset 0 in step 1. The field data e, not written in step 3, refers
! to its latest data. The Steps group is read back with HDF5File_.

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

CHARACTER(*), PARAMETER :: filename = "EndTimeStep_test_1.vtkhdf"
CHARACTER(*), PARAMETER :: steps = "/VTKHDF/Steps/"
TYPE(VtkHDF5File_) :: obj
TYPE(HDF5File_) :: h5
REAL(DFP) :: pointsA(3, 4), pointsB(3, 5)

CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

! grid A: one quadrangle; grid B: the same square with a center point
pointsA = RESHAPE([0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, &
                   1.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP], &
                  [3, 4])
pointsB(:, 1:4) = pointsA
pointsB(:, 5) = [0.5_DFP, 0.5_DFP, 0.0_DFP]

CALL obj%InitiateVTKHDF5(filename=filename, mode=TypeFileOpt%new, &
                         vtkType="UnstructuredGrid", &
                         isTransient=math%yes)
CALL obj%WriteUnstructuredGrid(pointsA, [0, 1, 2, 3], [0, 4], [9_INT8])

! step 1
CALL obj%BeginTimeStep(time=1.0_DFP)
CALL obj%WritePointData(NAME="u", VALUE=pointsA(1, :))
CALL obj%EndTimeStep()

! step 2
CALL obj%BeginTimeStep(time=2.0_DFP)
CALL obj%WritePointData(NAME="u", VALUE=pointsA(1, :))
CALL obj%WritePointData(NAME="v", VALUE=pointsA(2, :))
CALL obj%WriteFieldData(NAME="e", vals=[1.0_DFP, 2.0_DFP])
CALL obj%EndTimeStep()

! step 3
CALL obj%BeginTimeStep(time=3.0_DFP)
CALL obj%WriteUnstructuredGrid(pointsB, &
                               [0, 1, 4, 1, 2, 4, 2, 3, 4, 3, 0, 4], &
                               [0, 3, 6, 9, 12], &
                               [5_INT8, 5_INT8, 5_INT8, 5_INT8])
CALL obj%WritePointData(NAME="u", VALUE=pointsB(1, :))
CALL obj%WritePointData(NAME="v", VALUE=pointsB(2, :))
CALL obj%EndTimeStep()
CALL obj%DEALLOCATE()

CALL h5%Initiate(filename=filename, mode="READ")
CALL h5%OPEN()

! Test 1: number of steps
BLOCK
  INTEGER(I4B) :: nsteps
  CALL h5%ReadAttribute("/VTKHDF/Steps", "NSteps", nsteps)
  CALL OK(nsteps .EQ. 3, "EndTimeStep: NSteps")
END BLOCK

! Test 2: offsets of the grid in each step
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ivals(:), ivals2(:, :)
  CALL h5%ReadSlab(steps//"PartOffsets", 0, 3, ivals)
  CALL OK(ALL(ivals .EQ. [0, 0, 1]), "EndTimeStep: PartOffsets")
  CALL h5%ReadSlab(steps//"NumberOfParts", 0, 3, ivals)
  CALL OK(ALL(ivals .EQ. 1), "EndTimeStep: NumberOfParts")
  CALL h5%ReadSlab(steps//"PointOffsets", 0, 3, ivals)
  CALL OK(ALL(ivals .EQ. [0, 0, 4]), "EndTimeStep: PointOffsets")
  CALL h5%ReadSlab(steps//"CellOffsets", 0, 3, ivals2)
  CALL OK(ALL(SHAPE(ivals2) .EQ. [1, 3]), "EndTimeStep: CellOffsets shape")
  CALL OK(ALL(ivals2(1, :) .EQ. [0, 0, 1]), "EndTimeStep: CellOffsets")
  CALL h5%ReadSlab(steps//"ConnectivityIdOffsets", 0, 3, ivals2)
  CALL OK(ALL(ivals2(1, :) .EQ. [0, 0, 4]), &
          "EndTimeStep: ConnectivityIdOffsets")
END BLOCK

! Test 3: offsets of the point data
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ivals(:)
  CALL h5%ReadSlab(steps//"PointDataOffsets/u", 0, 3, ivals)
  CALL OK(ALL(ivals .EQ. [0, 4, 8]), "EndTimeStep: offsets of u")
  CALL h5%ReadSlab(steps//"PointDataOffsets/v", 0, 3, ivals)
  CALL OK(ALL(ivals .EQ. [0, 0, 4]), &
          "EndTimeStep: offsets of v, first written in step 2")
END BLOCK

! Test 4: offsets and sizes of the field data
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ivals(:), ivals2(:, :)
  CALL h5%ReadSlab(steps//"FieldDataOffsets/e", 0, 3, ivals)
  CALL OK(ALL(ivals .EQ. 0), "EndTimeStep: offsets of e")
  CALL h5%ReadSlab(steps//"FieldDataSizes/e", 0, 3, ivals2)
  CALL OK(ALL(SHAPE(ivals2) .EQ. [2, 3]), "EndTimeStep: sizes of e shape")
  CALL OK(ALL(ivals2(1, :) .EQ. 2) .AND. ALL(ivals2(2, :) .EQ. 1), &
          "EndTimeStep: sizes of e (2 components, 1 tuple)")
END BLOCK

CALL h5%DEALLOCATE()
END PROGRAM main

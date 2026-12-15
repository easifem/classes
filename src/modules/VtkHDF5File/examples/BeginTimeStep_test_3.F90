!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: A file closed inside an open step holds the completed steps
!
! A step which BeginTimeStep opens is in the file only after
! EndTimeStep. The test closes a file with DEALLOCATE while a step is
! open, then reads the file:
!
! - closed in step 1: the file has no steps, and the grid is readable
! - closed in step 2: the file has step 1, and Steps/Values has one entry

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFileOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT8
USE Test_Method, ONLY: OK
USE VtkHDF5File_Class, ONLY: VtkHDF5File_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: file1 = "BeginTimeStep_test_3a.vtkhdf", &
                           file2 = "BeginTimeStep_test_3b.vtkhdf"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(VtkHDF5File_) :: obj
REAL(DFP) :: points(3, 4)

CALL e%SetQuietMode(math%yes)

! one quadrangle
points = RESHAPE([0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, &
                  1.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP], &
                 [3, 4])

! Test 1: the file is closed in the first step
BLOCK
  REAL(DFP), ALLOCATABLE :: times(:), xij(:, :)
  INTEGER(I4B), ALLOCATABLE :: conn(:), offsets(:)
  INTEGER(INT8), ALLOCATABLE :: types(:)

  CALL obj%InitiateVTKHDF5(filename=file1, mode=TypeFileOpt%new, &
                           vtkType="UnstructuredGrid", &
                           isTransient=math%yes)
  CALL obj%WriteUnstructuredGrid(points, [0, 1, 2, 3], [0, 4], [9_INT8])
  CALL obj%BeginTimeStep(time=1.0_DFP)
  CALL obj%DEALLOCATE()

  CALL obj%InitiateVTKHDF5(filename=file1, mode=TypeFileOpt%READ, &
                           vtkType="UnstructuredGrid")
  CALL OK(obj%GetTotalSteps() .EQ. 0, "closed in step 1: no steps")
  CALL obj%GetTimeValues(times)
  CALL OK(SIZE(times) .EQ. 0, "closed in step 1: no time values")
  CALL obj%ReadMesh(xij, conn, offsets, types)
  CALL OK(ALL(SHAPE(xij) .EQ. [3, 4]), "closed in step 1: ReadMesh")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: the file is closed in the second step
BLOCK
  REAL(DFP), ALLOCATABLE :: times(:), vals(:, :)

  CALL obj%InitiateVTKHDF5(filename=file2, mode=TypeFileOpt%new, &
                           vtkType="UnstructuredGrid", &
                           isTransient=math%yes)
  CALL obj%WriteUnstructuredGrid(points, [0, 1, 2, 3], [0, 4], [9_INT8])
  CALL obj%BeginTimeStep(time=1.0_DFP)
  CALL obj%WritePointData(NAME="u", VALUE=points(1, :))
  CALL obj%EndTimeStep()
  CALL obj%BeginTimeStep(time=2.0_DFP)
  CALL obj%WritePointData(NAME="u", VALUE=2.0_DFP * points(1, :))
  CALL obj%DEALLOCATE()

  CALL obj%InitiateVTKHDF5(filename=file2, mode=TypeFileOpt%READ, &
                           vtkType="UnstructuredGrid", &
                           isTransient=math%yes)
  CALL OK(obj%GetTotalSteps() .EQ. 1, "closed in step 2: one step")
  CALL OK(obj%GetExtent("/VTKHDF/Steps/Values") .EQ. 1, &
          "closed in step 2: one entry in Steps/Values")
  CALL obj%GetTimeValues(times)
  CALL OK(ABS(times(1) - 1.0_DFP) .LT. tol, "closed in step 2: time")
  CALL obj%ReadPointData("u", vals, step=1)
  CALL OK(MAXVAL(ABS(vals(1, :) - points(1, :))) .LT. tol, &
          "closed in step 2: data of step 1")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main

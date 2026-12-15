!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: EndTimeStep detects data of an old grid
!
! A transient file with four steps is written:
!
! - step 1: grid A (one quadrangle, 4 points), point data u and v, cell
!   data c, field data e
! - step 2: grid A moved, only u is written. The sizes of v and c are
!   still correct, so there is no error.
! - step 3: grid B (four triangles, 5 points), only u is written. The
!   arrays v and c have the size of grid A. A debug build raises one
!   error for each of them. The field data e do not depend on the grid.
! - step 4: v and c are written for grid B, and there is no error.
!
! The test turns off stop-on-error, so the program goes on.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFileOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT8
USE Test_Method, ONLY: OK
USE VtkHDF5File_Class, ONLY: VtkHDF5File_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "EndTimeStep_test_2.vtkhdf"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(VtkHDF5File_) :: obj
REAL(DFP) :: pointsA(3, 4), pointsB(3, 5)
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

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

! Test 1: all arrays have the size of the grid
CALL obj%BeginTimeStep(time=1.0_DFP)
CALL obj%WritePointData(NAME="u", VALUE=pointsA(1, :))
CALL obj%WritePointData(NAME="v", VALUE=pointsA(2, :))
CALL obj%WriteCellData(NAME="c", vals=[1.0_DFP])
CALL obj%WriteFieldData(NAME="e", vals=[1.0_DFP, 2.0_DFP])
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%EndTimeStep()
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, &
        "EndTimeStep: no error in step 1")

! Test 2: a new grid of the same size, v and c are not written
CALL obj%BeginTimeStep(time=2.0_DFP)
CALL obj%WriteUnstructuredGrid(pointsA + 1.0_DFP, [0, 1, 2, 3], [0, 4], &
                               [9_INT8])
CALL obj%WritePointData(NAME="u", VALUE=pointsA(1, :))
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%EndTimeStep()
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, &
        "EndTimeStep: no error for a grid of the same size")

! Test 3: a grid of another size, v and c are not written
CALL obj%BeginTimeStep(time=3.0_DFP)
CALL obj%WriteUnstructuredGrid(pointsB, &
                               [0, 1, 4, 1, 2, 4, 2, 3, 4, 3, 0, 4], &
                               [0, 3, 6, 9, 12], &
                               [5_INT8, 5_INT8, 5_INT8, 5_INT8])
CALL obj%WritePointData(NAME="u", VALUE=pointsB(1, :))
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%EndTimeStep()
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 2, &
        "EndTimeStep: errors for v and c of the old grid")

! Test 4: v and c are written for the new grid
CALL obj%BeginTimeStep(time=4.0_DFP)
CALL obj%WritePointData(NAME="v", VALUE=pointsB(2, :))
CALL obj%WriteCellData(NAME="c", &
                       vals=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP])
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%EndTimeStep()
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, &
        "EndTimeStep: no error after v and c are written again")
CALL obj%DEALLOCATE()

CALL e%SetStopOnError(math%yes)

! Test 5: step 4 refers to the data of the new grid
BLOCK
  REAL(DFP), ALLOCATABLE :: vals(:, :)
  CALL obj%InitiateVTKHDF5(filename=filename, mode=TypeFileOpt%READ, &
                           vtkType="UnstructuredGrid", &
                           isTransient=math%yes)
  CALL obj%ReadPointData("v", vals, step=4)
  CALL OK(ALL(SHAPE(vals) .EQ. [1, 5]), "ReadPointData: shape in step 4")
  CALL OK(MAXVAL(ABS(vals(1, :) - pointsB(2, :))) .LT. tol, &
          "ReadPointData: values in step 4")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main

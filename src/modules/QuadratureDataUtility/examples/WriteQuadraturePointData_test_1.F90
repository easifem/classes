!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Write the quadrature points and their data as a point cloud
!
! There are three elements with 4, 0 and 2 points, so the grid has six
! vertex cells. The columns without a point hold a large number that must
! not be in the file. The test writes a tensor with six components and a
! scalar in two time steps, and reads the file again.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFileOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT8
USE QuadratureDataUtility, ONLY: WriteQuadraturePointData
USE QuadratureDataUtility, ONLY: WriteQuadraturePointGrid
USE Test_Method, ONLY: OK
USE VtkHDF5File_Class, ONLY: VtkHDF5File_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "WriteQuadraturePointData_test_1.vtkhdf"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP, unused = 1.0E+10_DFP
INTEGER(I4B), PARAMETER :: nips(3) = [4, 0, 2], tpoints = 6
! element and point number of each point of the grid
INTEGER(I4B), PARAMETER :: elem(tpoints) = [1, 1, 1, 1, 3, 3]
INTEGER(I4B), PARAMETER :: point(tpoints) = [1, 2, 3, 4, 1, 2]
TYPE(VtkHDF5File_) :: file
REAL(DFP) :: coord(3, 4, 3), stress(6, 4, 3), pressure(1, 4, 3)
REAL(DFP), ALLOCATABLE :: points(:, :), vals(:, :)
INTEGER(I4B), ALLOCATABLE :: connectivity(:), offsets(:)
INTEGER(INT8), ALLOCATABLE :: types(:)
INTEGER(I4B) :: step, ii
LOGICAL :: isok

CALL e%SetQuietMode(math%yes)

coord = unused
DO ii = 1, tpoints
  coord(:, point(ii), elem(ii)) = PointCoord(ii)
END DO

CALL file%InitiateVTKHDF5(filename=filename, mode=TypeFileOpt%new, &
                          vtkType="UnstructuredGrid", isTransient=math%yes)
CALL WriteQuadraturePointGrid(file=file, coord=coord, nips=nips)
DO step = 1, 2
  stress = unused
  pressure = unused
  DO ii = 1, tpoints
    stress(:, point(ii), elem(ii)) = Tensor(ii, step)
    pressure(1, point(ii), elem(ii)) = REAL(10 * ii + step, DFP)
  END DO
  CALL file%BeginTimeStep(time=REAL(step, DFP))
  CALL WriteQuadraturePointData(file=file, name="stress", val=stress, &
                                nips=nips)
  CALL WriteQuadraturePointData(file=file, name="pressure", val=pressure, &
                                nips=nips)
  CALL file%EndTimeStep()
END DO
CALL file%DEALLOCATE()

CALL file%InitiateVTKHDF5(filename=filename, mode=TypeFileOpt%READ, &
                          vtkType="UnstructuredGrid")

! Test 1: the grid
CALL file%ReadMesh(points=points, connectivity=connectivity, &
                   offsets=offsets, types=types)
isok = ALL(SHAPE(points) .EQ. [3, tpoints])
IF (isok) THEN
  DO ii = 1, tpoints
    isok = isok .AND. ALL(ABS(points(:, ii) - PointCoord(ii)) .LT. tol)
  END DO
END IF
CALL OK(isok, "points")
isok = SIZE(types) .EQ. tpoints .AND. SIZE(offsets) .EQ. tpoints + 1 &
       .AND. SIZE(connectivity) .EQ. tpoints
IF (isok) isok = ALL(types .EQ. 1_INT8) .AND. &
                 ALL(connectivity .EQ. [(ii, ii=0, tpoints - 1)]) .AND. &
                 ALL(offsets .EQ. [(ii, ii=0, tpoints)])
CALL OK(isok, "vertex cells")

! Test 2: the data of each step
CALL OK(file%GetTotalSteps() .EQ. 2, "number of steps")
DO step = 1, 2
  CALL file%ReadPointData(name="stress", vals=vals, step=step)
  isok = ALL(SHAPE(vals) .EQ. [6, tpoints])
  IF (isok) THEN
    DO ii = 1, tpoints
      isok = isok .AND. ALL(ABS(vals(:, ii) - Tensor(ii, step)) .LT. tol)
    END DO
  END IF
  CALL OK(isok, "stress")

  CALL file%ReadPointData(name="pressure", vals=vals, step=step)
  isok = ALL(SHAPE(vals) .EQ. [1, tpoints])
  IF (isok) isok = ALL(ABS(vals(1, :) - &
                           [(REAL(10 * ii + step, DFP), &
                             ii=1, tpoints)]) .LT. tol)
  CALL OK(isok, "pressure")
END DO

CALL file%DEALLOCATE()
DEALLOCATE (points, connectivity, offsets, types, vals)

CONTAINS

! Coordinates of point ii of the grid
PURE FUNCTION PointCoord(ii) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: ii
  REAL(DFP) :: ans(3)
  ans = [0.5_DFP * ii, 1.0_DFP + ii, -2.0_DFP * ii]
END FUNCTION PointCoord

! Tensor at point ii of the grid in a time step
PURE FUNCTION Tensor(ii, step) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: ii, step
  REAL(DFP) :: ans(6)
  INTEGER(I4B) :: jj
  ans = [(REAL(100 * step + 10 * ii + jj, DFP), jj=1, 6)]
END FUNCTION Tensor

END PROGRAM main

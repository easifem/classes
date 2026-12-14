!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write point data with one and with three components
!
! A transient file with frequency = 2 is written in three steps; steps
! 1 and 3 are written, step 2 is skipped. In each step a scalar p
! (rank-1 array, WritePointData1) and a vector x (rank-2 array of shape
! (3, nPoints), WritePointData2) are written. In the skipped step the
! calls write nothing. The data are read back with ReadPointData.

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

CHARACTER(*), PARAMETER :: filename = "WritePointData_test_1.vtkhdf"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B), PARAMETER :: nPoints = 4
TYPE(VtkHDF5File_) :: obj
REAL(DFP) :: points(3, nPoints), p0(nPoints)
INTEGER(I4B) :: istep

CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

! one quadrangle
points = RESHAPE([0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, &
                  1.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP], &
                 [3, nPoints])
p0 = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP]

! write: in step istep, p = istep * p0 and x = istep * points
CALL obj%InitiateVTKHDF5(filename=filename, mode=TypeFileOpt%new, &
                         vtkType="UnstructuredGrid", &
                         isTransient=math%yes, frequency=2)
CALL obj%WriteUnstructuredGrid(points, [0, 1, 2, 3], [0, 4], [9_INT8])
DO istep = 1, 3
  CALL obj%BeginTimeStep(time=REAL(istep, DFP))
  CALL obj%WritePointData(NAME="p", VALUE=istep * p0)
  CALL obj%WritePointData(NAME="x", VALUE=istep * points)
  CALL obj%EndTimeStep()
END DO
CALL obj%DEALLOCATE()

! Test 1: the skipped step adds no data to the datasets
BLOCK
  TYPE(HDF5File_) :: h5
  INTEGER(I4B), ALLOCATABLE :: dshape(:)
  CALL h5%Initiate(filename=filename, mode="READ")
  CALL h5%OPEN()
  CALL OK(h5%GetExtent("/VTKHDF/PointData/p") .EQ. 2 * nPoints, &
          "WritePointData1: two steps written")
  dshape = h5%GetDataShape("/VTKHDF/PointData/x")
  CALL OK(ALL(dshape .EQ. [3, 2 * nPoints]), &
          "WritePointData2: shape (3, 2 * nPoints)")
  CALL h5%DEALLOCATE()
END BLOCK

CALL obj%InitiateVTKHDF5(filename=filename, mode=TypeFileOpt%READ, &
                         vtkType="UnstructuredGrid")

! Test 2: rank-1 point data of the written steps (1 and 3)
BLOCK
  REAL(DFP), ALLOCATABLE :: vals(:, :)
  LOGICAL :: isok
  CALL obj%ReadPointData(NAME="p", vals=vals, step=1)
  isok = ALL(SHAPE(vals) .EQ. [1, nPoints])
  IF (isok) isok = MAXVAL(ABS(vals(1, :) - p0)) .LT. tol
  CALL OK(isok, "WritePointData1: step 1")
  CALL obj%ReadPointData(NAME="p", vals=vals, step=2)
  isok = ALL(SHAPE(vals) .EQ. [1, nPoints])
  IF (isok) isok = MAXVAL(ABS(vals(1, :) - 3.0_DFP * p0)) .LT. tol
  CALL OK(isok, "WritePointData1: step 3 (second step in the file)")
END BLOCK

! Test 3: rank-2 point data of the written steps (1 and 3)
BLOCK
  REAL(DFP), ALLOCATABLE :: vals(:, :)
  LOGICAL :: isok
  CALL obj%ReadPointData(NAME="x", vals=vals, step=1)
  isok = ALL(SHAPE(vals) .EQ. [3, nPoints])
  IF (isok) isok = MAXVAL(ABS(vals - points)) .LT. tol
  CALL OK(isok, "WritePointData2: step 1")
  CALL obj%ReadPointData(NAME="x", vals=vals, step=2)
  isok = ALL(SHAPE(vals) .EQ. [3, nPoints])
  IF (isok) isok = MAXVAL(ABS(vals - 3.0_DFP * points)) .LT. tol
  CALL OK(isok, "WritePointData2: step 3 (second step in the file)")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main

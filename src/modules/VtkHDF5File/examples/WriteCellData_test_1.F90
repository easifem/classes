!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write cell data with one and with two components
!
! A grid of two triangles is written in a file which is not transient.
! The cell data "id" (rank-1 array, WriteCellData1) and "grad" (rank-2
! array of shape (2, nCells), WriteCellData2) are written and read back
! with ReadCellData. A one component array is read with shape
! (1, nCells).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFileOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT8
USE Test_Method, ONLY: OK
USE VtkHDF5File_Class, ONLY: VtkHDF5File_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "WriteCellData_test_1.vtkhdf"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B), PARAMETER :: nCells = 2
TYPE(VtkHDF5File_) :: obj
REAL(DFP) :: points(3, 4), id0(nCells), grad0(2, nCells)

CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

! unit square cut in two triangles
points = RESHAPE([0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, &
                  1.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP], &
                 [3, 4])
id0 = [1.0_DFP, 2.0_DFP]
grad0 = RESHAPE([0.1_DFP, 0.2_DFP, -0.3_DFP, -0.4_DFP], [2, nCells])

CALL obj%InitiateVTKHDF5(filename=filename, mode=TypeFileOpt%new, &
                         vtkType="UnstructuredGrid")
CALL obj%WriteUnstructuredGrid(points, [0, 1, 2, 0, 2, 3], [0, 3, 6], &
                               [5_INT8, 5_INT8])
CALL obj%WriteCellData(NAME="id", vals=id0)
CALL obj%WriteCellData(NAME="grad", vals=grad0)
CALL obj%DEALLOCATE()

CALL obj%InitiateVTKHDF5(filename=filename, mode=TypeFileOpt%READ, &
                         vtkType="UnstructuredGrid")

! Test 1: rank-1 cell data
BLOCK
  REAL(DFP), ALLOCATABLE :: vals(:, :)
  LOGICAL :: isok
  CALL obj%ReadCellData(NAME="id", vals=vals)
  isok = ALL(SHAPE(vals) .EQ. [1, nCells])
  IF (isok) isok = MAXVAL(ABS(vals(1, :) - id0)) .LT. tol
  CALL OK(isok, "WriteCellData1: one component")
END BLOCK

! Test 2: rank-2 cell data
BLOCK
  REAL(DFP), ALLOCATABLE :: vals(:, :)
  LOGICAL :: isok
  CALL obj%ReadCellData(NAME="grad", vals=vals)
  isok = ALL(SHAPE(vals) .EQ. [2, nCells])
  IF (isok) isok = MAXVAL(ABS(vals - grad0)) .LT. tol
  CALL OK(isok, "WriteCellData2: two components")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main

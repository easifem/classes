!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Number of cells of the current grid
!
! GetTotalCells is zero before a grid is written. It is the number of
! cells of the latest grid written by WriteUnstructuredGrid: 1 for
! grid A (one quadrangle), then 2 for grid B (two triangles). Cell data
! written after grid B must have 2 values.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFileOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: INT8
USE Test_Method, ONLY: OK
USE VtkHDF5File_Class, ONLY: VtkHDF5File_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "GetTotalCells_test_1.vtkhdf"
TYPE(VtkHDF5File_) :: obj
REAL(DFP) :: points(3, 4)

CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

! unit square
points = RESHAPE([0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, &
                  1.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP], &
                 [3, 4])

CALL obj%InitiateVTKHDF5(filename=filename, mode=TypeFileOpt%new, &
                         vtkType="UnstructuredGrid")

! Test 1: no grid written
BLOCK
  CALL OK(obj%GetTotalCells() .EQ. 0, "GetTotalCells: no grid")
END BLOCK

! Test 2: grid A, one quadrangle
BLOCK
  CALL obj%WriteUnstructuredGrid(points, [0, 1, 2, 3], [0, 4], [9_INT8])
  CALL OK(obj%GetTotalCells() .EQ. 1, "GetTotalCells: grid A")
END BLOCK

! Test 3: grid B, two triangles
BLOCK
  REAL(DFP) :: cellVals(2)
  CALL obj%WriteUnstructuredGrid(points, [0, 1, 2, 0, 2, 3], [0, 3, 6], &
                                 [5_INT8, 5_INT8])
  CALL OK(obj%GetTotalCells() .EQ. 2, "GetTotalCells: grid B")
  cellVals = [1.0_DFP, 2.0_DFP]
  CALL obj%WriteCellData(NAME="id", vals=cellVals(1:obj%GetTotalCells()))
  CALL OK(obj%GetTotalCells() .EQ. 2, "GetTotalCells: after cell data")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main

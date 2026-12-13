!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Number of points of the current grid
!
! GetTotalPoints is zero before a grid is written. It is the number of
! points of the latest grid written by WriteUnstructuredGrid: 4 for
! grid A (one quadrangle), then 5 for grid B (four triangles around a
! center point), written in step 2 of a transient file.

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

CHARACTER(*), PARAMETER :: filename = "GetTotalPoints_test_1.vtkhdf"
TYPE(VtkHDF5File_) :: obj
REAL(DFP) :: pointsA(3, 4), pointsB(3, 5)

CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

! grid A: one quadrangle
pointsA = RESHAPE([0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, &
                   1.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP], &
                  [3, 4])
! grid B: the same square with a center point
pointsB(:, 1:4) = pointsA
pointsB(:, 5) = [0.5_DFP, 0.5_DFP, 0.0_DFP]

CALL obj%InitiateVTKHDF5(filename=filename, mode=TypeFileOpt%new, &
                         vtkType="UnstructuredGrid", &
                         isTransient=math%yes)

! Test 1: no grid written
BLOCK
  CALL OK(obj%GetTotalPoints() .EQ. 0, "GetTotalPoints: no grid")
END BLOCK

! Test 2: grid A
BLOCK
  CALL obj%WriteUnstructuredGrid(pointsA, [0, 1, 2, 3], [0, 4], [9_INT8])
  CALL OK(obj%GetTotalPoints() .EQ. 4, "GetTotalPoints: grid A")
  CALL obj%BeginTimeStep(time=1.0_DFP)
  CALL obj%EndTimeStep()
END BLOCK

! Test 3: grid B written in step 2
BLOCK
  CALL obj%BeginTimeStep(time=2.0_DFP)
  CALL obj%WriteUnstructuredGrid(pointsB, &
                                 [0, 1, 4, 1, 2, 4, 2, 3, 4, 3, 0, 4], &
                                 [0, 3, 6, 9, 12], &
                                 [5_INT8, 5_INT8, 5_INT8, 5_INT8])
  CALL OK(obj%GetTotalPoints() .EQ. 5, "GetTotalPoints: grid B")
  CALL obj%EndTimeStep()
  CALL OK(obj%GetTotalPoints() .EQ. 5, &
          "GetTotalPoints: grid B after EndTimeStep")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main

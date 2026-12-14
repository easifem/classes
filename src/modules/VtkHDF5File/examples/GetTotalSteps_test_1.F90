!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Number of steps written in a file
!
! A file which is not transient has no Steps group: GetTotalSteps
! returns 0. A transient file with frequency = 2 gets five calls of
! BeginTimeStep and EndTimeStep; steps 1, 3 and 5 are written, so
! GetTotalSteps returns 3. While the file is written, the number grows
! only after EndTimeStep of a step which is not skipped.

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

CHARACTER(*), PARAMETER :: file1 = "GetTotalSteps_test_1a.vtkhdf", &
                           file2 = "GetTotalSteps_test_1b.vtkhdf"
TYPE(VtkHDF5File_) :: obj
REAL(DFP) :: points(3, 4)

CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

! one quadrangle
points = RESHAPE([0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, &
                  1.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP], &
                 [3, 4])

! Test 1: file which is not transient
BLOCK
  CALL obj%InitiateVTKHDF5(filename=file1, mode=TypeFileOpt%new, &
                           vtkType="UnstructuredGrid")
  CALL obj%WriteUnstructuredGrid(points, [0, 1, 2, 3], [0, 4], [9_INT8])
  CALL OK(obj%GetTotalSteps() .EQ. 0, "GetTotalSteps: not transient")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: transient file, frequency = 2, while writing
BLOCK
  INTEGER(I4B) :: istep, nsteps(5)
  INTEGER(I4B), PARAMETER :: expected(5) = [1, 1, 2, 2, 3]
  CALL obj%InitiateVTKHDF5(filename=file2, mode=TypeFileOpt%new, &
                           vtkType="UnstructuredGrid", &
                           isTransient=math%yes, frequency=2)
  CALL obj%WriteUnstructuredGrid(points, [0, 1, 2, 3], [0, 4], [9_INT8])
  CALL OK(obj%GetTotalSteps() .EQ. 0, "GetTotalSteps: before steps")
  DO istep = 1, 5
    CALL obj%BeginTimeStep(time=REAL(istep, DFP))
    CALL obj%EndTimeStep()
    nsteps(istep) = obj%GetTotalSteps()
  END DO
  CALL obj%DEALLOCATE()
  CALL OK(ALL(nsteps .EQ. expected), "GetTotalSteps: while writing")
END BLOCK

! Test 3: transient file opened with mode READ
BLOCK
  CALL obj%InitiateVTKHDF5(filename=file2, mode=TypeFileOpt%READ, &
                           vtkType="UnstructuredGrid")
  CALL OK(obj%GetTotalSteps() .EQ. 3, "GetTotalSteps: READ")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main

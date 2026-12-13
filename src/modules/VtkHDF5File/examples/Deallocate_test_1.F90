!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate closes the file and resets the state
!
! A transient file with one grid (one quadrangle) and one step is
! written. Deallocate closes the file: the object is not initiated,
! the grid sizes are zero, and IsOutputStep is false. The same object
! can then open the file again. Deallocate with Delete = .TRUE.
! removes the file from the disk.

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

CHARACTER(*), PARAMETER :: filename = "Deallocate_test_1.vtkhdf"
TYPE(VtkHDF5File_) :: obj
REAL(DFP) :: points(3, 4)

CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

! one quadrangle
points = RESHAPE([0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, &
                  1.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP], &
                 [3, 4])

! Test 1: Deallocate resets the state of a written file
BLOCK
  CALL obj%InitiateVTKHDF5(filename=filename, mode=TypeFileOpt%new, &
                           vtkType="UnstructuredGrid", &
                           isTransient=math%yes)
  CALL obj%WriteUnstructuredGrid(points, [0, 1, 2, 3], [0, 4], [9_INT8])
  CALL obj%BeginTimeStep(time=1.0_DFP)
  CALL OK(obj%IsOutputStep(), "before Deallocate: IsOutputStep")
  CALL obj%EndTimeStep()
  CALL obj%DEALLOCATE()

  CALL OK(.NOT. obj%IsInitiated(), "Deallocate: not initiated")
  CALL OK(obj%GetTotalPoints() .EQ. 0, "Deallocate: GetTotalPoints = 0")
  CALL OK(obj%GetTotalCells() .EQ. 0, "Deallocate: GetTotalCells = 0")
  CALL OK(.NOT. obj%IsOutputStep(), "Deallocate: IsOutputStep false")
END BLOCK

! Test 2: the object can be used again after Deallocate
BLOCK
  CALL obj%InitiateVTKHDF5(filename=filename, mode=TypeFileOpt%READ, &
                           vtkType="UnstructuredGrid")
  CALL OK(obj%IsInitiated(), "after Deallocate: initiated again")
  CALL OK(obj%GetTotalSteps() .EQ. 1, "after Deallocate: one step")
  CALL OK(obj%GetTotalPoints() .EQ. 0, &
          "READ: GetTotalPoints is 0 (no grid written)")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: Deallocate with Delete removes the file
BLOCK
  LOGICAL :: isok
  CALL obj%InitiateVTKHDF5(filename=filename, mode=TypeFileOpt%new, &
                           vtkType="UnstructuredGrid")
  CALL obj%WriteUnstructuredGrid(points, [0, 1, 2, 3], [0, 4], [9_INT8])
  CALL obj%DEALLOCATE(Delete=math%yes)
  INQUIRE (FILE=filename, EXIST=isok)
  CALL OK(.NOT. isok, "Deallocate(Delete): file is removed")
  CALL OK(.NOT. obj%IsInitiated(), "Deallocate(Delete): not initiated")
END BLOCK

END PROGRAM main

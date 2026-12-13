!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: When data should be written
!
! IsOutputStep is false for an object which is not initiated and for a
! file opened with mode READ. In a file which is not transient, it is
! true after InitiateVTKHDF5 with mode NEW. In a transient file with
! frequency = 3, it is true only between BeginTimeStep and EndTimeStep
! of steps 1 and 4 (steps 2 and 3 are skipped).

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

CHARACTER(*), PARAMETER :: file1 = "IsOutputStep_test_1a.vtkhdf", &
                           file2 = "IsOutputStep_test_1b.vtkhdf"
TYPE(VtkHDF5File_) :: obj
REAL(DFP) :: points(3, 4)

CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

! one quadrangle
points = RESHAPE([0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, &
                  1.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP], &
                 [3, 4])

! Test 1: object which is not initiated
BLOCK
  CALL OK(.NOT. obj%IsOutputStep(), "IsOutputStep: not initiated")
END BLOCK

! Test 2: file which is not transient, then mode READ
BLOCK
  CALL obj%InitiateVTKHDF5(filename=file1, mode=TypeFileOpt%new, &
                           vtkType="UnstructuredGrid")
  CALL OK(obj%IsOutputStep(), "IsOutputStep: NEW, not transient")
  CALL obj%WriteUnstructuredGrid(points, [0, 1, 2, 3], [0, 4], [9_INT8])
  CALL OK(obj%IsOutputStep(), "IsOutputStep: after the grid")
  CALL obj%DEALLOCATE()

  CALL obj%InitiateVTKHDF5(filename=file1, mode=TypeFileOpt%READ, &
                           vtkType="UnstructuredGrid")
  CALL OK(.NOT. obj%IsOutputStep(), "IsOutputStep: READ")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: transient file, frequency = 3
BLOCK
  LOGICAL :: inStep(4), afterStep(4)
  LOGICAL, PARAMETER :: expected(4) = [.TRUE., .FALSE., .FALSE., .TRUE.]
  INTEGER(I4B) :: istep

  CALL obj%InitiateVTKHDF5(filename=file2, mode=TypeFileOpt%new, &
                           vtkType="UnstructuredGrid", &
                           isTransient=math%yes, frequency=3)
  CALL obj%WriteUnstructuredGrid(points, [0, 1, 2, 3], [0, 4], [9_INT8])
  CALL OK(.NOT. obj%IsOutputStep(), "IsOutputStep: before first step")

  DO istep = 1, 4
    CALL obj%BeginTimeStep(time=REAL(istep, DFP))
    inStep(istep) = obj%IsOutputStep()
    CALL obj%EndTimeStep()
    afterStep(istep) = obj%IsOutputStep()
  END DO
  CALL obj%DEALLOCATE()

  CALL OK(ALL(inStep .EQV. expected), &
          "IsOutputStep: steps 1 and 4 are written")
  CALL OK(.NOT. ANY(afterStep), "IsOutputStep: after EndTimeStep")
END BLOCK

END PROGRAM main

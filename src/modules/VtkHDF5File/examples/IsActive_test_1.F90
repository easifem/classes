!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: IsActive is false unless output is requested
!
! IsActive returns the isRequested flag, which is set only by
! ImportFromToml. A new object is not active, and InitiateVTKHDF5 and
! Deallocate do not change the flag.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFileOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE Test_Method, ONLY: OK
USE VtkHDF5File_Class, ONLY: VtkHDF5File_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "IsActive_test_1.vtkhdf"
TYPE(VtkHDF5File_) :: obj

CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

! Test 1: a new object is not active
BLOCK
  CALL OK(.NOT. obj%IsActive(), "IsActive: new object")
END BLOCK

! Test 2: InitiateVTKHDF5 does not request output
BLOCK
  CALL obj%InitiateVTKHDF5(filename=filename, mode=TypeFileOpt%new, &
                           vtkType="UnstructuredGrid")
  CALL OK(.NOT. obj%IsActive(), "IsActive: after InitiateVTKHDF5")
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%IsActive(), "IsActive: after Deallocate")
END BLOCK

END PROGRAM main

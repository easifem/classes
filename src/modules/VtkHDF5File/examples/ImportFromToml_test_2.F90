!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: InitiateVTKHDF5 uses the options of ImportFromToml
!
! The table [kernel.vtkhdf] sets the file name, isTransient = true,
! frequency = 2 and zlib = -1. InitiateVTKHDF5 without these arguments
! uses the imported values: of three time steps, steps 1 and 3 are
! written. The options remain after Deallocate, so the file is opened
! again for reading without a file name. An argument of InitiateVTKHDF5
! replaces the imported value.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFileOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT8
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_load
USE tomlf, ONLY: toml_table
USE VtkHDF5File_Class, ONLY: VtkHDF5File_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlName = "ImportFromToml_test_2.toml", &
                           filename = "ImportFromToml_test_2.vtkhdf", &
                           filename2 = "ImportFromToml_test_2b.vtkhdf", &
                           vtkType = "UnstructuredGrid"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(VtkHDF5File_) :: obj
TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_table), POINTER :: node
REAL(DFP) :: points(3, 4)

CALL e%SetQuietMode(math%yes)

! one quadrangle
points = RESHAPE([0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, &
                  1.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP], &
                 [3, 4])

CALL toml_load(table, tomlName)
node => NULL()
CALL toml_get(table, "kernel", node)
CALL obj%ImportFromToml(node)

! Test 1: write a file with the imported options
BLOCK
  INTEGER(I4B) :: ii
  LOGICAL :: isok, isOutput(3)

  CALL OK(obj%IsActive(), "ImportFromToml: active")
  CALL OK(.NOT. obj%IsInitiated(), "ImportFromToml: file is not opened")

  CALL obj%InitiateVTKHDF5(mode=TypeFileOpt%new, vtkType=vtkType)
  INQUIRE (FILE=filename, EXIST=isok)
  CALL OK(isok, "InitiateVTKHDF5: imported filename")
  CALL OK(.NOT. obj%IsCompressed(), "InitiateVTKHDF5: imported zlib = -1")

  CALL obj%WriteUnstructuredGrid(points, [0, 1, 2, 3], [0, 4], [9_INT8])
  DO ii = 1, 3
    CALL obj%BeginTimeStep(time=REAL(ii, DFP))
    isOutput(ii) = obj%IsOutputStep()
    CALL obj%EndTimeStep()
  END DO
  CALL OK(isOutput(1) .AND. (.NOT. isOutput(2)) .AND. isOutput(3), &
          "InitiateVTKHDF5: imported frequency = 2")
  CALL obj%DEALLOCATE()
  CALL OK(obj%IsActive(), "Deallocate: still active")
END BLOCK

! Test 2: Deallocate keeps the options, read the file back
BLOCK
  REAL(DFP), ALLOCATABLE :: times(:)
  CALL obj%InitiateVTKHDF5(mode=TypeFileOpt%READ, vtkType=vtkType)
  CALL obj%GetTimeValues(times)
  CALL OK(SIZE(times) .EQ. 2, &
          "InitiateVTKHDF5: imported isTransient, two steps")
  CALL OK(MAXVAL(ABS(times - [1.0_DFP, 3.0_DFP])) .LT. tol, &
          "InitiateVTKHDF5: times of steps 1 and 3")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: the arguments replace the imported options
BLOCK
  LOGICAL :: isok
  CALL obj%InitiateVTKHDF5(filename=filename2, mode=TypeFileOpt%new, &
                           vtkType=vtkType, zlibOpt=5, &
                           isTransient=math%no)
  INQUIRE (FILE=filename2, EXIST=isok)
  CALL OK(isok, "InitiateVTKHDF5: argument filename")
  CALL OK(obj%IsCompressed(), "InitiateVTKHDF5: argument zlibOpt")
  ! outside a step, true only for a file which is not transient
  CALL OK(obj%IsOutputStep(), "InitiateVTKHDF5: argument isTransient")
  CALL obj%DEALLOCATE(Delete=math%yes)
END BLOCK

! Test 4: isActive = false
BLOCK
  node => NULL()
  CALL toml_get(table, "inactive", node)
  CALL obj%ImportFromToml(node)
  CALL OK(.NOT. obj%IsActive(), "ImportFromToml: isActive = false")
END BLOCK

! Test 5: an empty subtable requests output with the default options
BLOCK
  node => NULL()
  CALL toml_get(table, "default", node)
  CALL obj%ImportFromToml(node)
  CALL OK(obj%IsActive(), "ImportFromToml: empty subtable is active")

  CALL obj%InitiateVTKHDF5(filename=filename2, mode=TypeFileOpt%new, &
                           vtkType=vtkType)
  CALL OK(obj%IsCompressed(), "InitiateVTKHDF5: default compression")
  CALL OK(.NOT. obj%IsOutputStep(), "InitiateVTKHDF5: transient")
  CALL obj%DEALLOCATE(Delete=math%yes)
END BLOCK

! Test 6: no subtable vtkhdf, the earlier options are removed
BLOCK
  node => NULL()
  CALL toml_get(table, "none", node)
  CALL obj%ImportFromToml(node)
  CALL OK(.NOT. obj%IsActive(), "ImportFromToml: no subtable")

  CALL obj%InitiateVTKHDF5(filename=filename2, mode=TypeFileOpt%new, &
                           vtkType=vtkType)
  CALL OK(obj%IsOutputStep(), "InitiateVTKHDF5: not transient")
  CALL obj%DEALLOCATE(Delete=math%yes)
END BLOCK

node => NULL()
DEALLOCATE (table)
END PROGRAM main

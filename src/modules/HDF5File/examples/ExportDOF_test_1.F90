!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Export and import a DOF_
!
! ExportDOF writes storageFMT, mapRow and valMapSize to group/IntR0, map
! to group/IntR2 and valMap to group/IntR1. ImportDOF reads them back.
! The arrays are written only when they are allocated.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE BaseType, ONLY: DOF_
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE HDF5File_Class, ONLY: HDF5File_
  USE HDF5FileUtility, ONLY: ExportDOF
  USE HDF5FileUtility, ONLY: ImportDOF
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CHARACTER(*), PARAMETER :: filename = "ExportDOF_test_1.h5"
  TYPE(HDF5File_) :: obj
  TYPE(DOF_) :: dof, empty

  CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  ! One physical variable "U" with 2 space components on 4 nodes
  dof%storageFMT = 1
  dof%mapRow = 2
  dof%valMapSize = 3
  dof%map = RESHAPE([85, 0, 2, 0, 1, 0, 2, 2, 1, 0, 4, 0], [2, 6])
  dof%valMap = [1, 5, 9]

  CALL obj%Initiate(filename=filename, mode="NEW")
  CALL obj%OPEN()
  CALL ExportDOF(obj=dof, hdf5=obj, group="/dof")
  CALL ExportDOF(obj=empty, hdf5=obj, group="/empty")
  CALL obj%DEALLOCATE()

  CALL obj%Initiate(filename=filename, mode="READ")
  CALL obj%OPEN()

  ! Test 1: the data layout in the file
  BLOCK
    CALL OK(obj%PathExists("/dof/IntR0/storageFMT") .AND. &
            obj%PathExists("/dof/IntR2/map") .AND. &
            obj%PathExists("/dof/IntR1/valMap"), "ExportDOF: layout")
  END BLOCK

  ! Test 2: import gives the same DOF_
  BLOCK
    TYPE(DOF_) :: dof2
    CALL ImportDOF(obj=dof2, hdf5=obj, group="/dof")
    CALL OK(dof2%storageFMT .EQ. 1 .AND. dof2%mapRow .EQ. 2 .AND. &
            dof2%valMapSize .EQ. 3, "ImportDOF: scalars")
    CALL OK(ALL(dof2%map .EQ. dof%map), "ImportDOF: map")
    CALL OK(ALL(dof2%valMap .EQ. dof%valMap), "ImportDOF: valMap")
  END BLOCK

  ! Test 3: arrays which are not allocated are not written
  BLOCK
    TYPE(DOF_) :: dof3
    CALL OK(.NOT. obj%PathExists("/empty/IntR2/map"), &
            "ExportDOF: no map for an empty DOF_")
    CALL ImportDOF(obj=dof3, hdf5=obj, group="/empty")
    CALL OK(.NOT. ALLOCATED(dof3%map) .AND. .NOT. ALLOCATED(dof3%valMap), &
            "ImportDOF: empty DOF_")
  END BLOCK

  CALL obj%DEALLOCATE()
END PROGRAM main

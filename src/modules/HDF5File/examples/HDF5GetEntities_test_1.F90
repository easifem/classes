!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read the number of entities of each dimension
!
! HDF5GetEntities reads numPointEntities, numCurveEntities,
! numSurfaceEntities or numVolumeEntities from a group, for dim 0, 1, 2
! or 3.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE GlobalData, ONLY: I4B
  USE HDF5File_Class, ONLY: HDF5File_
  USE HDF5FileUtility, ONLY: HDF5GetEntities
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CHARACTER(*), PARAMETER :: filename = "HDF5GetEntities_test_1.h5"
  TYPE(HDF5File_) :: obj
  INTEGER(I4B) :: tEntities(0:3), idim

  CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  CALL obj%Initiate(filename=filename, mode="NEW")
  CALL obj%OPEN()
  CALL obj%WRITE(dsetname="/mesh/numPointEntities", vals=4_I4B)
  CALL obj%WRITE(dsetname="/mesh/numCurveEntities", vals=4_I4B)
  CALL obj%WRITE(dsetname="/mesh/numSurfaceEntities", vals=1_I4B)
  CALL obj%WRITE(dsetname="/mesh/numVolumeEntities", vals=0_I4B)
  CALL obj%DEALLOCATE()

  CALL obj%Initiate(filename=filename, mode="READ")
  CALL obj%OPEN()

  ! Test 1: entities of dimension 0 to 3
  BLOCK
    tEntities = -1
    DO idim = 0, 3
      CALL HDF5GetEntities(hdf5=obj, group="/mesh", dim=idim, &
                           tEntities=tEntities(idim))
    END DO
    CALL OK(ALL(tEntities .EQ. [4, 4, 1, 0]), "HDF5GetEntities")
  END BLOCK

  CALL obj%DEALLOCATE()
END PROGRAM main

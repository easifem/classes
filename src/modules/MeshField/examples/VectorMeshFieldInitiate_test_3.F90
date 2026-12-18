!> author: Shion Shimizu
! date: 2026-12-18
! summary: VectorMeshFieldInitiate rejects varType time and spaceTime
!
! VectorMeshFieldInitiate is for a vector field that does not depend on time.
! In a debug build, varType = time or spaceTime raises one error and
! leaves obj not initiated. Release builds do not check.

PROGRAM main
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE FEMesh_Class, ONLY: FEMesh_
USE FieldOpt_Class, ONLY: fieldopt => TypeFieldOpt
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE MeshField_Class, ONLY: MeshField_
USE MeshField_Class, ONLY: VectorMeshFieldInitiate
USE Test_Method, ONLY: OK

IMPLICIT NONE

CHARACTER(*), PARAMETER :: &
  filename = "./meshdata/small_tri3_mesh.h5"
INTEGER(I4B), PARAMETER :: nsd = 2

TYPE(HDF5File_) :: meshfile
TYPE(FEMesh_) :: amesh

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

CALL meshfile%Initiate(fileName=filename, MODE="READ")
CALL meshfile%OPEN()
CALL amesh%Initiate(hdf5=meshfile, dim=nsd)

#ifdef DEBUG_VER
CALL CheckReject(fevaropt%time, "time")
CALL CheckReject(fevaropt%spaceTime, "spaceTime")
#else
CALL OK(.TRUE., "release build: no check of varType")
#endif

CALL amesh%DEALLOCATE()
CALL meshfile%DEALLOCATE()

CONTAINS

! Initiate with varType; expect one error and obj not initiated
SUBROUTINE CheckReject(varType, label)
  INTEGER(I4B), INTENT(IN) :: varType
  CHARACTER(*), INTENT(IN) :: label
  TYPE(MeshField_) :: obj
  INTEGER(I4B) :: nerr

  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL VectorMeshFieldInitiate( &
    obj=obj, name="f", fieldType=fieldopt%normal, varType=varType, &
    engine=engineopt%native_serial, defineOn=fevaropt%nodal, &
    spaceCompo=nsd, nns=amesh%GetMaxNNE(), mesh=amesh)
  nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
  CALL OK(nerr .EQ. 1, label//": one error")
  CALL OK(.NOT. obj%IsInitiated(), label//": not initiated")
  CALL obj%DEALLOCATE()
END SUBROUTINE CheckReject

END PROGRAM main

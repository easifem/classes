!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Deallocate a vector of pointers to mesh fields
!
! MeshFieldDeallocate on a vector of MeshFieldPointer_ calls the
! Deallocate method of every associated pointer, nullifies the
! pointer, and deallocates the vector. The targets themselves stay
! in memory, but their data is gone. An entry with a null pointer is
! skipped. A vector that is not allocated is left as it is.

PROGRAM main
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE FEMesh_Class, ONLY: FEMesh_
USE FieldOpt_Class, ONLY: fieldopt => TypeFieldOpt
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE MeshField_Class, ONLY: MeshField_
USE MeshField_Class, ONLY: MeshFieldDeallocate
USE MeshField_Class, ONLY: MeshFieldPointer_
USE MeshField_Class, ONLY: ScalarMeshFieldInitiate
USE Test_Method, ONLY: OK

IMPLICIT NONE

CHARACTER(*), PARAMETER :: &
  filename = "./meshdata/small_tri3_mesh.h5"
INTEGER(I4B), PARAMETER :: nsd = 2, tfields = 3

TYPE(HDF5File_) :: meshfile
TYPE(FEMesh_) :: amesh
TYPE(MeshField_), TARGET :: fields(tfields)
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(fileName=filename, MODE="READ")
CALL meshfile%OPEN()
CALL amesh%Initiate(hdf5=meshfile, dim=nsd)

! Test 1: every associated pointer is deallocated and nullified
BLOCK
  TYPE(MeshFieldPointer_), ALLOCATABLE :: obj(:)
  LOGICAL(LGT) :: isok

  DO ii = 1, tfields
    CALL ScalarMeshFieldInitiate( &
      obj=fields(ii), name="field", fieldType=fieldopt%normal, &
      varType=fevaropt%constant, engine=engineopt%native_serial, &
      defineOn=fevaropt%nodal, nns=1, mesh=amesh)
  END DO

  ALLOCATE (obj(tfields))
  DO ii = 1, tfields
    obj(ii)%ptr => fields(ii)
  END DO

  CALL MeshFieldDeallocate(obj)
  CALL OK(.NOT. ALLOCATED(obj), "vector deallocated")

  isok = .TRUE.
  DO ii = 1, tfields
    isok = isok .AND. (.NOT. fields(ii)%IsInitiated())
  END DO
  CALL OK(isok, "targets deallocated")
END BLOCK

! Test 2: a null pointer entry is skipped
BLOCK
  TYPE(MeshFieldPointer_), ALLOCATABLE :: obj(:)

  CALL ScalarMeshFieldInitiate( &
    obj=fields(1), name="field", fieldType=fieldopt%normal, &
    varType=fevaropt%constant, engine=engineopt%native_serial, &
    defineOn=fevaropt%nodal, nns=1, mesh=amesh)

  ALLOCATE (obj(2))
  obj(1)%ptr => fields(1)

  CALL MeshFieldDeallocate(obj)
  CALL OK(.NOT. ALLOCATED(obj), "vector with null entry deallocated")
  CALL OK(.NOT. fields(1)%IsInitiated(), "associated entry deallocated")
END BLOCK

! Test 3: a vector that is not allocated is left as it is
BLOCK
  TYPE(MeshFieldPointer_), ALLOCATABLE :: obj(:)

  CALL MeshFieldDeallocate(obj)
  CALL OK(.NOT. ALLOCATED(obj), "unallocated vector")
END BLOCK

CALL amesh%DEALLOCATE()
CALL meshfile%CLOSE()
CALL meshfile%DEALLOCATE()
END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Free an array of FEMesh_ pointers that hold initiated meshes
!
! FEMeshPointerDeallocate deallocates and frees every associated mesh of
! an array of FEMeshPointer_, skips the entries that are not associated,
! and then deallocates the array. Calling it on an array that is not
! allocated does nothing. The generic name DEALLOCATE calls it too.
!
! Each mesh is deallocated once, by its finalizer. The test counts the
! information messages of a debug build to check it. A release build
! raises no messages, and the counts are zero.
!
! The mesh very_small_quad4_mesh.h5 is the unit square with four
! Quadrangle4 elements and nine nodes.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE FEMesh_Class, ONLY: DEALLOCATE
  USE FEMesh_Class, ONLY: FEMesh_Pointer
  USE FEMesh_Class, ONLY: FEMeshPointer_
  USE FEMesh_Class, ONLY: FEMeshPointerDeallocate
  USE GlobalData, ONLY: I4B
  USE HDF5File_Class, ONLY: HDF5File_
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CHARACTER(*), PARAMETER :: filename = &
    "./meshdata/very_small_quad4_mesh.h5"
  TYPE(HDF5File_) :: meshfile

  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  CALL meshfile%Initiate(filename=filename, mode="READ")
  CALL meshfile%OPEN()

  ! Test 1: an array that is not allocated is left as it is
  BLOCK
    TYPE(FEMeshPointer_), ALLOCATABLE :: fptrs(:)

    CALL FEMeshPointerDeallocate(fptrs)
    CALL OK(.NOT. ALLOCATED(fptrs), "not allocated array")
  END BLOCK

  ! Test 2: initiated meshes and a null entry are freed
  BLOCK
    TYPE(FEMeshPointer_), ALLOCATABLE :: fptrs(:)

    ALLOCATE (fptrs(3))
    fptrs(1)%ptr => FEMesh_Pointer()
    fptrs(3)%ptr => FEMesh_Pointer()
    CALL fptrs(1)%ptr%Initiate(hdf5=meshfile, DIM=2)
    CALL fptrs(3)%ptr%Initiate(hdf5=meshfile, DIM=2)

    CALL OK(fptrs(1)%ptr%GetTotalNodes() .EQ. 9_I4B, &
            "mesh 1 initiated")
    CALL OK(.NOT. ASSOCIATED(fptrs(2)%ptr), "entry 2 is null")

    CALL FEMeshPointerDeallocate(fptrs)
    CALL OK(.NOT. ALLOCATED(fptrs), "FEMeshPointerDeallocate")
  END BLOCK

  ! Test 3: the generic name DEALLOCATE
  BLOCK
    TYPE(FEMeshPointer_), ALLOCATABLE :: fptrs(:)

    ALLOCATE (fptrs(1))
    fptrs(1)%ptr => FEMesh_Pointer()
    CALL fptrs(1)%ptr%Initiate(hdf5=meshfile, DIM=2)

    CALL DEALLOCATE(fptrs)
    CALL OK(.NOT. ALLOCATED(fptrs), "generic DEALLOCATE")
  END BLOCK

  ! Test 4: the data of a mesh is deallocated once
  BLOCK
    TYPE(FEMeshPointer_), ALLOCATABLE :: fptrs(:)
    INTEGER(I4B) :: start, tmesh, tptrs
    LOGICAL :: isok

    ALLOCATE (fptrs(2))
    fptrs(1)%ptr => FEMesh_Pointer()
    fptrs(2)%ptr => FEMesh_Pointer()
    CALL fptrs(1)%ptr%Initiate(hdf5=meshfile, DIM=2)
    CALL fptrs(2)%ptr%Initiate(hdf5=meshfile, DIM=2)

    ! messages for one mesh
    start = e%GetCounter(EXCEPTION_INFORMATION)
    DEALLOCATE (fptrs(1)%ptr)
    tmesh = e%GetCounter(EXCEPTION_INFORMATION) - start

    ! the routine itself raises [START] and [END]
    start = e%GetCounter(EXCEPTION_INFORMATION)
    CALL FEMeshPointerDeallocate(fptrs)
    tptrs = e%GetCounter(EXCEPTION_INFORMATION) - start
    isok = tptrs .EQ. tmesh + 2_I4B .OR. tmesh .EQ. 0_I4B
    CALL OK(isok, "mesh deallocated once")
  END BLOCK

  CALL meshfile%DEALLOCATE()
END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Finalizer of a mesh and of an array of meshes
!
! DEALLOCATE of a FEMesh_ calls the finalizer, which calls Deallocate. It
! must do so for a scalar and for each element of an array. Otherwise,
! the node data, the element data and the kdtree leak.
!
! A debug build raises information messages in Deallocate and in the
! finalizer. The test counts them: two meshes must raise two times as
! many messages as one mesh. A release build raises no messages, and all
! counts are zero.
!
! The mesh very_small_quad4_mesh.h5 is the unit square with four
! Quadrangle4 elements and nine nodes.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE FEMesh_Class, ONLY: FEMesh_
  USE GlobalData, ONLY: I4B
  USE HDF5File_Class, ONLY: HDF5File_
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CHARACTER(*), PARAMETER :: filename = &
    "./meshdata/very_small_quad4_mesh.h5"
  TYPE(FEMesh_), ALLOCATABLE :: one, two(:), matrix(:, :)
  TYPE(HDF5File_) :: meshfile
  INTEGER(I4B) :: ii, start, tone, ttwo, tmatrix

  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  CALL meshfile%Initiate(filename=filename, mode="READ")
  CALL meshfile%OPEN()

  ALLOCATE (one, two(2), matrix(2, 2))
  CALL one%Initiate(hdf5=meshfile, DIM=2)
  CALL one%InitiateKdtree()

  DO ii = 1, 2
    CALL two(ii)%Initiate(hdf5=meshfile, DIM=2)
    CALL two(ii)%InitiateKdtree()
    CALL matrix(ii, ii)%Initiate(hdf5=meshfile, DIM=2)
  END DO
  CALL meshfile%DEALLOCATE()

  ! Test 1: the meshes hold data
  CALL OK(one%GetTotalNodes() .EQ. 9_I4B, "scalar mesh")
  CALL OK(two(2)%GetTotalNodes() .EQ. 9_I4B, "mesh in an array")

  start = e%GetCounter(EXCEPTION_INFORMATION)
  DEALLOCATE (one)
  tone = e%GetCounter(EXCEPTION_INFORMATION) - start

  ! Test 2: each mesh of an array is finalized
  start = e%GetCounter(EXCEPTION_INFORMATION)
  DEALLOCATE (two)
  ttwo = e%GetCounter(EXCEPTION_INFORMATION) - start
  CALL OK(ttwo .EQ. 2_I4B * tone, "array of rank 1")

  ! Test 3: the same for rank 2, also for the empty meshes
  start = e%GetCounter(EXCEPTION_INFORMATION)
  DEALLOCATE (matrix)
  tmatrix = e%GetCounter(EXCEPTION_INFORMATION) - start
  CALL OK(tmatrix .EQ. 4_I4B * tone, "array of rank 2")
END PROGRAM main

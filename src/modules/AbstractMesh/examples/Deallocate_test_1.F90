!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Reuse a mesh object after Deallocate
!
! Deallocate frees all data of a mesh, the kdtree of the nodes
! included. Initiate calls Deallocate first, so the same object can
! read another mesh. GetNearestNode builds the kdtree on its first call;
! after a new Initiate it must build the tree of the new mesh.
!
! First the object reads very_small_quad4_mesh.h5 (the unit square, 2D).
! Then it reads small_hexa8_mesh.h5 (the unit cube, 3D). In the cube,
! the node nearest to (0, 0, 0.9) is node 5 at (0, 0, 1).

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE FEMesh_Class, ONLY: FEMesh_
  USE GlobalData, ONLY: DFP
  USE GlobalData, ONLY: I4B
  USE HDF5File_Class, ONLY: HDF5File_
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CHARACTER(*), PARAMETER :: quadfile = &
    "./meshdata/very_small_quad4_mesh.h5"
  CHARACTER(*), PARAMETER :: hexafile = &
    "./meshdata/small_hexa8_mesh.h5"
  REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP
  TYPE(FEMesh_) :: obj
  TYPE(HDF5File_) :: meshfile

  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  ! Test 1: nearest node in the first mesh
  BLOCK
    REAL(DFP) :: x(3)
    INTEGER(I4B) :: node
    CALL meshfile%Initiate(filename=quadfile, mode="READ")
    CALL meshfile%OPEN()
    CALL obj%Initiate(hdf5=meshfile, DIM=2)
    CALL meshfile%DEALLOCATE()
    CALL obj%GetNearestNode(qv=[0.9_DFP, 0.9_DFP], x=x, globalNode=node)
    CALL OK(node .EQ. 4_I4B, "quad mesh: nearest node to (0.9, 0.9)")
  END BLOCK

  ! Test 2: Deallocate empties the mesh
  BLOCK
    CALL obj%DEALLOCATE()
    CALL OK(obj%IsEmpty(), "Deallocate: mesh is empty")
  END BLOCK

  ! Test 3: nearest node in the second mesh, same object
  BLOCK
    REAL(DFP) :: x(3)
    INTEGER(I4B) :: node
    CALL meshfile%Initiate(filename=hexafile, mode="READ")
    CALL meshfile%OPEN()
    CALL obj%Initiate(hdf5=meshfile, DIM=3)
    CALL meshfile%DEALLOCATE()
    CALL obj%GetNearestNode(qv=[0.0_DFP, 0.0_DFP, 0.9_DFP], x=x, &
                            globalNode=node)
    CALL OK(node .EQ. 5_I4B, "hexa mesh: nearest node to (0, 0, 0.9)")
    CALL OK(ALL(ABS(x - [0.0_DFP, 0.0_DFP, 1.0_DFP]) .LT. tol), &
            "hexa mesh: coordinates")
  END BLOCK

  ! Test 4: the linked lists and binary trees share the node and element
  ! data of the mesh, so the data must be freed only once
  BLOCK
    CALL obj%InitiateDynamicDataStructure()
    CALL obj%DEALLOCATE()
    CALL OK(obj%IsEmpty(), "Deallocate: after the dynamic data")
    CALL obj%DEALLOCATE()
    CALL OK(obj%IsEmpty(), "Deallocate: second call")
  END BLOCK
END PROGRAM main

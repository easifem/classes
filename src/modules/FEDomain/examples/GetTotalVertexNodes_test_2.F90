!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the number of vertex nodes of an entity
!
! With entityNum, GetTotalVertexNodes counts the vertex nodes of the
! elements of one entity of the mesh of dimension dim. A node shared
! by two elements is counted once. With islocal = true, globalElement
! is a local element number.
!
! The mesh very_small_quad4_mesh_two_region.h5 is [0, 2] x [0, 1] with
! two surface entities: entity 1 has elements 18 and 19, entity 2 has
! elements 20 and 21. Line element 16 [2, 5] is the interface.
!
!   4 ---- 9 ---- 5 ---- 10 ---- 6
!   |  18  |  19  |  20  |  21   |
!   1 ---- 7 ---- 2 ---- 8 ----- 3

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE FEDomain_Class, ONLY: FEDomain_
  USE GlobalData, ONLY: I4B
  USE HDF5File_Class, ONLY: HDF5File_
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CHARACTER(*), PARAMETER :: filename = &
    "./meshdata/very_small_quad4_mesh_two_region.h5"
  TYPE(HDF5File_) :: meshfile
  TYPE(FEDomain_) :: obj

  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  CALL meshfile%Initiate(filename=filename, mode="READ")
  CALL meshfile%OPEN()
  CALL obj%Initiate(hdf5=meshfile, group="")

  ! Test 1: whole surface mesh
  BLOCK
    CALL OK(obj%GetTotalVertexNodes() .EQ. 10_I4B, "surface mesh")
  END BLOCK

  ! Test 2: one surface entity (nodes 1, 7, 2, 4, 9, 5)
  BLOCK
    CALL OK(obj%GetTotalVertexNodes(dim=2_I4B, entityNum=1_I4B) &
            .EQ. 6_I4B, "surface entity 1")
    CALL OK(obj%GetTotalVertexNodes(dim=2_I4B, entityNum=2_I4B) &
            .EQ. 6_I4B, "surface entity 2")
  END BLOCK

  ! Test 3: one element given by its local number
  BLOCK
    CALL OK(obj%GetTotalVertexNodes(globalElement=1_I4B, &
                                    islocal=math%yes) .EQ. 4_I4B, &
            "local element 1")
  END BLOCK

  ! Test 4: elements of both entities, nodes 2 and 5 are shared
  BLOCK
    CALL OK(obj%GetTotalVertexNodes(globalElement=[19_I4B, 20_I4B]) &
            .EQ. 6_I4B, "elements 19 and 20")
  END BLOCK

  ! Test 5: curve mesh, interface element 16
  BLOCK
    CALL OK(obj%GetTotalVertexNodes(globalElement=16_I4B, dim=1_I4B) &
            .EQ. 2_I4B, "line element 16")
  END BLOCK

  CALL obj%DEALLOCATE()
  CALL meshfile%DEALLOCATE()
END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the number of vertex nodes and entities of elements
!
! GetTotalVertexNodes counts the vertex nodes of the mesh, of one
! element or of a list of elements. A node shared by two elements is
! counted once. GetTotalEntitiesList returns the number of nodes,
! edges, faces and cells of an element. GetElemTopologyIndx returns
! the topology index of an element.
!
! The mesh very_small_quad4_mesh.h5 is the unit square: four
! Quadrangle4 elements (13 to 16) and nine nodes:
!
!   3 ---- 6 ---- 4
!   |  14  |  16  |
!   7 ---- 9 ---- 8
!   |  13  |  15  |
!   1 ---- 5 ---- 2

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
  "./meshdata/very_small_quad4_mesh.h5"
TYPE(HDF5File_) :: meshfile
TYPE(FEDomain_) :: obj

CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

CALL meshfile%Initiate(filename=filename, mode="READ")
CALL meshfile%OPEN()
CALL obj%Initiate(hdf5=meshfile, group="")

! Test 1: vertex nodes of the mesh and of one element
BLOCK
  CALL OK(obj%GetTotalVertexNodes() .EQ. 9_I4B, "mesh")
  CALL OK(obj%GetTotalVertexNodes(globalElement=13_I4B) .EQ. 4_I4B, &
          "element 13")
END BLOCK

! Test 2: vertex nodes of a list of elements
BLOCK
  CALL OK(obj%GetTotalVertexNodes(globalElement=[13_I4B, 14_I4B]) &
          .EQ. 6_I4B, "elements 13 and 14")
END BLOCK

! Test 3: GetTotalEntitiesList
BLOCK
  INTEGER(I4B) :: ent(4)
  ent = obj%GetTotalEntitiesList(globalElement=13_I4B)
  CALL OK(ent(1) .EQ. 4_I4B, "GetTotalEntitiesList: nodes")
  CALL OK(ent(4) .EQ. 1_I4B, "GetTotalEntitiesList: cell")
END BLOCK

! Test 4: GetElemTopologyIndx of a Quadrangle
BLOCK
  CALL OK(obj%GetElemTopologyIndx(13_I4B) .EQ. 4_I4B, &
          "GetElemTopologyIndx")
END BLOCK

CALL obj%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main

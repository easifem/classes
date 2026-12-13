!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the orientation flags of an element
!
! GetOrientation returns the cell, face and edge orientation flags of
! an element of the mesh of dimension dim (default nsd). The edge
! connectivity of the mesh must be initiated first.
!
! The mesh very_small_quad4_mesh.h5 is the unit square with four
! Quadrangle4 elements (13 to 16). Element 16 has four edges.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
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
CLASS(AbstractMesh_), POINTER :: mesh

CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

CALL meshfile%Initiate(filename=filename, mode="READ")
CALL meshfile%OPEN()
CALL obj%Initiate(hdf5=meshfile, group="")

mesh => obj%GetMeshPointer()
CALL mesh%InitiateEdgeConnectivity()

! Test 1: edge orientation of element 16
BLOCK
  INTEGER(I4B) :: cell(5), face(5, 10), edge(20), tface(2)
  INTEGER(I4B) :: tcell, tedge
  CALL obj%GetOrientation(cellOrient=cell, faceOrient=face, &
                          edgeOrient=edge, tCellOrient=tcell, &
                          tFaceOrient=tface, tEdgeOrient=tedge, &
                          globalElement=16_I4B)
  CALL OK(tedge .EQ. 4_I4B, "number of edges")
  CALL OK(ALL(edge(1:tedge) .EQ. -1), "edge orientation")
END BLOCK

mesh => NULL()
CALL obj%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Faces of volume elements of order 2
!
! The faces and the edges of a mesh depend only on the vertices of the
! elements. So a mesh of order 2 must give the same face numbers, face
! orientations, edge numbers and neighbours as the mesh of order 1 with
! the same vertices.
!
! The meshes have two elements, which share one face:
!
! - two_tetra4 and two_tetra10: vertices [1,2,3,4] and [2,3,4,5],
!   4 + 4 - 1 = 7 faces and 6 + 6 - 3 = 9 edges.
! - two_hexa8, two_hexa20 and two_hexa27: the shared face is [2,3,7,6],
!   6 + 6 - 1 = 11 faces and 12 + 12 - 4 = 20 edges.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElemData_Class, ONLY: ElemData_
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE FEMesh_Class, ONLY: FEMesh_
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE MSHFile_Class, ONLY: MSHFile_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

! Test 1: tetrahedra, the faces of Tetrahedron10 have 6 nodes
CALL Compare("two_tetra4", "two_tetra10", tFaces=7_I4B, tEdges=9_I4B, &
             tFaceNodes=6_I4B)

! Test 2: hexahedra, the faces have 8 and 9 nodes
CALL Compare("two_hexa8", "two_hexa20", tFaces=11_I4B, tEdges=20_I4B, &
             tFaceNodes=8_I4B)
CALL Compare("two_hexa8", "two_hexa27", tFaces=11_I4B, tEdges=20_I4B, &
             tFaceNodes=9_I4B)

CONTAINS

!----------------------------------------------------------------------------
!                                                                    Compare
!----------------------------------------------------------------------------

! Compare the faces, edges and neighbours of two meshes of two elements.

SUBROUTINE Compare(linear, quadratic, tFaces, tEdges, tFaceNodes)
  CHARACTER(*), INTENT(IN) :: linear
  !! mesh of order 1
  CHARACTER(*), INTENT(IN) :: quadratic
  !! mesh of order 2 with the same vertices
  INTEGER(I4B), INTENT(IN) :: tFaces, tEdges
  !! expected number of faces and edges
  INTEGER(I4B), INTENT(IN) :: tFaceNodes
  !! expected number of nodes of a face of the mesh of order 2

  TYPE(FEMesh_) :: mesh1, mesh2
  TYPE(ElemData_), POINTER :: elem1, elem2
  INTEGER(I4B), ALLOCATABLE :: con(:)
  INTEGER(I4B) :: iel

  CALL ReadMesh(linear, mesh1)
  CALL ReadMesh(quadratic, mesh2)

  CALL OK(mesh1%GetTotalFaces() .EQ. tFaces, linear//": total faces")
  CALL OK(mesh2%GetTotalFaces() .EQ. tFaces, quadratic//": total faces")
  CALL OK(mesh2%GetTotalEdges() .EQ. tEdges, quadratic//": total edges")

  DO iel = 1, 2
    elem1 => mesh1%GetElemDataPointer(globalElement=iel)
    elem2 => mesh2%GetElemDataPointer(globalElement=iel)
    CALL OK(ALL(elem1%globalFaces .EQ. elem2%globalFaces), &
            quadratic//": face numbers")
    CALL OK(ALL(elem1%faceOrient .EQ. elem2%faceOrient), &
            quadratic//": face orientation")
    CALL OK(ALL(elem1%globalEdges .EQ. elem2%globalEdges), &
            quadratic//": edge numbers")
    CALL OK(SIZE(elem2%globalElements) .EQ. 3, quadratic//": one neighbour")
    CALL OK(ALL(elem1%globalElements .EQ. elem2%globalElements), &
            quadratic//": neighbour and shared face")
  END DO

  con = mesh2%GetFacetConnectivity(globalElement=1_I4B, iface=1_I4B)
  CALL OK(SIZE(con) .EQ. tFaceNodes, quadratic//": nodes of a face")

  NULLIFY (elem1, elem2)
  CALL mesh1%DEALLOCATE()
  CALL mesh2%DEALLOCATE()
END SUBROUTINE Compare

!----------------------------------------------------------------------------
!                                                                   ReadMesh
!----------------------------------------------------------------------------

! Read a Gmsh text mesh through an HDF5 file and number its edges.

SUBROUTINE ReadMesh(name, obj)
  CHARACTER(*), INTENT(IN) :: name
  !! name of the mesh in meshdata, without extension
  TYPE(FEMesh_), INTENT(INOUT) :: obj
  !! mesh

  TYPE(MSHFile_) :: source
  TYPE(HDF5File_) :: meshfile
  CHARACTER(:), ALLOCATABLE :: h5Name
  INTEGER :: unitno

  h5Name = "InitiateFaceConnectivity_test_2_"//name//".h5"

  CALL source%Initiate(filename="./meshdata/"//name//".msh.txt", &
                       STATUS="OLD", ACTION="READ")
  CALL source%OPEN()
  CALL source%READ()
  CALL meshfile%Initiate(filename=h5Name, mode="NEW")
  CALL meshfile%SetOverwriteStat(math%yes)
  CALL meshfile%OPEN()
  CALL source%Export(hdf5=meshfile, group="")
  CALL source%DEALLOCATE()

  ! Initiate also numbers the faces
  CALL obj%Initiate(hdf5=meshfile, DIM=3_I4B)
  CALL obj%InitiateEdgeConnectivity()
  CALL meshfile%DEALLOCATE()

  OPEN (NEWUNIT=unitno, FILE=h5Name, STATUS="old", ACTION="read")
  CLOSE (unitno, STATUS="delete")
END SUBROUTINE ReadMesh

END PROGRAM main

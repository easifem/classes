!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Cell to cell map between meshes and domains of order 1 and 2
!
! InitiateCellToCellData maps each cell of domain1 to the cell of domain2
! with the same vertices. GetDimEntityNum returns the dimension and the
! entity number of the matching cell.
!
! The mesh very_small_quad4_mesh.h5 is the unit square: four
! Quadrangle4 elements (13 to 16), eight Line2 elements (5 to 12) on
! the boundary curves, four Point elements (1 to 4), and nine nodes:
!
!   3 ---- 6 ---- 4
!   |  14  |  16  |
!   7 ---- 9 ---- 8
!   |  13  |  15  |
!   1 ---- 5 ---- 2
!
! The mesh very_small_quad9_mesh.msh.txt has Quadrangle9 and Line3
! elements on the same square and other node numbers. Its cells 13, 14,
! 15, 16 are the cells 16, 14, 13, 15 of the first mesh. The lines have
! the same numbers.
!
! The mesh very_small_quad4_mesh_two_region.h5 is [0, 2] x [0, 1] with
! the elements 18 and 19 in entity 1 and 20 and 21 in entity 2.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE DomainConnectivity_Class, ONLY: DomainConnectivity_
USE ExceptionHandler_Class, ONLY: e
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE MSHFile_Class, ONLY: MSHFile_
USE Test_Method, ONLY: OK
IMPLICIT NONE

! cells 13 to 16 of one mesh in the other mesh
INTEGER(I4B), PARAMETER :: quad9of4(4) = [15, 14, 16, 13]
INTEGER(I4B), PARAMETER :: quad4of9(4) = [16, 14, 13, 15]
TYPE(FEDomain_) :: dom4, dom9, region
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)

CALL ReadMesh("very_small_quad4_mesh", dom4)
CALL ReadMesh("very_small_quad4_mesh_two_region", region)
CALL ReadQuad9(dom9)

! Test 1: surface meshes, from order 1 to order 2
BLOCK
  TYPE(DomainConnectivity_) :: obj
  INTEGER(I4B), POINTER :: c2c(:)

  CALL obj%InitiateNodeToNodeData(domain1=dom4, domain2=dom9)
  CALL obj%InitiateCellToCellData(domain1=dom4, domain2=dom9, &
                                  dim1=2_I4B, dim2=2_I4B)
  CALL OK(obj%isCellToCell, "mesh: isCellToCell is true")
  c2c => obj%GetCellToCellPointer()
  CALL OK(ASSOCIATED(c2c), "mesh: pointer is associated")
  IF (ASSOCIATED(c2c)) THEN
    CALL OK(SIZE(c2c) .EQ. 16, "mesh: size is the largest cell number")
    CALL OK(ALL(c2c(1:12) .EQ. 0), "mesh: only the surface mesh")
    CALL OK(ALL(c2c(13:16) .EQ. quad9of4), "mesh: cells")
    CALL OK(ALL(obj%GetDimEntityNum(14_I4B) .EQ. [2, 1]), &
            "mesh: dimension and entity")
    CALL OK(ALL(obj%GetDimEntityNum(5_I4B) .EQ. 0), "mesh: no match")
  END IF
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%isCellToCell, "Deallocate resets isCellToCell")
  c2c => obj%GetCellToCellPointer()
  CALL OK(.NOT. ASSOCIATED(c2c), "Deallocate: no pointer")
END BLOCK

! Test 2: the same with an object without node data, from order 2 to 1
BLOCK
  TYPE(DomainConnectivity_) :: obj
  INTEGER(I4B), POINTER :: c2c(:)

  CALL obj%InitiateCellToCellData(domain1=dom9, domain2=dom4, &
                                  dim1=2_I4B, dim2=2_I4B)
  CALL OK(obj%isNodeToNode, "node data is initiated")
  c2c => obj%GetCellToCellPointer()
  CALL OK(ASSOCIATED(c2c), "mesh: order 2 to 1: pointer is associated")
  IF (ASSOCIATED(c2c)) THEN
    CALL OK(ALL(c2c(13:16) .EQ. quad4of9), "mesh: order 2 to order 1")
  END IF
END BLOCK

! Test 3: domains, lines and surfaces
BLOCK
  TYPE(DomainConnectivity_) :: obj
  INTEGER(I4B), POINTER :: c2c(:)

  CALL obj%InitiateNodeToNodeData(domain1=dom4, domain2=dom9)
  CALL obj%InitiateCellToCellData(domain1=dom4, domain2=dom9)
  c2c => obj%GetCellToCellPointer()
  CALL OK(ASSOCIATED(c2c), "domain: pointer is associated")
  IF (ASSOCIATED(c2c)) THEN
    CALL OK(SIZE(c2c) .EQ. 16, "domain: size")
    CALL OK(ALL(c2c(1:4) .EQ. 0), "domain: points have no cell")
    CALL OK(ALL(c2c(5:12) .EQ. [(ii, ii=5, 12)]), "domain: lines")
    CALL OK(ALL(c2c(13:16) .EQ. quad9of4), "domain: surfaces")
    CALL OK(ALL(obj%GetDimEntityNum(12_I4B) .EQ. [1, 4]), &
            "domain: dimension and entity of a line")
    CALL OK(ALL(obj%GetDimEntityNum(16_I4B) .EQ. [2, 1]), &
            "domain: dimension and entity of a surface")
  END IF
END BLOCK

! Test 4: two entities of the same dimension, the same domain twice
BLOCK
  TYPE(DomainConnectivity_) :: obj
  INTEGER(I4B), POINTER :: c2c(:)

  CALL obj%InitiateCellToCellData(domain1=region, domain2=region)
  c2c => obj%GetCellToCellPointer()
  CALL OK(ASSOCIATED(c2c), "two regions: pointer is associated")
  IF (ASSOCIATED(c2c)) THEN
    CALL OK(ALL(c2c(18:21) .EQ. [18, 19, 20, 21]), "two regions: identity")
    CALL OK(ALL(obj%GetDimEntityNum(19_I4B) .EQ. [2, 1]), &
            "two regions: entity 1")
    CALL OK(ALL(obj%GetDimEntityNum(20_I4B) .EQ. [2, 2]), &
            "two regions: entity 2")
  END IF
END BLOCK

! Test 5: the left half of the two regions is not the unit square mesh
! of two by two cells, so that no surface cell matches
BLOCK
  TYPE(DomainConnectivity_) :: obj
  INTEGER(I4B), POINTER :: c2c(:)

  CALL obj%InitiateCellToCellData(domain1=region, domain2=dom4, &
                                  dim1=2_I4B, dim2=2_I4B)
  c2c => obj%GetCellToCellPointer()
  CALL OK(ASSOCIATED(c2c), "no match: pointer is associated")
  IF (ASSOCIATED(c2c)) CALL OK(ALL(c2c .EQ. 0), "no match: all zero")
END BLOCK

CALL dom4%DEALLOCATE()
CALL dom9%DEALLOCATE()
CALL region%DEALLOCATE()

CONTAINS

!----------------------------------------------------------------------------
!                                                                   ReadQuad9
!----------------------------------------------------------------------------

! Read the mesh of order 2 through an HDF5 file.

SUBROUTINE ReadQuad9(obj)
  TYPE(FEDomain_), INTENT(INOUT) :: obj
  !! domain

  CHARACTER(*), PARAMETER :: h5Name = "InitiateCellToCellData_test_1_quad9.h5"
  TYPE(MSHFile_) :: source
  TYPE(HDF5File_) :: meshfile
  INTEGER :: unitno

  CALL source%Initiate( &
    filename="./meshdata/very_small_quad9_mesh.msh.txt", STATUS="OLD", &
    ACTION="READ")
  CALL source%OPEN()
  CALL source%READ()
  CALL meshfile%Initiate(filename=h5Name, mode="NEW")
  CALL meshfile%SetOverwriteStat(math%yes)
  CALL meshfile%OPEN()
  CALL source%Export(hdf5=meshfile, group="")
  CALL source%DEALLOCATE()
  CALL obj%Initiate(hdf5=meshfile, group="")
  CALL meshfile%DEALLOCATE()

  OPEN (NEWUNIT=unitno, FILE=h5Name, STATUS="OLD", ACTION="READWRITE")
  CLOSE (unitno, STATUS="DELETE")
END SUBROUTINE ReadQuad9

!----------------------------------------------------------------------------
!                                                                    ReadMesh
!----------------------------------------------------------------------------

! Read a domain from an HDF5 file of meshdata.

SUBROUTINE ReadMesh(name, obj)
  CHARACTER(*), INTENT(IN) :: name
  !! name of the mesh, without extension
  TYPE(FEDomain_), INTENT(INOUT) :: obj
  !! domain

  TYPE(HDF5File_) :: meshfile

  CALL meshfile%Initiate(filename="./meshdata/"//name//".h5", mode="READ")
  CALL meshfile%OPEN()
  CALL obj%Initiate(hdf5=meshfile, group="")
  CALL meshfile%DEALLOCATE()
END SUBROUTINE ReadMesh

END PROGRAM main

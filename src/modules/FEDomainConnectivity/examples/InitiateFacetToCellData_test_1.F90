!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Facet to cell data from meshes and from domains
!
! InitiateFacetToCellData finds the cells of each facet element. The test
! calls the four versions of the routine, and compares the getters of all
! facets with the expected data.
!
! The mesh covers [0, 2] x [0, 1] with two Quadrangle4 elements. Element
! 21 is in surface entity 1, element 22 in entity 2. The lines 7 to 12 are
! on the boundary. Line 13 is the interface.
!
!   1 -- 11 -- 2 -- 10 -- 3
!   12   21   13    22    9
!   6 --- 7 -- 5 --- 8 -- 4

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE FEDomain_Class, ONLY: FEDomain_
USE FEDomainConnectivity_Class, ONLY: FEDomainConnectivity_
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE MSHFile_Class, ONLY: MSHFile_
USE Test_Method, ONLY: OK

IMPLICIT NONE

! data of the lines 7 to 13; the first cell of line 13 is cell 21
INTEGER(I4B), PARAMETER :: facets(7) = [7, 8, 9, 10, 11, 12, 13]
INTEGER(I4B), PARAMETER :: cells(7) = [21, 22, 22, 22, 21, 21, 21]
INTEGER(I4B), PARAMETER :: faces(7) = [1, 1, 2, 3, 3, 4, 2]
INTEGER(I4B), PARAMETER :: entity(7) = [1, 2, 2, 2, 1, 1, 1]
! the second cell, only for line 13
INTEGER(I4B), PARAMETER :: cells2(7) = [0, 0, 0, 0, 0, 0, 22]
INTEGER(I4B), PARAMETER :: faces2(7) = [0, 0, 0, 0, 0, 0, 4]
INTEGER(I4B), PARAMETER :: dims2(7) = [0, 0, 0, 0, 0, 0, 2]
INTEGER(I4B), PARAMETER :: entity2(7) = [0, 0, 0, 0, 0, 0, 2]
INTEGER(I4B), PARAMETER :: dims(7) = 2

TYPE(FEDomain_) :: dom1, dom2
TYPE(HDF5File_) :: file1, file2
CLASS(AbstractMesh_), POINTER :: facetMesh, cellMesh1, cellMesh2

CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

CALL MakeDomain("./meshdata/two_quads_c.msh.txt", &
                "InitiateFacetToCellData_test_1_a.h5", file1, dom1)
CALL MakeDomain("./meshdata/two_quads_c.msh.txt", &
                "InitiateFacetToCellData_test_1_b.h5", file2, dom2)
facetMesh => dom1%GetMeshPointer(DIM=1_I4B)
cellMesh1 => dom1%GetMeshPointer(DIM=2_I4B)
cellMesh2 => dom2%GetMeshPointer(DIM=2_I4B)

! Test 1: all cells of the facets in one domain
BLOCK
  TYPE(FEDomainConnectivity_) :: obj

  CALL obj%InitiateFacetToCellData(facetFEMesh=facetMesh, cellFEDomain=dom1)
  CALL CheckMaster(obj, "domain")
  CALL CheckSlave(obj, "domain", cells2, faces2, dims2, entity2)

  ! the second call does nothing
  CALL obj%InitiateFacetToCellData(facetFEMesh=facetMesh, cellFEDomain=dom1)
  CALL OK(obj%GetTotalFacet() .EQ. 7_I4B, "domain: second call")

  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%isFacetToCell, "Deallocate: isFacetToCell")
  CALL OK(obj%GetTotalFacet() .EQ. 0_I4B, "Deallocate: no facets")
END BLOCK

! Test 2: all cells of the facets in one mesh
BLOCK
  TYPE(FEDomainConnectivity_) :: obj

  CALL obj%InitiateFacetToCellData(facetFEMesh=facetMesh, &
                                   cellFEMesh=cellMesh1, dim=2_I4B)
  CALL CheckMaster(obj, "mesh")
  CALL CheckSlave(obj, "mesh", cells2, faces2, dims2, entity2)
END BLOCK

! Test 3: master cells in one domain and slave cells in another one, the
! first cell of each domain is used
BLOCK
  TYPE(FEDomainConnectivity_) :: obj

  CALL obj%InitiateFacetToCellData(facetFEMesh=facetMesh, &
                                   masterFEDomain=dom1, slaveFEDomain=dom2)
  CALL CheckMaster(obj, "two domains")
  CALL CheckSlave(obj, "two domains", cells, faces, dims, entity)
END BLOCK

! Test 4: the same with one call for each side
BLOCK
  TYPE(FEDomainConnectivity_) :: obj

  CALL obj%InitiateFacetToCellData(facetFEMesh=facetMesh, &
                                   cellFEMesh=cellMesh1, dim=2_I4B, &
                                   isMaster=.TRUE.)
  CALL CheckMaster(obj, "master call")
  CALL OK(ALL(obj%SlaveCellNumber() .EQ. 0), "master call: no slave")

  CALL obj%InitiateFacetToCellData(facetFEMesh=facetMesh, &
                                   cellFEMesh=cellMesh2, dim=2_I4B, &
                                   isMaster=.FALSE.)
  CALL CheckMaster(obj, "slave call")
  CALL CheckSlave(obj, "slave call", cells, faces, dims, entity)
END BLOCK

NULLIFY (facetMesh, cellMesh1, cellMesh2)
CALL dom1%DEALLOCATE()
CALL dom2%DEALLOCATE()
CALL file1%DEALLOCATE()
CALL file2%DEALLOCATE()
CALL DeleteFile("InitiateFacetToCellData_test_1_a.h5")
CALL DeleteFile("InitiateFacetToCellData_test_1_b.h5")

CONTAINS

!----------------------------------------------------------------------------
!                                                                CheckMaster
!----------------------------------------------------------------------------

! Compare the facet numbers and the master data of all facets.

SUBROUTINE CheckMaster(obj, msg)
  TYPE(FEDomainConnectivity_), INTENT(IN) :: obj
  !! connectivity object
  CHARACTER(*), INTENT(IN) :: msg
  !! start of the messages

  INTEGER(I4B), ALLOCATABLE :: tag(:, :)

  CALL OK(obj%isFacetToCell, msg//": isFacetToCell")
  CALL OK(obj%GetTotalFacet() .EQ. 7_I4B, msg//": seven facets")
  CALL OK(ALL(obj%GlobalFacetID() .EQ. facets), msg//": facets")
  CALL OK(ALL(obj%MasterCellNumber() .EQ. cells), msg//": master cells")
  CALL OK(ALL(obj%MasterFacetLocalID() .EQ. faces), &
          msg//": master local facets")

  tag = obj%MasterDimTag(isTranspose=.FALSE.)
  CALL CheckTag(tag, [2, 7], dims, entity, msg//": master tag")
  tag = TRANSPOSE(obj%MasterDimTag(isTranspose=.TRUE.))
  CALL CheckTag(tag, [2, 7], dims, entity, msg//": master tag, transpose")
END SUBROUTINE CheckMaster

!----------------------------------------------------------------------------
!                                                                 CheckSlave
!----------------------------------------------------------------------------

! Compare the slave data of all facets, and of one facet.

SUBROUTINE CheckSlave(obj, msg, cell, face, dim, ent)
  TYPE(FEDomainConnectivity_), INTENT(IN) :: obj
  !! connectivity object
  CHARACTER(*), INTENT(IN) :: msg
  !! start of the messages
  INTEGER(I4B), INTENT(IN) :: cell(7), face(7), dim(7), ent(7)
  !! expected cells, local facets, dimensions and entities

  INTEGER(I4B), ALLOCATABLE :: tag(:, :)

  CALL OK(ALL(obj%SlaveCellNumber() .EQ. cell), msg//": slave cells")
  CALL OK(ALL(obj%SlaveFacetLocalID() .EQ. face), &
          msg//": slave local facets")
  CALL OK(obj%SlaveFacetLocalID(7_I4B) .EQ. face(7), &
          msg//": slave local facet of line 13")

  tag = obj%SlaveDimTag(isTranspose=.FALSE.)
  CALL CheckTag(tag, [2, 7], dim, ent, msg//": slave tag")
  tag = TRANSPOSE(obj%SlaveDimTag(isTranspose=.TRUE.))
  CALL CheckTag(tag, [2, 7], dim, ent, msg//": slave tag, transpose")
END SUBROUTINE CheckSlave

!----------------------------------------------------------------------------
!                                                                   CheckTag
!----------------------------------------------------------------------------

! Compare the dimension (row 1) and the entity (row 2) of all facets.

SUBROUTINE CheckTag(tag, shp, dim, ent, msg)
  INTEGER(I4B), INTENT(IN) :: tag(:, :)
  !! dimension and entity of the facets
  INTEGER(I4B), INTENT(IN) :: shp(2)
  !! expected shape of tag
  INTEGER(I4B), INTENT(IN) :: dim(:), ent(:)
  !! expected dimensions and entities
  CHARACTER(*), INTENT(IN) :: msg
  !! start of the messages

  CALL OK(ALL(SHAPE(tag) .EQ. shp), msg//": shape")
  IF (ANY(SHAPE(tag) .NE. shp)) RETURN
  CALL OK(ALL(tag(1, :) .EQ. dim) .AND. ALL(tag(2, :) .EQ. ent), &
          msg//": values")
END SUBROUTINE CheckTag

!----------------------------------------------------------------------------
!                                                                MakeDomain
!----------------------------------------------------------------------------

! Read a Gmsh text mesh, write it to an HDF5 file and read the domain.

SUBROUTINE MakeDomain(mshName, h5Name, meshfile, dom)
  CHARACTER(*), INTENT(IN) :: mshName
  !! Gmsh mesh file to read
  CHARACTER(*), INTENT(IN) :: h5Name
  !! HDF5 file to write
  TYPE(HDF5File_), INTENT(INOUT) :: meshfile
  !! HDF5 mesh file
  TYPE(FEDomain_), INTENT(INOUT) :: dom
  !! domain read from meshfile

  TYPE(MSHFile_) :: source

  CALL source%Initiate(filename=mshName, STATUS="OLD", ACTION="READ")
  CALL source%OPEN()
  CALL source%READ()
  CALL meshfile%Initiate(filename=h5Name, mode="NEW")
  CALL meshfile%SetOverwriteStat(math%yes)
  CALL meshfile%OPEN()
  CALL source%Export(hdf5=meshfile, group="")
  CALL source%DEALLOCATE()
  CALL dom%Initiate(meshfile, "")
END SUBROUTINE MakeDomain

!----------------------------------------------------------------------------
!                                                                DeleteFile
!----------------------------------------------------------------------------

SUBROUTINE DeleteFile(filename)
  CHARACTER(*), INTENT(IN) :: filename
  !! file to delete

  INTEGER :: unitno

  OPEN (NEWUNIT=unitno, FILE=filename, STATUS="old", ACTION="read")
  CLOSE (unitno, STATUS="delete")
END SUBROUTINE DeleteFile

END PROGRAM main

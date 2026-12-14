!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the cell data of a Nitsche condition and read it back
!
! SetCellData copies the master cell and the local facet ID of every
! facet of a list of domain connectivities into the condition. It sorts
! them by the entity number of the master cell, and keeps a CSR index
! per cell entity (cellEntity).
!
! The mesh very_small_quad4_mesh.h5 is the unit square: four
! Quadrangle4 elements (13 to 16), all in surface entity 1, and eight
! Line2 elements on the boundary:
!
!   3 ---- 6 ---- 4
!   |  14  |  16  |
!   7 ---- 9 ---- 8
!   |  13  |  15  |
!   1 ---- 5 ---- 2
!
! The connectivity holds all eight boundary facets. Each cell has two
! boundary facets. So after SetCellData there are eight entries, all
! in cell entity 1, and each cell appears twice.
!
! The tests check:
!
! - GetMinCellEntity and GetMaxCellEntity give 1,
! - IsCellEntityPresent is true for entity 1 and false for entity 2,
! - GetStartIndex and GetEndIndex of entity 1 give 1 and 8,
! - GetCellElem gives each cell 13 to 16 twice,
! - each (GetCellElem, GetLocalFacetID) pair is a pair of the
!   connectivity.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: math => TypeMathOpt
USE DomainConnectivity_Class, ONLY: DomainConnectivity_
USE DomainConnectivity_Class, ONLY: DomainConnectivityPointer_
USE ExceptionHandler_Class, ONLY: e
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE NitscheBC_Class, ONLY: GetNitscheBCPointer
USE NitscheBC_Class, ONLY: NitscheBC_
USE NitscheBC_Class, ONLY: NitscheBCDeallocate
USE NitscheBC_Class, ONLY: NitscheBCImportFromToml
USE NitscheBC_Class, ONLY: NitscheBCPointer_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: meshFileName = &
                           "./meshdata/very_small_quad4_mesh.h5"
CHARACTER(*), PARAMETER :: tomlFileName = "SetCellData_test_1.toml"
TYPE(HDF5File_) :: meshfile
TYPE(FEDomain_) :: dom
TYPE(DomainConnectivity_), TARGET :: domCon
TYPE(DomainConnectivityPointer_) :: domConList(1)
TYPE(NitscheBCPointer_), ALLOCATABLE :: nbc(:)
CLASS(NitscheBC_), POINTER :: bc
CLASS(AbstractMesh_), POINTER :: facetMesh, cellMesh

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(filename=meshFileName, mode="READ")
CALL meshfile%OPEN()
CALL dom%Initiate(hdf5=meshfile, group="")
CALL dom%InitiateFacetElements()

facetMesh => dom%GetMeshPointer(DIM=1_I4B)
cellMesh => dom%GetMeshPointer(DIM=2_I4B)
CALL domCon%InitiateFacetToCellData(facetMesh=facetMesh, &
                                    cellMesh=cellMesh, &
                                    DIM=2_I4B, isMaster=.TRUE.)
domConList(1)%ptr => domCon

CALL NitscheBCImportFromToml(obj=nbc, dom=dom, tomlName="nitscheBC", &
                             filename=tomlFileName)
bc => GetNitscheBCPointer(bc=nbc, bcNo=1_I4B)

! meshID(1) = 1 selects localID(1) = 1, that is domConList(1)
CALL bc%SetCellData(meshID=[1_I4B], localID=[1_I4B], &
                    tFacetElements=[8_I4B], domConList=domConList)

! Test 1: range of cell entities
CALL OK(bc%GetMinCellEntity() .EQ. 1_I4B, "GetMinCellEntity")
CALL OK(bc%GetMaxCellEntity() .EQ. 1_I4B, "GetMaxCellEntity")

! Test 2: IsCellEntityPresent
CALL OK(bc%IsCellEntityPresent(1_I4B), "IsCellEntityPresent: entity 1")
CALL OK(.NOT. bc%IsCellEntityPresent(2_I4B), &
        "IsCellEntityPresent: entity 2")

! Test 3: entries of entity 1
CALL OK(bc%GetStartIndex(1_I4B) .EQ. 1_I4B, "GetStartIndex")
CALL OK(bc%GetEndIndex(1_I4B) .EQ. 8_I4B, "GetEndIndex")

! Test 4: each cell has two boundary facets
BLOCK
  INTEGER(I4B) :: ii, cell, ncell(13:16)
  LOGICAL(LGT) :: isok

  ncell = 0
  isok = .TRUE.
  DO ii = bc%GetStartIndex(1_I4B), bc%GetEndIndex(1_I4B)
    cell = bc%GetCellElem(ii)
    isok = isok .AND. cell .GE. 13 .AND. cell .LE. 16
    IF (isok) ncell(cell) = ncell(cell) + 1
  END DO
  CALL OK(isok .AND. ALL(ncell .EQ. 2), "GetCellElem")
END BLOCK

! Test 5: cell and local facet ID stay together after the sort
BLOCK
  INTEGER(I4B) :: ii
  INTEGER(I4B), ALLOCATABLE :: cells(:), facets(:)
  LOGICAL(LGT) :: isok

  cells = domCon%MasterCellNumber()
  facets = domCon%MasterFacetLocalID()
  isok = .TRUE.
  DO ii = 1, 8
    isok = isok .AND. ANY(cells .EQ. bc%GetCellElem(ii) .AND. &
                          facets .EQ. bc%GetLocalFacetID(ii))
  END DO
  CALL OK(isok, "GetLocalFacetID")
END BLOCK

bc => NULL()
facetMesh => NULL()
cellMesh => NULL()
domConList(1)%ptr => NULL()
CALL NitscheBCDeallocate(nbc)
CALL domCon%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main

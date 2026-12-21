!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the cell data of a Nitsche condition and read it back
!
! SetCellData finds the cell and the local facet number of each facet of
! the boundary of the condition. It groups them by the entity number of
! the cell, and keeps the start index of each entity (cellEntity).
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
! The condition is on curve 1, the bottom edge, with the facets (1, 5)
! and (5, 2). Their cells are 13 and 15. So the condition has two entries,
! not one for each of the eight boundary facets.
!
! The tests check:
!
! - GetMinCellEntity and GetMaxCellEntity give 1,
! - IsCellEntityPresent is true for entity 1 and false for entity 2,
! - GetStartIndex and GetEndIndex of entity 1 give 1 and 2,
! - GetCellElem gives the cells 13 and 15,
! - each (GetCellElem, GetLocalFacetID) pair is a pair of the
!   DomainConnectivity_ of the boundary,
! - a second call gives the same data.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: math => TypeMathOpt
USE DomainConnectivity_Class, ONLY: DomainConnectivity_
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

CALL NitscheBCImportFromToml(obj=nbc, dom=dom, tomlName="nitscheBC", &
                             filename=tomlFileName)
bc => GetNitscheBCPointer(bc=nbc, bcNo=1_I4B)

CALL bc%SetCellData()

! Test 1: range of cell entities
CALL OK(bc%GetMinCellEntity() .EQ. 1_I4B, "GetMinCellEntity")
CALL OK(bc%GetMaxCellEntity() .EQ. 1_I4B, "GetMaxCellEntity")

! Test 2: IsCellEntityPresent
CALL OK(bc%IsCellEntityPresent(1_I4B), "IsCellEntityPresent: entity 1")
CALL OK(.NOT. bc%IsCellEntityPresent(2_I4B), &
        "IsCellEntityPresent: entity 2")

! Test 3: entries of entity 1
CALL OK(bc%GetStartIndex(1_I4B) .EQ. 1_I4B, "GetStartIndex")
CALL OK(bc%GetEndIndex(1_I4B) .EQ. 2_I4B, "GetEndIndex")

! Test 4: the two cells at the bottom edge
CALL OK(ALL([bc%GetCellElem(1_I4B), bc%GetCellElem(2_I4B)] &
            .EQ. [13_I4B, 15_I4B]), "GetCellElem")

! Test 5: cell and local facet number belong together
BLOCK
  INTEGER(I4B) :: ii
  INTEGER(I4B), ALLOCATABLE :: cells(:), facets(:)
  LOGICAL(LGT) :: isok

  cells = domCon%MasterCellNumber()
  facets = domCon%MasterFacetLocalID()
  isok = .TRUE.
  DO ii = 1, 2
    isok = isok .AND. ANY(cells .EQ. bc%GetCellElem(ii) .AND. &
                          facets .EQ. bc%GetLocalFacetID(ii))
  END DO
  CALL OK(isok, "GetLocalFacetID")
END BLOCK

! Test 6: a second call
CALL bc%SetCellData()
CALL OK(bc%GetEndIndex(1_I4B) .EQ. 2_I4B .AND. &
        bc%GetCellElem(2_I4B) .EQ. 15_I4B, "second call")

bc => NULL()
facetMesh => NULL()
cellMesh => NULL()
CALL NitscheBCDeallocate(nbc)
CALL domCon%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main

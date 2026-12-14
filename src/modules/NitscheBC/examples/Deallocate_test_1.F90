!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate one Nitsche condition with cell data
!
! The condition is read from SetCellData_test_1.toml and gets cell
! data from the boundary facets of very_small_quad4_mesh.h5, as in
! SetCellData_test_1. Then DEALLOCATE frees it.
!
! The tests check that, after DEALLOCATE:
!
! - the condition is not initiated,
! - the cell data is gone: GetMinCellEntity and GetMaxCellEntity give
!   0 and IsCellEntityPresent is false,
! - the face list is gone.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: math => TypeMathOpt
USE DomainConnectivity_Class, ONLY: DomainConnectivity_
USE DomainConnectivity_Class, ONLY: DomainConnectivityPointer_
USE ExceptionHandler_Class, ONLY: e
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: I4B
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
CALL bc%SetCellData(meshID=[1_I4B], localID=[1_I4B], &
                    tFacetElements=[8_I4B], domConList=domConList)

! Test 1: the condition has data before DEALLOCATE
CALL OK(bc%IsInitiated() .AND. bc%GetMaxCellEntity() .EQ. 1_I4B, &
        "before DEALLOCATE")

CALL bc%DEALLOCATE()

! Test 2: the condition is not initiated
CALL OK(.NOT. bc%IsInitiated(), "IsInitiated is false")

! Test 3: the cell data is gone
CALL OK(bc%GetMinCellEntity() .EQ. 0_I4B, "GetMinCellEntity is 0")
CALL OK(bc%GetMaxCellEntity() .EQ. 0_I4B, "GetMaxCellEntity is 0")
CALL OK(.NOT. bc%IsCellEntityPresent(1_I4B), "no cell entity 1")

! Test 4: the face list is gone
CALL OK(.NOT. bc%IsElemToFaceInitiated(), "no face list")

bc => NULL()
facetMesh => NULL()
cellMesh => NULL()
domConList(1)%ptr => NULL()
CALL NitscheBCDeallocate(nbc)
CALL domCon%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main

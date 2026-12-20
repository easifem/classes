!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Pointers, extra data, inactive cells and a wrong node map
!
! The test is about the cell to cell data of FEDomainConnectivity_:
!
! - the pointer getters return a null pointer before the maps are made,
! - GetDimEntityNum returns the dimension and entity of the mapped cell,
! - inactive cells have no mapped cell, for domains and for meshes,
! - a debug build raises an error if the node map is of another pair.
!
! The meshes cover [0, 2] x [0, 1] with two Quadrangle4 elements. The
! cells of C are in two surface entities, 21 in 1 and 22 in 2.
!
!   Mesh A                      Mesh C
!   5 ---- 7 ---- 9             1 ---- 2 ---- 3
!   | 101  | 205  |             |  21  |  22  |
!   1 ---- 2 ---- 4             6 ---- 5 ---- 4

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: math => TypeMathOpt
USE ElemData_Class, ONLY: ElemData_
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE FEDomain_Class, ONLY: FEDomain_
USE FEDomainConnectivity_Class, ONLY: FEDomainConnectivity_
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE MSHFile_Class, ONLY: MSHFile_
USE Test_Method, ONLY: OK

IMPLICIT NONE

TYPE(FEDomain_) :: domA, domC
TYPE(HDF5File_) :: fileA, fileC
CLASS(AbstractMesh_), POINTER :: meshA, meshC
INTEGER(I4B), POINTER :: intptr(:)
TYPE(ElemData_), POINTER :: elemdata

CALL e%SetQuietMode(math%yes)

CALL MakeDomain("./meshdata/two_quads_a.msh.txt", &
                "InitiateCellToCellData_test_3_a.h5", fileA, domA)
CALL MakeDomain("./meshdata/two_quads_c.msh.txt", &
                "InitiateCellToCellData_test_3_c.h5", fileC, domC)
meshA => domA%GetMeshPointer()
meshC => domC%GetMeshPointer()

! Test 1: no maps, no pointers
BLOCK
  TYPE(FEDomainConnectivity_) :: obj

  intptr => obj%GetNodeToNodePointer()
  CALL OK(.NOT. ASSOCIATED(intptr), "no node map: null pointer")
  intptr => obj%GetCellToCellPointer()
  CALL OK(.NOT. ASSOCIATED(intptr), "no cell map: null pointer")
END BLOCK

! Test 2: a node map of the reversed pair is an error in a debug build.
! Node numbers of A go to 9, and those of C to 6.
#ifdef DEBUG_VER
BLOCK
  TYPE(FEDomainConnectivity_) :: obj
  INTEGER(I4B) :: nerr

  CALL e%SetStopOnError(math%no)

  CALL obj%InitiateNodeToNodeData(domain1=domA, domain2=domC)
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%InitiateCellToCellData(domain1=domC, domain2=domA)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .GT. nerr, &
          "domains: wrong node map is an error")

  CALL obj%DEALLOCATE()
  CALL obj%InitiateNodeToNodeData(mesh1=meshA, mesh2=meshC)
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%InitiateCellToCellData(mesh1=meshC, mesh2=meshA)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .GT. nerr, &
          "meshes: wrong node map is an error")

  ! the right node map is no error
  CALL obj%DEALLOCATE()
  CALL obj%InitiateNodeToNodeData(domain1=domA, domain2=domC)
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%InitiateCellToCellData(domain1=domA, domain2=domC)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, &
          "domains: right node map is no error")

  CALL e%SetStopOnError(math%yes)
END BLOCK
#endif

! Test 3: cell 101 of A is not active, the local numbers of the cells 101
! and 205 are 1 and 2
elemdata => meshA%GetElemDataPointer(globalElement=101_I4B)
elemdata%isActive = .FALSE.

BLOCK
  TYPE(FEDomainConnectivity_) :: obj

  CALL obj%InitiateCellToCellData(mesh1=meshA, mesh2=meshC)
  intptr => obj%GetCellToCellPointer()
  CALL OK(ALL(intptr .EQ. [0, 22]), "meshes: inactive cell is skipped")
END BLOCK

BLOCK
  TYPE(FEDomainConnectivity_) :: obj

  CALL obj%InitiateCellToCellData(domain1=domA, domain2=domC)
  intptr => obj%GetCellToCellPointer()
  CALL OK(ALL(intptr .EQ. [0, 22]), "domains: inactive cell is skipped")
END BLOCK

elemdata%isActive = .TRUE.

! Test 4: dimension and entity of the mapped cells
BLOCK
  TYPE(FEDomainConnectivity_) :: obj

  CALL obj%InitiateCellToCellData(domain1=domA, domain2=domC)
  CALL OK(ALL(obj%GetDimEntityNum(1_I4B) .EQ. [2, 1]), &
          "domains: dimension and entity of cell 101")
  CALL OK(ALL(obj%GetDimEntityNum(2_I4B) .EQ. [2, 2]), &
          "domains: dimension and entity of cell 205")

  CALL obj%DEALLOCATE()
  CALL obj%InitiateCellToCellData(mesh1=meshC, mesh2=meshA)
  CALL OK(ALL(obj%GetDimEntityNum(2_I4B) .EQ. [2, 1]), &
          "meshes: dimension and entity of cell 22")
END BLOCK

NULLIFY (meshA, meshC, intptr, elemdata)
CALL domA%DEALLOCATE()
CALL domC%DEALLOCATE()
CALL fileA%DEALLOCATE()
CALL fileC%DEALLOCATE()
CALL DeleteFile("InitiateCellToCellData_test_3_a.h5")
CALL DeleteFile("InitiateCellToCellData_test_3_c.h5")

CONTAINS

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

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Cell to cell map between two domains
!
! InitiateCellToCellData(domain1, domain2) maps each cell of domain1 to
! the cell of domain2 with the same nodes. It makes the node to node map
! first if it is not there. GetCellToCellPointer returns the map:
! cellToCell(iel) is the global element number in domain2 of the cell
! with local number iel in domain1, or zero if there is none.
!
! Both meshes cover [0, 2] x [0, 1] with two Quadrangle4 elements, but
! their node and element numbers differ:
!
!   Mesh A                      Mesh B
!   5 ---- 7 ---- 9             1 ---- 2 ---- 3
!   | 101  | 205  |             |  21  |  22  |
!   1 ---- 2 ---- 4             6 ---- 5 ---- 4
!
! In A the local numbers of cells 101 and 205 are 1 and 2; in B the
! local numbers of cells 21 and 22 are 1 and 2.

PROGRAM main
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

TYPE(FEDomain_) :: domA, domB
TYPE(HDF5File_) :: fileA, fileB
TYPE(FEDomainConnectivity_) :: obj
INTEGER(I4B), POINTER :: cellToCell(:)

CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

CALL MakeDomain("./meshdata/two_quads_a.msh.txt", &
                "InitiateCellToCellData_test_1_a.h5", fileA, domA)
CALL MakeDomain("./meshdata/two_quads_b.msh.txt", &
                "InitiateCellToCellData_test_1_b.h5", fileB, domB)

! Test 1: map from domain A to domain B
BLOCK
  INTEGER(I4B), PARAMETER :: expected(2) = [21, 22]

  CALL obj%InitiateCellToCellData(domain1=domA, domain2=domB)
  CALL OK(obj%isCellToCell, "A to B: isCellToCell is set")
  CALL OK(obj%isNodeToNode, "A to B: node map is made too")

  cellToCell => obj%GetCellToCellPointer()
  CALL OK(ASSOCIATED(cellToCell), "A to B: pointer is associated")
  CALL OK(SIZE(cellToCell) .EQ. 2_I4B, "A to B: size is cells of A")
  IF (SIZE(cellToCell) .EQ. 2_I4B) THEN
    CALL OK(ALL(cellToCell .EQ. expected), "A to B: cell map")
  END IF
  cellToCell => NULL()
END BLOCK

! Test 2: map from domain B to domain A after Deallocate
BLOCK
  INTEGER(I4B), PARAMETER :: expected(2) = [101, 205]

  CALL obj%DEALLOCATE()
  CALL obj%InitiateCellToCellData(domain1=domB, domain2=domA)
  cellToCell => obj%GetCellToCellPointer()
  CALL OK(SIZE(cellToCell) .EQ. 2_I4B, "B to A: size is cells of B")
  IF (SIZE(cellToCell) .EQ. 2_I4B) THEN
    CALL OK(ALL(cellToCell .EQ. expected), "B to A: cell map")
  END IF
  cellToCell => NULL()
END BLOCK

CALL obj%DEALLOCATE()
CALL domA%DEALLOCATE()
CALL domB%DEALLOCATE()
CALL fileA%DEALLOCATE()
CALL fileB%DEALLOCATE()
CALL DeleteFile("InitiateCellToCellData_test_1_a.h5")
CALL DeleteFile("InitiateCellToCellData_test_1_b.h5")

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

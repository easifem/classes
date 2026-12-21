!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Cell data of Nitsche conditions on several cell entities
!
! The mesh three_quads_three_surfaces.msh.txt has three Quadrangle4
! elements in a row. Each one is a surface entity of its own:
!
!   8 ------ 7 ------ 6 ------ 5
!   |   19   |   21   |   20   |
!   | surf 1 | surf 3 | surf 2 |
!   1 ------ 2 ------ 3 ------ 4
!
! The curves 1, 2 and 3 are the bottom edges of the elements 19, 21 and
! 20. The curves 4 and 5 are the right and the top edge of element 20.
!
! The tests use four boundaries:
!
! - the curves 1, 2 and 3: the facets are sorted by the entity of their
!   cell, so the cells are 19, 20 and 21,
! - the curves 4 and 5: both facets are in entity 2, the entities 1 and 3
!   are not present, and GetMinCellEntity gives 2,
! - the point 1: there are no facets, so there is no cell data,
! - the curves 1 and 5: entity 1 and 2 have one facet each.
!
! For each facet the test checks that the nodes of the local facet of the
! cell lie on the boundary, and that IsCellEntityPresent is false for
! entity 0, -1 and 4.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE MeshSelection_Class, ONLY: MeshSelection_
USE MSHFile_Class, ONLY: MSHFile_
USE NitscheBC_Class, ONLY: NitscheBC_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: h5name = "SetCellData_test_2.h5"
CHARACTER(*), PARAMETER :: meshname = &
                           "./meshdata/three_quads_three_surfaces.msh.txt"
TYPE(MSHFile_) :: msh
TYPE(HDF5File_) :: meshfile
TYPE(FEDomain_), TARGET :: dom
INTEGER(I4B) :: unitno

CALL e%SetQuietMode(math%yes)

CALL msh%Initiate(filename=meshname, status="OLD", action="READ")
CALL msh%OPEN()
CALL msh%READ()
CALL meshfile%Initiate(filename=h5name, mode="NEW")
CALL meshfile%SetOverwriteStat(.TRUE.)
CALL meshfile%OPEN()
CALL msh%Export(hdf5=meshfile, group="")
CALL msh%DEALLOCATE()
CALL dom%Initiate(meshfile, "")
CALL meshfile%DEALLOCATE()

! Test 1: one facet in each entity
CALL TestBC(label="curves 1, 2, 3", dim=1_I4B, meshID=[1, 2, 3], &
            cells=[19, 20, 21], cellEntity=[1, 2, 3, 4], &
            nodes=RESHAPE([1, 2, 3, 4, 2, 3], [2, 3]))

! Test 2: two facets in entity 2, no facet in entity 1
CALL TestBC(label="curves 4, 5", dim=1_I4B, meshID=[4, 5], &
            cells=[20, 20], cellEntity=[1, 1, 3], &
            nodes=RESHAPE([4, 5, 5, 6], [2, 2]))

! Test 3: no facets
CALL TestBC(label="point 1", dim=0_I4B, meshID=[1], &
            cells=[INTEGER(I4B) ::], cellEntity=[INTEGER(I4B) ::], &
            nodes=RESHAPE([INTEGER(I4B) ::], [2, 0]))

! Test 4: one facet in the entities 1 and 2
CALL TestBC(label="curves 1, 5", dim=1_I4B, meshID=[1, 5], &
            cells=[19, 20], cellEntity=[1, 2, 3], &
            nodes=RESHAPE([1, 2, 5, 6], [2, 2]))

CALL dom%DEALLOCATE()
OPEN (NEWUNIT=unitno, FILE=h5name, STATUS="OLD", ACTION="READ")
CLOSE (unitno, STATUS="DELETE")

CONTAINS

!----------------------------------------------------------------------------
!                                                                     TestBC
!----------------------------------------------------------------------------

! Test the cell data of a condition on the entities meshID of dimension dim
SUBROUTINE TestBC(label, dim, meshID, cells, cellEntity, nodes)
  CHARACTER(*), INTENT(IN) :: label
  INTEGER(I4B), INTENT(IN) :: dim, meshID(:)
  INTEGER(I4B), INTENT(IN) :: cells(:)
  !! wanted cell of each facet
  INTEGER(I4B), INTENT(IN) :: cellEntity(:)
  !! wanted start index of each entity
  INTEGER(I4B), INTENT(IN) :: nodes(:, :)
  !! wanted nodes of each facet, in the order of cells

  TYPE(MeshSelection_) :: boundary
  TYPE(NitscheBC_) :: bc
  CLASS(AbstractMesh_), POINTER :: cmesh
  INTEGER(I4B) :: ii, jj, tEntity, minEntity, found(8), tsize
  LOGICAL(LGT) :: isok, isThere

  CALL boundary%Initiate(isSelectionByMeshID=math%yes)
  CALL boundary%Add(dim=dim, meshID=meshID)
  CALL boundary%Set()
  CALL bc%Initiate(boundary=boundary, dom=dom)
  CALL bc%SetCellData()

  tEntity = MAX(SIZE(cellEntity) - 1, 0)
  minEntity = 0
  isok = .TRUE.
  DO ii = 1, tEntity
    isThere = cellEntity(ii + 1) .GT. cellEntity(ii)
    IF (isThere .AND. minEntity .EQ. 0) minEntity = ii
    isok = isok .AND. (bc%IsCellEntityPresent(ii) .EQV. isThere) &
           .AND. bc%GetStartIndex(ii) .EQ. cellEntity(ii) &
           .AND. bc%GetEndIndex(ii) .EQ. cellEntity(ii + 1) - 1
  END DO
  CALL OK(isok, label//": range of each entity")

  CALL OK(bc%GetMinCellEntity() .EQ. minEntity, label//": min entity")
  CALL OK(bc%GetMaxCellEntity() .EQ. tEntity, label//": max entity")
  CALL OK(.NOT. (bc%IsCellEntityPresent(0_I4B) .OR. &
                 bc%IsCellEntityPresent(-1_I4B) .OR. &
                 bc%IsCellEntityPresent(4_I4B)), &
          label//": entities that do not exist")

  isok = .TRUE.
  cmesh => dom%GetMeshPointer(dim=2_I4B)
  DO ii = 1, SIZE(cells)
    isok = isok .AND. bc%GetCellElem(ii) .EQ. cells(ii)
    CALL cmesh%GetFacetConnectivity_( &
      globalElement=bc%GetCellElem(ii), iface=bc%GetLocalFacetID(ii), &
      ans=found, tsize=tsize)
    isok = isok .AND. tsize .EQ. 2
    DO jj = 1, 2
      isok = isok .AND. ANY(found(1:2) .EQ. nodes(jj, ii))
    END DO
  END DO
  CALL OK(isok, label//": cells and facets")

  cmesh => NULL()
  CALL bc%DEALLOCATE()
  CALL boundary%DEALLOCATE()
END SUBROUTINE TestBC

END PROGRAM main

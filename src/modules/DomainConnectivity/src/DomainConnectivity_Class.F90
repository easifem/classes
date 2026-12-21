! This program is a part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
!
! This program is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! You should have received a copy of the GNU General Public License
! along with this program.  If not, see <https: //www.gnu.org/licenses/>
!

!> authors: Vikas Sharma, Ph. D.
! date: 12 Oct 2021
! summary: Domain connectivity class

MODULE DomainConnectivity_Class
USE AbstractDomain_Class, ONLY: AbstractDomain_
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE

! types of relation between two domains, not used yet, see issue #90
INTEGER(I4B), PUBLIC, PARAMETER :: pType = 1
INTEGER(I4B), PUBLIC, PARAMETER :: hType = 2
INTEGER(I4B), PUBLIC, PARAMETER :: rType = 3
INTEGER(I4B), PUBLIC, PARAMETER :: oversetType = 4

PUBLIC :: DomainConnectivity_
PUBLIC :: DomainConnectivityPointer_
PUBLIC :: DomainConnectivityDeallocate

!----------------------------------------------------------------------------
!                                                        FacetConnectivity_
!----------------------------------------------------------------------------

TYPE :: FacetConnectivity_
  INTEGER(I4B) :: facetID = 0
  !! global element number of facet element in facet mesh
  INTEGER(I4B) :: GlobalCellData(4, 2) = 0
  !! 1,1 --> Global element number of master cell
  !! 2,1 --> master cell's local facet number connected to facet-elem
  !! 3,1 --> master mesh dimension
  !! 4,1 --> master mesh entity number
  !! 1,2 --> Global element number of slave cell
  !! 2,2 --> slave cell's local facet number connected to facet-elem
  !! 3,2 --> slave mesh dimension
  !! 4,2 --> slave mesh entity number
END TYPE FacetConnectivity_

!----------------------------------------------------------------------------
!                                                       DomainConnectivity_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-12
! summary: Connectivity data between two meshes or two domains
!
! `DomainConnectivity_` links the entities of one mesh or domain to the
! entities of another. Call the `initiate...Data` methods to fill it.
! The object holds three kinds of data.
!
! 1. Node to node: `nodeToNode` maps a node of the first mesh to the
!    matching node of the second mesh.
! 2. Cell to cell: `cellToCell` maps a cell of the first mesh to the
!    matching cell of the second mesh.
! 3. Facet to cell: `facetToCell` stores, for each facet element, its
!    master cell and its slave cell.
!
! Domain 1 is the first mesh or domain, domain 2 is the second.
! A facet element lies between two cells. The master cell and the slave
! cell are those two cells.
!
! Use `Deallocate` to release the data.
!
! See also: [[obj_Deallocate]]

TYPE :: DomainConnectivity_
  PRIVATE
  LOGICAL(LGT), PUBLIC :: isFacetToCell = .FALSE.
  !! `.TRUE.` once `InitiateFacetToCellData` has filled `facetToCell`
  LOGICAL(LGT), PUBLIC :: isNodeToNode = .FALSE.
  !! `.TRUE.` once `InitiateNodeToNodeData` has filled `nodeToNode`
  LOGICAL(LGT), PUBLIC :: isCellToCell = .FALSE.
  !! `.TRUE.` once `InitiateCellToCellData` has filled `cellToCell`
  INTEGER(I4B), ALLOCATABLE :: nodeToNode(:)
  !! Node to node connectivity.
  !! Its size is the largest node number in domain 1 or mesh 1.
  !! `nodeToNode(i)` is the global node number in domain 2
  !! that matches the global node number `i` in domain 1.
  INTEGER(I4B), ALLOCATABLE :: cellToCell(:)
  !! Cell to cell connectivity.
  !! `cellToCell(ielem)` is the global cell number in domain 2
  !! that matches the global cell number `ielem` in domain 1.
  !! It is zero if no cell matches.
  INTEGER(I4B), ALLOCATABLE :: cellToCellExtraData(:, :)
  !! Extra data for `cellToCell`, with two rows.
  !! Row 1 is the dimension of the mesh that holds the matching cell.
  !! Row 2 is the entity number (mesh id) of the matching cell.
  !! Column `iel1` belongs to the cell `iel1` in domain 1.
  !! The matching cell in domain 2 is `cellToCell(iel1)`.
  TYPE(FacetConnectivity_), ALLOCATABLE :: facetToCell(:)
  !! Facet to cell data, one entry for each facet element
CONTAINS
  PRIVATE
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Deallocate data stored in the object
  FINAL :: obj_Final
  !! finalizer
  !
  ! @NodeMethods
  !
  PROCEDURE, PASS(obj) :: InitiateNodeToNodeData1 => &
    obj_InitiateNodeToNodeData1
  !! Fills `nodeToNode` from two meshes
  PROCEDURE, PASS(obj) :: InitiateNodeToNodeData2 => &
    obj_InitiateNodeToNodeData2
  !! Fills `nodeToNode` from two domains
  GENERIC, PUBLIC :: InitiateNodeToNodeData => &
    InitiateNodeToNodeData1, &
    InitiateNodeToNodeData2
  !! Fills `nodeToNode`
  PROCEDURE, PUBLIC, PASS(obj) :: GetNodeToNodePointer => &
    obj_GetNodeToNodePointer
  !! Returns a pointer to `nodeToNode`
  !
  ! @CellMethods
  !
  PROCEDURE, PASS(obj) :: InitiateCellToCellData1 => &
    obj_InitiateCellToCellData1
  !! Fills `cellToCell` from two meshes
  PROCEDURE, PASS(obj) :: InitiateCellToCellData2 => &
    obj_InitiateCellToCellData2
  !! Fills `cellToCell` from two domains
  GENERIC, PUBLIC :: InitiateCellToCellData => &
    InitiateCellToCellData1, &
    InitiateCellToCellData2
  !! Fills `cellToCell`
  PROCEDURE, PUBLIC, PASS(obj) :: GetCellToCellPointer => &
    obj_GetCellToCellPointer
  !! Returns a pointer to `cellToCell`
  PROCEDURE, PUBLIC, PASS(obj) :: GetDimEntityNum => &
    obj_GetDimEntityNum
  !! Returns the dimension and entity number of the cell of domain 2
  !! that matches a cell of domain 1.
  !
  ! @FacetMethods
  !
  PROCEDURE, PASS(obj) :: InitiateFacetToCellData1 => &
    obj_InitiateFacetToCellData1
  PROCEDURE, PASS(obj) :: InitiateFacetToCellData2 => &
    obj_InitiateFacetToCellData2
  PROCEDURE, PASS(obj) :: InitiateFacetToCellData3 => &
    obj_InitiateFacetToCellData3
  PROCEDURE, PASS(obj) :: InitiateFacetToCellData4 => &
    obj_InitiateFacetToCellData4
  !! Fills `facetToCell`
  GENERIC, PUBLIC :: InitiateFacetToCellData => &
    InitiateFacetToCellData1, &
    InitiateFacetToCellData2, &
    InitiateFacetToCellData3, &
    InitiateFacetToCellData4
  !! Fills `facetToCell`
  PROCEDURE, PASS(obj) :: MasterCellNumber1 => obj_MasterCellNumber1
  !! Returns the master cell number of one facet
  PROCEDURE, PASS(obj) :: MasterCellNumber2 => obj_MasterCellNumber2
  !! Returns the master cell numbers of a list of facets
  PROCEDURE, PASS(obj) :: MasterCellNumber3 => obj_MasterCellNumber3
  !! Returns the master cell numbers of all facets
  GENERIC, PUBLIC :: MasterCellNumber => &
    MasterCellNumber1, &
    MasterCellNumber2, &
    MasterCellNumber3
  PROCEDURE, PASS(obj) :: SlaveCellNumber1 => obj_SlaveCellNumber1
  !! Returns the slave cell number of one facet
  PROCEDURE, PASS(obj) :: SlaveCellNumber2 => obj_SlaveCellNumber2
  !! Returns the slave cell numbers of a list of facets
  PROCEDURE, PASS(obj) :: SlaveCellNumber3 => obj_SlaveCellNumber3
  !! Returns the slave cell numbers of all facets
  GENERIC, PUBLIC :: SlaveCellNumber => &
    SlaveCellNumber1, &
    SlaveCellNumber2, &
    SlaveCellNumber3
  !! Returns the slave cell numbers of facets
  PROCEDURE, PASS(obj) :: MasterFacetLocalID1 => obj_MasterFacetLocalID1
  !! Returns the local facet ID in the master cell of one facet
  PROCEDURE, PASS(obj) :: MasterFacetLocalID2 => obj_MasterFacetLocalID2
  !! Returns the local facet IDs in the master cells of a list of facets
  PROCEDURE, PASS(obj) :: MasterFacetLocalID3 => obj_MasterFacetLocalID3
  !! Returns the local facet IDs in the master cells of all facets
  GENERIC, PUBLIC :: MasterFacetLocalID => &
    MasterFacetLocalID1, &
    MasterFacetLocalID2, &
    MasterFacetLocalID3
  !! Returns the local facet IDs in master cells
  PROCEDURE, PASS(obj) :: SlaveFacetLocalID1 => obj_SlaveFacetLocalID1
  !! Returns the local facet ID in the slave cell of one facet
  PROCEDURE, PASS(obj) :: SlaveFacetLocalID2 => obj_SlaveFacetLocalID2
  !! Returns the local facet IDs in the slave cells of a list of facets
  PROCEDURE, PASS(obj) :: SlaveFacetLocalID3 => obj_SlaveFacetLocalID3
  !! Returns the local facet IDs in the slave cells of all facets
  GENERIC, PUBLIC :: SlaveFacetLocalID => &
    SlaveFacetLocalID1, &
    SlaveFacetLocalID2, &
    SlaveFacetLocalID3
  !! Returns the local facet IDs in slave cells
  PROCEDURE, PASS(obj) :: MasterDimTag1 => obj_MasterDimTag1
  !! Returns the dimension and entity number of the master cell of one facet
  PROCEDURE, PASS(obj) :: MasterDimTag2 => obj_MasterDimTag2
  !! Returns the dimension and entity number of master cells of a list
  PROCEDURE, PASS(obj) :: MasterDimTag3 => obj_MasterDimTag3
  !! Returns the dimension and entity number of master cells of all facets
  GENERIC, PUBLIC :: MasterDimTag => &
    MasterDimTag1, &
    MasterDimTag2, &
    MasterDimTag3
  !! Returns the dimension and entity number of master cells
  PROCEDURE, PASS(obj) :: SlaveDimTag1 => obj_SlaveDimTag1
  !! Returns the dimension and entity number of the slave cell of one facet
  PROCEDURE, PASS(obj) :: SlaveDimTag2 => obj_SlaveDimTag2
  !! Returns the dimension and entity number of slave cells of a list
  PROCEDURE, PASS(obj) :: SlaveDimTag3 => obj_SlaveDimTag3
  !! Returns the dimension and entity number of slave cells of all facets
  GENERIC, PUBLIC :: SlaveDimTag => &
    SlaveDimTag1, &
    SlaveDimTag2, &
    SlaveDimTag3
  !! Returns the dimension and entity number of slave cells
  PROCEDURE, PASS(obj) :: GlobalFacetID1 => obj_GlobalFacetID1
  !! Returns the global element number of one facet element
  PROCEDURE, PASS(obj) :: GlobalFacetID2 => obj_GlobalFacetID2
  !! Returns the global element numbers of a list of facet elements
  PROCEDURE, PASS(obj) :: GlobalFacetID3 => obj_GlobalFacetID3
  !! Returns the global element numbers of all facet elements
  GENERIC, PUBLIC :: GlobalFacetID => &
    GlobalFacetID1, &
    GlobalFacetID2, &
    GlobalFacetID3
  !! Returns the global element numbers of facet elements
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalFacet => &
    obj_GetTotalFacet
  !! Returns the number of facet elements in `facetToCell`
  PROCEDURE, PUBLIC, PASS(obj) :: DisplayFacetToCellData => &
    obj_DisplayFacetToCellData
  !! Displays the `facetToCell` data
END TYPE DomainConnectivity_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

TYPE :: DomainConnectivityPointer_
  CLASS(DomainConnectivity_), POINTER :: Ptr => NULL()
END TYPE DomainConnectivityPointer_

!----------------------------------------------------------------------------
!                                          Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-12
! summary: Deallocates the data stored in [[DomainConnectivity_]]
!
! This subroutine frees `facetToCell`, `nodeToNode`, `cellToCell` and
! `cellToCellExtraData`.
! It also sets `isFacetToCell`, `isNodeToNode` and `isCellToCell` to
! `.FALSE.`.
!
! You can initiate the object again after calling it.
!
! Changes:
!   - 2026-12-20: The routine also frees `cellToCellExtraData`.
!
! Examples
!
! - [test 1](|classes|DomainConnectivity/examples/Deallocate_test_1.F90)
!
! See also: [[obj_Deallocate2]], [[obj_Deallocate3]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(DomainConnectivity_), INTENT(INOUT) :: obj
    !! Domain connectivity object
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                               Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary: Deallocate a vector of [[DomainConnectivity_]]
!
! This subroutine deallocates the data of each element of `obj`.
! Then it deallocates `obj`.
! It does nothing if `obj` is not allocated.
!
! Examples
!
! - [test 1](|classes|DomainConnectivity/examples/Deallocate_test_1.F90)
!
! See also: [[obj_Deallocate]]

INTERFACE DomainConnectivityDeallocate
  MODULE SUBROUTINE obj_Deallocate2(obj)
    TYPE(DomainConnectivity_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! vector of domain connectivity objects
  END SUBROUTINE obj_Deallocate2
END INTERFACE DomainConnectivityDeallocate

!----------------------------------------------------------------------------
!                                               Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary: Deallocate a vector of [[DomainConnectivityPointer_]]
!
! For each element of `obj` with an associated pointer, this subroutine
! deallocates the data of the target and nullifies the pointer.
! Then it deallocates `obj`.
! It does nothing if `obj` is not allocated.
!
! @note
! The targets themselves stay allocated. This subroutine frees their
! data.
! @endnote
!
! Examples
!
! - [test 1](|classes|DomainConnectivity/examples/Deallocate_test_1.F90)
!
! See also: [[obj_Deallocate]]

INTERFACE DomainConnectivityDeallocate
  MODULE SUBROUTINE obj_Deallocate3(obj)
    TYPE(DomainConnectivityPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! vector of pointers to domain connectivity objects
  END SUBROUTINE obj_Deallocate3
END INTERFACE DomainConnectivityDeallocate

!----------------------------------------------------------------------------
!                                                  Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Finalizer of [[DomainConnectivity_]]
!
! The compiler calls this subroutine when an object goes out of scope.
! It deallocates the data of `obj`.
!
! See also: [[obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(DomainConnectivity_), INTENT(INOUT) :: obj
    !! domain connectivity object
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                          DisplayFacetToCellData@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-03-06
! summary: Display the facet to cell data
!
! This subroutine prints `msg`, a header line, and one line for each
! entry of `obj%facetToCell`.
! Each line holds the facet id and the cell data of the master and the
! slave cell.
!
! It prints nothing if `obj%facetToCell` is not allocated.
!
! Examples
!
! - [test 1](|classes|DomainConnectivity/examples/DisplayFacetToCellData_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_DisplayFacetToCellData(obj, msg, unitno)
    CLASS(DomainConnectivity_), INTENT(IN) :: obj
    !! domain connectivity object
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before the data
    INTEGER(I4B), INTENT(IN), OPTIONAL :: unitno
    !! unit number of the output file, passed to `Display`
  END SUBROUTINE obj_DisplayFacetToCellData
END INTERFACE

!----------------------------------------------------------------------------
!                                  InitiateNodeToNodeData@NodeToNodeMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-10
! summary: Generate node to node connectivity between two meshes
!
! This subroutine initiates `obj%nodeToNode` for the mesh of dimension
! `dim1` in `domain1` and the mesh of dimension `dim2` in `domain2`.
! The mesh of a dimension holds all entities of that dimension.
!
! Two nodes match when their coordinates are approximately equal.
! Then `obj%nodeToNode(i)` holds the global node number in `domain2`
! of the node that matches the node `i` of `domain1`.
! The value is zero when no node matches.
! Only the nodes of the two meshes are used. The other nodes of the
! domains have no match.
!
! In a debug build, the subroutine raises an error if a domain is not
! initiated, or if the bounding boxes of the two meshes do not overlap.
! It raises a warning if `obj%nodeToNode` is already initiated.
!
! @note
! The size of `obj%nodeToNode` is the largest node number of the mesh
! in `domain1`. The lower bound is 1.
! @endnote
!
! Changes:
!   - 2026-12-20: The routine uses only the nodes of the two meshes.
!     Before, it used all nodes of the domains in the overlap of the
!     bounding boxes, and it wrote past the end of `nodeToNode` for a
!     mesh of lower dimension.
!   - 2026-12-20: The routine raises errors and warnings only in a debug
!     build. Without an overlap, `nodeToNode` is zero.
!
! Examples
!
! - [test 2](|classes|DomainConnectivity/examples/InitiateNodeToNodeData_test_2.F90)
!
! See also: [[obj_InitiateNodeToNodeData2]], [[obj_GetNodeToNodePointer]]

INTERFACE
  MODULE SUBROUTINE obj_InitiateNodeToNodeData1(obj, domain1, domain2, &
                                               dim1, dim2)
    CLASS(DomainConnectivity_), INTENT(INOUT) :: obj
    !! Domain connectivity object.
    !! Its `nodeToNode` is initiated.
    CLASS(AbstractDomain_), INTENT(IN) :: domain1
    !! Primary domain. The index `i` of `nodeToNode(i)` is a global
    !! node number in `domain1`.
    CLASS(AbstractDomain_), INTENT(IN) :: domain2
    !! Secondary domain. The value `nodeToNode(i)` is a global
    !! node number in `domain2`.
    INTEGER(I4B), INTENT(IN) :: dim1
    !! dimension of mesh in domain1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! dimension of mesh in domain2
  END SUBROUTINE obj_InitiateNodeToNodeData1
END INTERFACE

!----------------------------------------------------------------------------
!                                         InitiateNodeToNodeData@NodeMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-10
! summary: Generate node to node connectivity between two domains
!
! This subroutine initiates `obj%nodeToNode` for the meshes of dimension
! `nsd` of `domain1` and `domain2`. A node of the mesh file that is in no
! element of dimension `nsd` has no match.
!
! Two nodes match when their coordinates are approximately equal.
! Then `obj%nodeToNode(i)` holds the global node number in `domain2`
! of the node that matches the node `i` of `domain1`.
! The value is zero when no node matches.
! If both domains are the same object, each node of the mesh maps to itself.
!
! In a debug build, the subroutine raises an error if a domain is not
! initiated, or if the bounding boxes of the two domains do not overlap.
! It raises a warning if `obj%nodeToNode` is already initiated.
!
! @note
! The size of `obj%nodeToNode` is the largest node number of the mesh of
! `domain1`. The lower bound is 1.
! @endnote
!
! Changes:
!   - 2026-12-20: The routine does not print progress messages. It raises
!     errors and warnings only in a debug build. Without an overlap,
!     `nodeToNode` is zero.
!   - 2026-12-20: The coordinates come from the meshes. Before, the map was
!     wrong if the node numbers had gaps.
!
! Examples
!
! - [test 1](|classes|DomainConnectivity/examples/InitiateNodeToNodeData_test_1.F90)
! - [test 3](|classes|DomainConnectivity/examples/InitiateNodeToNodeData_test_3.F90)
!   node numbers with gaps
!
! See also: [[obj_InitiateNodeToNodeData1]], [[obj_GetNodeToNodePointer]]

INTERFACE
  MODULE SUBROUTINE obj_InitiateNodeToNodeData2(obj, domain1, domain2)
    CLASS(DomainConnectivity_), INTENT(INOUT) :: obj
    !! Domain connectivity object.
    !! Its `nodeToNode` is initiated.
    CLASS(AbstractDomain_), INTENT(IN) :: domain1
    !! Primary domain. The index `i` of `nodeToNode(i)` is a global
    !! node number in `domain1`.
    CLASS(AbstractDomain_), INTENT(IN) :: domain2
    !! Secondary domain. The value `nodeToNode(i)` is a global
    !! node number in `domain2`.
  END SUBROUTINE obj_InitiateNodeToNodeData2
END INTERFACE

!----------------------------------------------------------------------------
!                                           GetNodeToNodePointer@NodeMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-10
! summary: Returns the node to node connectivity info
!
! This function returns a pointer to `obj%nodeToNode`.
! The pointer is not a copy, so do not change the values through it.
! The pointer is not associated if `nodeToNode` is not initiated.
!
! Returns:
!   ans : INTEGER(I4B) - pointer to `obj%nodeToNode`
!
! Examples
!
! - [test 1](|classes|DomainConnectivity/examples/InitiateNodeToNodeData_test_1.F90)
!
! See also: [[obj_InitiateNodeToNodeData1]], [[obj_InitiateNodeToNodeData2]]

INTERFACE
  MODULE FUNCTION obj_GetNodeToNodePointer(obj) RESULT(ans)
    CLASS(DomainConnectivity_), TARGET, INTENT(IN) :: obj
    !! domain connectivity object
    INTEGER(I4B), POINTER :: ans(:)
    !! pointer to `obj%nodeToNode`
  END FUNCTION obj_GetNodeToNodePointer
END INTERFACE

!----------------------------------------------------------------------------
!                                         InitiateCellToCellData@CellMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-10
! summary: Generate cell to cell connectivity between two meshes
!
! This subroutine initiates `obj%cellToCell` for the mesh of dimension
! `dim1` in `domain1` and the mesh of dimension `dim2` in `domain2`.
! The mesh of a dimension holds all entities of that dimension.
!
! Two cells match when they have the same topology and the same vertices.
! The order of the two cells can be different, for example `Triangle3`
! and `Triangle6`.
! `obj%cellToCell(iel)` is then the global element number in `domain2` of
! the cell that matches the cell `iel` of `domain1`. It is zero if no cell
! matches.
!
! The routine also stores `dim2` and the entity number of the matching
! cell. Use `GetDimEntityNum` to get them.
!
! The map of the nodes, `obj%nodeToNode`, gives the matching vertices. If
! it is not initiated, the routine calls `InitiateNodeToNodeData` with the
! same arguments.
!
! @note
! The size of `obj%cellToCell` is the largest element number of the mesh
! in `domain1`. The lower bound is 1.
! @endnote
!
! Changes:
!   - 2026-12-20: The routine is implemented. Before, it did nothing.
!
! Examples
!
! - [test 1](|classes|DomainConnectivity/examples/InitiateCellToCellData_test_1.F90)
!
! See also: [[obj_InitiateCellToCellData2]]

INTERFACE
  MODULE SUBROUTINE obj_InitiateCellToCellData1(obj, domain1, domain2, &
                                               dim1, dim2)
    CLASS(DomainConnectivity_), INTENT(INOUT) :: obj
    !! Domain connectivity object.
    !! Its `cellToCell` is initiated.
    CLASS(AbstractDomain_), INTENT(IN) :: domain1
    !! Primary domain. The index `i` of `cellToCell(i)` is a global
    !! element number in `domain1`.
    CLASS(AbstractDomain_), INTENT(IN) :: domain2
    !! Secondary domain. The value `cellToCell(i)` is a global
    !! element number in `domain2`.
    INTEGER(I4B), INTENT(IN) :: dim1
    !! dimension of mesh in domain1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! dimension of mesh in domain2
  END SUBROUTINE obj_InitiateCellToCellData1
END INTERFACE

!----------------------------------------------------------------------------
!                                         InitiateCellToCellData@CellMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-10
! summary: Generate cell to cell connectivity between two domains
!
! This subroutine maps each cell of `domain1` to a cell of `domain2` and
! stores the map in `obj%cellToCell`. A cell of dimension 1, 2 or 3 is
! mapped to a cell of the same dimension. Point elements are skipped.
!
! Two cells match when they have the same topology and the same vertices.
! The order of the two cells can be different, for example a domain of
! `Triangle3` and one of `Triangle6` elements of the same region.
!
! - `obj%cellToCell(iel)` is the global element number in `domain2`
!   of the cell that matches the cell `iel` of `domain1`.
! - The value is zero if no cell matches.
! - The size of `obj%cellToCell` is the largest element number of
!   `domain1`. The lower bound is 1.
!
! If `obj%nodeToNode` is not initiated, the routine calls
! `InitiateNodeToNodeData` with the same arguments.
!
! Changes:
!   - 2026-12-20: The routine is implemented. Before, it did nothing.
!
! Examples
!
! - [test 1](|classes|DomainConnectivity/examples/InitiateCellToCellData_test_1.F90)
!
! See also: [[obj_InitiateCellToCellData1]]

INTERFACE
  MODULE SUBROUTINE obj_InitiateCellToCellData2(obj, domain1, domain2)
    CLASS(DomainConnectivity_), INTENT(INOUT) :: obj
    !! Domain connectivity object.
    !! Its `cellToCell` is initiated.
    CLASS(AbstractDomain_), INTENT(IN) :: domain1
    !! Primary domain. The index `i` of `cellToCell(i)` is a global
    !! element number in `domain1`.
    CLASS(AbstractDomain_), INTENT(IN) :: domain2
    !! Secondary domain. The value `cellToCell(i)` is a global
    !! element number in `domain2`.
  END SUBROUTINE obj_InitiateCellToCellData2
END INTERFACE

!----------------------------------------------------------------------------
!                                           GetCellToCellPointer@CellMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-10
! summary: Returns a pointer to the cell-to-cell data
!
! This function returns a pointer to the `cellToCell` component of `obj`.
! Entry `ielem` holds the element number in domain 2 that matches
! element `ielem` of domain 1.
!
! The pointer is not a copy. Changing it changes `obj`.
!
! @note
! Call `InitiateCellToCellData` first. Otherwise the pointer is not
! associated.
! @endnote
!
! Examples
!
! - [test 1](|classes|DomainConnectivity/examples/InitiateCellToCellData_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetCellToCellPointer(obj) RESULT(ans)
    CLASS(DomainConnectivity_), TARGET, INTENT(IN) :: obj
    !! Domain connectivity data
    INTEGER(I4B), POINTER :: ans(:)
    !! pointer to `obj%cellToCell`
  END FUNCTION obj_GetCellToCellPointer
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetDimEntityNum@CellMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-10
! summary: Returns the dimension and entity number of the matching cell
!
! Takes a cell of domain 1 and returns two integers for the matching cell
! of domain 2.
!
! 1. `ans(1)` is the dimension of the cell.
! 2. `ans(2)` is the entity number (mesh id) of the cell.
!
! Both are zero if no cell matches.
!
! @note
! Call `InitiateCellToCellData` first. In a debug build, the routine
! raises an error if the data is not there or if `globalElement` is out
! of bounds.
! @endnote
!
! Changes:
!   - 2026-12-20: The function checks its input in a debug build, so it is
!     not pure anymore.
!
! Examples
!
! - [test 1](|classes|DomainConnectivity/examples/InitiateCellToCellData_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetDimEntityNum(obj, globalElement) RESULT(ans)
    CLASS(DomainConnectivity_), INTENT(IN) :: obj
    !! Domain connectivity data
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number in domain 1
    INTEGER(I4B) :: ans(2)
    !! dimension and entity number of the cell in domain 2
  END FUNCTION obj_GetDimEntityNum
END INTERFACE

!----------------------------------------------------------------------------
!                                       InitiateFacetToCellData@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-03-14
! summary: Finds the master or slave cell of each facet in a cell mesh
!
! For each element of `facetMesh`, this routine finds one cell of
! `cellMesh` that has the facet on its boundary. It stores the cell in
! the `facetToCell` data of `obj`.
!
! 1. If `isMaster` is true, the routine stores the cell as the master cell.
! 2. If `isMaster` is false, the routine stores the cell as the slave cell.
!
! Call the routine once with the mesh of the master cells and once with the
! mesh of the slave cells to fill both sides. Use the same `facetMesh` in
! both calls. A call changes only the data of its side.
!
! If `cellMesh` has no node-to-elements data, the routine builds it.
!
! @note
! `facetMesh` must be a boundary of `cellMesh`. Do not use this routine
! for an internal boundary. Use [[obj_InitiateFacetToCellData3]] instead.
! @endnote
!
! Changes:
!   - 2026-12-20: The second call fills the other side. Before, it did
!     nothing.
!   - 2026-12-20: The facet elements of `cellMesh` are not needed anymore.
!     The local facet comes from `FindFace` of the mesh.
!
! Examples
!
! - [test 1](|classes|DomainConnectivity/examples/InitiateFacetToCellData_test_1.F90)
! - [test 5](|classes|DomainConnectivity/examples/InitiateFacetToCellData_test_5.F90)
!   master and slave cells with two calls
!
! See also: [[obj_InitiateFacetToCellData2]]

INTERFACE
  MODULE SUBROUTINE obj_InitiateFacetToCellData1(obj, facetMesh, &
                                                cellMesh, dim, isMaster)
    CLASS(DomainConnectivity_), INTENT(INOUT) :: obj
    !! Domain connectivity data
    CLASS(AbstractMesh_), INTENT(INOUT) :: facetMesh
    !! Mesh of facet elements
    CLASS(AbstractMesh_), INTENT(INOUT) :: cellMesh
    !! Mesh of cell elements
    INTEGER(I4B), INTENT(IN) :: dim
    !! dimension of the cells; the entity of a cell is its mesh id
    LOGICAL(LGT), INTENT(IN) :: isMaster
    !! if true, `cellMesh` holds the master cells
    !! if false, `cellMesh` holds the slave cells
  END SUBROUTINE obj_InitiateFacetToCellData1
END INTERFACE

!----------------------------------------------------------------------------
!                                      InitiateFacetToCellData@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-12
! summary: Finds the master and slave cells of each facet in two domains
!
! For each element of `facetMesh`, this routine finds a master cell in
! `masterDomain` and a slave cell in `slaveDomain`. It stores both in the
! `facetToCell` data of `obj`.
!
! The cells come from the mesh of `masterDomain` and `slaveDomain` whose
! dimension is one more than the dimension of `facetMesh`.
! If `obj%isFacetToCell` is true, the routine does nothing.
!
! @note
! `facetMesh` must be a boundary of both domains. It cannot be an
! internal boundary. The dimension of `facetMesh` must be less than the
! spatial dimension of `masterDomain`.
! @endnote
!
! Changes:
!   - 2026-12-20: The facet elements of the cell mesh are not needed
!     anymore. The local facet comes from `FindFace` of the mesh.
!
! Examples
!
! - [test 2](|classes|DomainConnectivity/examples/InitiateFacetToCellData_test_2.F90)
!
! See also: [[obj_InitiateFacetToCellData1]]

INTERFACE
  MODULE SUBROUTINE obj_InitiateFacetToCellData2(obj, facetMesh, &
                                                masterDomain, slaveDomain)
    CLASS(DomainConnectivity_), INTENT(INOUT) :: obj
    !! Mesh connectivity data
    CLASS(AbstractMesh_), INTENT(INOUT) :: facetMesh
    !! Mesh of facet elements
    CLASS(AbstractDomain_), INTENT(INOUT) :: masterDomain
    !! Domain of master elements
    CLASS(AbstractDomain_), INTENT(INOUT) :: slaveDomain
    !! Domain of slave elements
  END SUBROUTINE obj_InitiateFacetToCellData2
END INTERFACE

!----------------------------------------------------------------------------
!                                       InitiateFacetToCellData@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-03-14
! summary: Finds all cells of each facet in one cell mesh
!
! For each element of `facetMesh`, this routine finds every cell of
! `cellMesh` that has the facet on its boundary. It stores up to two
! cells per facet in the `facetToCell` data of `obj`.
! The first cell found is the master cell. The second is the slave cell.
!
! The facet may lie inside `cellMesh`, so it can have two cells.
! If `obj%isFacetToCell` is true, the routine does nothing.
!
! @note
! In a debug build, the routine raises an error if a facet has its nodes
! in `cellMesh` but no cell, or if a facet has more than two cells.
! @endnote
!
! Changes:
!   - 2026-12-20: The routine sets `isFacetToCell`, so that a second call
!     does nothing. Before, it stopped with a runtime error.
!   - 2026-12-20: The facet elements of the cell mesh are not needed
!     anymore. The local facet comes from `FindFace` of the mesh.
!
! Examples
!
! - [test 3](|classes|DomainConnectivity/examples/InitiateFacetToCellData_test_3.F90)
! - [test 5](|classes|DomainConnectivity/examples/InitiateFacetToCellData_test_5.F90)
!   second call
!
! See also: [[obj_InitiateFacetToCellData1]]

INTERFACE
  MODULE SUBROUTINE obj_InitiateFacetToCellData3(obj, facetMesh, &
                                                cellMesh, dim)
    CLASS(DomainConnectivity_), INTENT(INOUT) :: obj
    !! Domain connectivity data
    CLASS(AbstractMesh_), INTENT(INOUT) :: facetMesh
    !! Mesh of facet elements
    CLASS(AbstractMesh_), INTENT(INOUT) :: cellMesh
    !! Mesh of cell elements
    INTEGER(I4B), INTENT(IN) :: dim
    !! dimension of the cells; the entity of a cell is its mesh id
  END SUBROUTINE obj_InitiateFacetToCellData3
END INTERFACE

!----------------------------------------------------------------------------
!                                       InitiateFacetToCellData@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-03-14
! summary: Finds all cells of each facet in one domain
!
! For each element of `facetMesh`, this routine finds every cell of
! `cellDomain` that has the facet on its boundary. It stores up to two
! cells per facet in the `facetToCell` data of `obj`.
! The first cell found is the master cell. The second is the slave cell.
!
! The cells come from the mesh of `cellDomain` whose dimension is one
! more than the dimension of `facetMesh`.
! The facet may be an internal boundary, so it can have two cells.
! If `obj%isFacetToCell` is true, the routine does nothing.
!
! @note
! The dimension of `facetMesh` must be less than the spatial dimension
! of `cellDomain`. In a debug build, a facet that has its nodes in the
! cell mesh but no cell gives a warning. A facet with more than two cells
! gives an error.
! @endnote
!
! Changes:
!   - 2026-12-20: The routine sets `isFacetToCell`, so that a second call
!     does nothing. Before, it stopped with a runtime error.
!   - 2026-12-20: The facet elements of the cell mesh are not needed
!     anymore. The local facet comes from `FindFace` of the mesh.
!
! Examples
!
! - [test 4](|classes|DomainConnectivity/examples/InitiateFacetToCellData_test_4.F90)
! - [test 5](|classes|DomainConnectivity/examples/InitiateFacetToCellData_test_5.F90)
!   second call, elements of order 2, point facets
!
! See also: [[obj_InitiateFacetToCellData3]]

INTERFACE
  MODULE SUBROUTINE obj_InitiateFacetToCellData4(obj, facetMesh, cellDomain)
    CLASS(DomainConnectivity_), INTENT(INOUT) :: obj
    !! Domain connectivity data
    CLASS(AbstractMesh_), INTENT(INOUT) :: facetMesh
    !! Mesh of facet elements
    CLASS(AbstractDomain_), INTENT(INOUT) :: cellDomain
    !! Domain of cell elements
  END SUBROUTINE obj_InitiateFacetToCellData4
END INTERFACE

!----------------------------------------------------------------------------
!                                                    CellNumber@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-12
! summary: Returns the master cell number of a facet element
!
! Returns the global number of the master cell of one facet element.
! The result is zero if the facet has no master cell.
!
! @note
! `localElement` is the position of the facet in the `facetToCell` data.
! It follows the order of the facet mesh used to initiate `obj`.
! @endnote
!
! Examples
!
! - [test 1](|classes|DomainConnectivity/examples/MasterCellNumber_test_1.F90)
!
! See also: [[obj_MasterCellNumber2]], [[obj_MasterCellNumber3]]

INTERFACE
  MODULE PURE FUNCTION obj_MasterCellNumber1(obj, localElement) RESULT(ans)
    CLASS(DomainConnectivity_), INTENT(IN) :: obj
    !! Domain connectivity data
    INTEGER(I4B), INTENT(IN) :: localElement
    !! position of the facet element, from 1 to the number of facets
    INTEGER(I4B) :: ans
    !! global number of the master cell
  END FUNCTION obj_MasterCellNumber1
END INTERFACE

!----------------------------------------------------------------------------
!                                                    CellNumber@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-12
! summary: Returns the master cell numbers of a list of facet elements
!
! Returns the global number of the master cell for each facet in
! `localElement`. An entry is zero if that facet has no master cell.
!
! Examples
!
! - [test 1](|classes|DomainConnectivity/examples/MasterCellNumber_test_1.F90)
!
! See also: [[obj_MasterCellNumber1]]

INTERFACE
  MODULE PURE FUNCTION obj_MasterCellNumber2(obj, localElement) RESULT(ans)
    CLASS(DomainConnectivity_), INTENT(IN) :: obj
    !! Domain connectivity data
    INTEGER(I4B), INTENT(IN) :: localElement(:)
    !! positions of the facet elements, as in [[obj_MasterCellNumber1]]
    INTEGER(I4B) :: ans(SIZE(localElement))
    !! global numbers of the master cells
  END FUNCTION obj_MasterCellNumber2
END INTERFACE

!----------------------------------------------------------------------------
!                                                    CellNumber@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-12
! summary: Returns the master cell numbers of all facet elements
!
! Returns the global number of the master cell of every facet, in the
! order of the `facetToCell` data. An entry is zero if that facet has no
! master cell. If the facet data is not allocated, the result has
! size zero.
!
! Examples
!
! - [test 1](|classes|DomainConnectivity/examples/MasterCellNumber_test_1.F90)
!
! See also: [[obj_MasterCellNumber1]]

INTERFACE
  MODULE PURE FUNCTION obj_MasterCellNumber3(obj) RESULT(ans)
    CLASS(DomainConnectivity_), INTENT(IN) :: obj
    !! Domain connectivity data
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! global numbers of the master cells, one per facet
  END FUNCTION obj_MasterCellNumber3
END INTERFACE

!----------------------------------------------------------------------------
!                                                    CellNumber@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-12
! summary: Returns the slave cell number of a facet element
!
! Returns the global number of the slave cell of one facet element.
! The result is zero if the facet has no slave cell.
!
! @note
! `localElement` is the position of the facet in the `facetToCell` data.
! It follows the order of the facet mesh used to initiate `obj`.
! @endnote
!
! Examples
!
! - [test 1](|classes|DomainConnectivity/examples/SlaveCellNumber_test_1.F90)
!
! See also: [[obj_MasterCellNumber1]]

INTERFACE
  MODULE PURE FUNCTION obj_SlaveCellNumber1(obj, localElement) RESULT(ans)
    CLASS(DomainConnectivity_), INTENT(IN) :: obj
    !! Domain connectivity data
    INTEGER(I4B), INTENT(IN) :: localElement
    !! position of the facet element, from 1 to the number of facets
    INTEGER(I4B) :: ans
    !! global number of the slave cell
  END FUNCTION obj_SlaveCellNumber1
END INTERFACE

!----------------------------------------------------------------------------
!                                                    CellNumber@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-12
! summary: Returns the slave cell numbers of a list of facet elements
!
! Returns the global number of the slave cell of each facet element
! in `localElement`. An entry is zero if that facet has no slave cell.
!
! @note
! Each entry of `localElement` is a position in the `facetToCell` data.
! It follows the order of the facet mesh used to initiate `obj`.
! @endnote
!
! Examples
!
! - [test 1](|classes|DomainConnectivity/examples/SlaveCellNumber_test_1.F90)
!
! See also: [[obj_SlaveCellNumber1]]

INTERFACE
  MODULE PURE FUNCTION obj_SlaveCellNumber2(obj, localElement) RESULT(ans)
    CLASS(DomainConnectivity_), INTENT(IN) :: obj
    !! Domain connectivity data
    INTEGER(I4B), INTENT(IN) :: localElement(:)
    !! positions of the facet elements, each from 1 to the number of facets
    INTEGER(I4B) :: ans(SIZE(localElement))
    !! global numbers of the slave cells, one per entry of `localElement`
  END FUNCTION obj_SlaveCellNumber2
END INTERFACE

!----------------------------------------------------------------------------
!                                                    CellNumber@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-12
! summary: Returns the slave cell numbers of all facet elements
!
! Returns the global number of the slave cell of every facet element.
! An entry is zero if that facet has no slave cell.
! The result is empty if `obj` has no `facetToCell` data.
!
! Examples
!
! - [test 1](|classes|DomainConnectivity/examples/SlaveCellNumber_test_1.F90)
!
! See also: [[obj_SlaveCellNumber1]]

INTERFACE
  MODULE PURE FUNCTION obj_SlaveCellNumber3(obj) RESULT(ans)
    CLASS(DomainConnectivity_), INTENT(IN) :: obj
    !! Domain connectivity data
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! global numbers of the slave cells, one per facet element
  END FUNCTION obj_SlaveCellNumber3
END INTERFACE

!----------------------------------------------------------------------------
!                                          MasterFacetLocalID@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-12
! summary: Returns the local facet ID of a facet element in its master cell
!
! Returns the local ID of the face of the master cell that touches one
! facet element. The local ID counts the faces of the master cell.
!
! @note
! `localElement` is the position of the facet in the `facetToCell` data.
! It follows the order of the facet mesh used to initiate `obj`.
! @endnote
!
! Examples
!
! - [test 1](|classes|DomainConnectivity/examples/MasterFacetLocalID_test_1.F90)
!
! See also: [[obj_MasterFacetLocalID2]], [[obj_MasterFacetLocalID3]]

INTERFACE
  MODULE PURE FUNCTION obj_MasterFacetLocalID1(obj, localElement) RESULT(ans)
    CLASS(DomainConnectivity_), INTENT(IN) :: obj
    !! Domain connectivity data
    INTEGER(I4B), INTENT(IN) :: localElement
    !! position of the facet element, from 1 to the number of facets
    INTEGER(I4B) :: ans
    !! local facet ID in the master cell
  END FUNCTION obj_MasterFacetLocalID1
END INTERFACE

!----------------------------------------------------------------------------
!                                           MasterFacetLocalID@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-12
! summary: Returns the local facet IDs of a list of facet elements
!
! Returns the local ID of the face of the master cell that touches each
! facet element in `localElement`.
!
! @note
! Each entry of `localElement` is a position in the `facetToCell` data.
! It follows the order of the facet mesh used to initiate `obj`.
! @endnote
!
! Examples
!
! - [test 1](|classes|DomainConnectivity/examples/MasterFacetLocalID_test_1.F90)
!
! See also: [[obj_MasterFacetLocalID1]]

INTERFACE
  MODULE PURE FUNCTION obj_MasterFacetLocalID2(obj, localElement) RESULT(ans)
    CLASS(DomainConnectivity_), INTENT(IN) :: obj
    !! Domain connectivity data
    INTEGER(I4B), INTENT(IN) :: localElement(:)
    !! positions of the facet elements, each from 1 to the number of facets
    INTEGER(I4B) :: ans(SIZE(localElement))
    !! local facet IDs in the master cells, one per entry of `localElement`
  END FUNCTION obj_MasterFacetLocalID2
END INTERFACE

!----------------------------------------------------------------------------
!                                           MasterFacetLocalID@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-12
! summary: Returns the local facet IDs of all facet elements
!
! Returns the local ID of the face of the master cell that touches each
! facet element. The result is empty if `obj` has no `facetToCell` data.
!
! Examples
!
! - [test 1](|classes|DomainConnectivity/examples/MasterFacetLocalID_test_1.F90)
!
! See also: [[obj_MasterFacetLocalID1]]

INTERFACE
  MODULE PURE FUNCTION obj_MasterFacetLocalID3(obj) RESULT(ans)
    CLASS(DomainConnectivity_), INTENT(IN) :: obj
    !! Domain connectivity data
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! local facet IDs in the master cells, one per facet element
  END FUNCTION obj_MasterFacetLocalID3
END INTERFACE

!----------------------------------------------------------------------------
!                                          SlaveFacetLocalID@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-12
! summary: Returns the local facet ID of a facet element in its slave cell
!
! Returns the local ID of the face of the slave cell that touches one
! facet element. The local ID counts the faces of the slave cell.
!
! @note
! `localElement` is the position of the facet in the `facetToCell` data.
! It follows the order of the facet mesh used to initiate `obj`.
! @endnote
!
! Examples
!
! - [test 1](|classes|DomainConnectivity/examples/SlaveFacetLocalID_test_1.F90)
!
! See also: [[obj_SlaveFacetLocalID2]], [[obj_SlaveFacetLocalID3]]

INTERFACE
  MODULE PURE FUNCTION obj_SlaveFacetLocalID1(obj, localElement) RESULT(ans)
    CLASS(DomainConnectivity_), INTENT(IN) :: obj
    !! Domain connectivity data
    INTEGER(I4B), INTENT(IN) :: localElement
    !! position of the facet element, from 1 to the number of facets
    INTEGER(I4B) :: ans
    !! local facet ID in the slave cell
  END FUNCTION obj_SlaveFacetLocalID1
END INTERFACE

!----------------------------------------------------------------------------
!                                           SlaveFacetLocalID@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-12
! summary: Returns the local facet IDs of a list of facet elements
!
! Returns the local ID of the face of the slave cell that touches each
! facet element in `localElement`.
!
! @note
! Each entry of `localElement` is a position in the `facetToCell` data.
! It follows the order of the facet mesh used to initiate `obj`.
! @endnote
!
! Examples
!
! - [test 1](|classes|DomainConnectivity/examples/SlaveFacetLocalID_test_1.F90)
!
! See also: [[obj_SlaveFacetLocalID1]]

INTERFACE
  MODULE PURE FUNCTION obj_SlaveFacetLocalID2(obj, localElement) RESULT(ans)
    CLASS(DomainConnectivity_), INTENT(IN) :: obj
    !! Domain connectivity data
    INTEGER(I4B), INTENT(IN) :: localElement(:)
    !! positions of the facet elements, each from 1 to the number of facets
    INTEGER(I4B) :: ans(SIZE(localElement))
    !! local facet IDs in the slave cells, one per entry of `localElement`
  END FUNCTION obj_SlaveFacetLocalID2
END INTERFACE

!----------------------------------------------------------------------------
!                                           SlaveFacetLocalID@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-12
! summary: Returns the local facet IDs of all facet elements
!
! Returns the local ID of the face of the slave cell that touches each
! facet element. The result is empty if `obj` has no `facetToCell` data.
!
! Examples
!
! - [test 1](|classes|DomainConnectivity/examples/SlaveFacetLocalID_test_1.F90)
!
! See also: [[obj_SlaveFacetLocalID1]]

INTERFACE
  MODULE PURE FUNCTION obj_SlaveFacetLocalID3(obj) RESULT(ans)
    CLASS(DomainConnectivity_), INTENT(IN) :: obj
    !! Domain connectivity data
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! local facet IDs in the slave cells, one per facet element
  END FUNCTION obj_SlaveFacetLocalID3
END INTERFACE

!----------------------------------------------------------------------------
!                                                  MasterDimTag@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-12
! summary: Returns the dimension and entity number of the master cell
!
! Returns the dimension and the entity number of the master cell of one
! facet element. The entity number identifies the geometric entity that
! holds the cell.
!
! @note
! `localElement` is the position of the facet in the `facetToCell` data.
! It follows the order of the facet mesh used to initiate `obj`.
! @endnote
!
! Examples
!
! - [test 1](|classes|DomainConnectivity/examples/MasterDimTag_test_1.F90)
!
! See also: [[obj_MasterDimTag2]], [[obj_MasterDimTag3]]

INTERFACE
  MODULE PURE FUNCTION obj_MasterDimTag1(obj, localElement) RESULT(ans)
    CLASS(DomainConnectivity_), INTENT(IN) :: obj
    !! Domain connectivity data
    INTEGER(I4B), INTENT(IN) :: localElement
    !! position of the facet element, from 1 to the number of facets
    INTEGER(I4B) :: ans(2)
    !! `ans(1)` is the dimension, `ans(2)` is the entity number
  END FUNCTION obj_MasterDimTag1
END INTERFACE

!----------------------------------------------------------------------------
!                                           MasterDimTag@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-12
! summary: Returns the dimension and entity number of master cells
!
! Returns the dimension and the entity number of the master cell of each
! facet element in `localElement`. Column `ii` of the result belongs to
! `localElement(ii)`.
!
! @note
! Each entry of `localElement` is a position in the `facetToCell` data.
! It follows the order of the facet mesh used to initiate `obj`.
! @endnote
!
! Examples
!
! - [test 1](|classes|DomainConnectivity/examples/MasterDimTag_test_1.F90)
!
! See also: [[obj_MasterDimTag1]]

INTERFACE
  MODULE PURE FUNCTION obj_MasterDimTag2(obj, localElement) RESULT(ans)
    CLASS(DomainConnectivity_), INTENT(IN) :: obj
    !! Domain connectivity data
    INTEGER(I4B), INTENT(IN) :: localElement(:)
    !! positions of the facet elements, each from 1 to the number of facets
    INTEGER(I4B) :: ans(2, SIZE(localElement))
    !! row 1 is the dimension, row 2 is the entity number
  END FUNCTION obj_MasterDimTag2
END INTERFACE

!----------------------------------------------------------------------------
!                                           MasterDimTag@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-12
! summary: Returns the dimension and entity number of all master cells
!
! Returns the dimension and the entity number of the master cell of
! every facet element. The facets keep the order of `facetToCell`.
!
! If `isTranspose` is `.FALSE.`, the result has shape `[2, n]`.
! Column `ii` belongs to facet `ii`.
! If `isTranspose` is `.TRUE.`, the result has shape `[n, 2]`.
! Row `ii` belongs to facet `ii`.
!
! Here `n` is the number of facets. If `obj` holds no facet data, the
! result has shape `[0, 0]`.
!
! Examples
!
! - [test 1](|classes|DomainConnectivity/examples/MasterDimTag_test_1.F90)
!
! See also: [[obj_MasterDimTag1]], [[obj_MasterDimTag2]]

INTERFACE
  MODULE PURE FUNCTION obj_MasterDimTag3(obj, isTranspose) RESULT(ans)
    CLASS(DomainConnectivity_), INTENT(IN) :: obj
    !! Domain connectivity data
    LOGICAL(LGT), INTENT(IN) :: isTranspose
    !! `.FALSE.` gives shape `[2, n]`, `.TRUE.` gives shape `[n, 2]`
    INTEGER(I4B), ALLOCATABLE :: ans(:, :)
    !! the dimension and the entity number, as set by `isTranspose`
  END FUNCTION obj_MasterDimTag3
END INTERFACE

!----------------------------------------------------------------------------
!                                                  SlaveDimTag@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-12
! summary: Returns the dimension and entity number of the slave cell
!
! Returns the dimension and the entity number of the slave cell of one
! facet element. The entity number identifies the geometric entity that
! holds the cell.
!
! @note
! `localElement` is the position of the facet in the `facetToCell` data.
! It follows the order of the facet mesh used to initiate `obj`.
! @endnote
!
! Examples
!
! - [test 1](|classes|DomainConnectivity/examples/SlaveDimTag_test_1.F90)
!
! See also: [[obj_SlaveDimTag2]], [[obj_SlaveDimTag3]]

INTERFACE
  MODULE PURE FUNCTION obj_SlaveDimTag1(obj, localElement) RESULT(ans)
    CLASS(DomainConnectivity_), INTENT(IN) :: obj
    !! Domain connectivity data
    INTEGER(I4B), INTENT(IN) :: localElement
    !! position of the facet element, from 1 to the number of facets
    INTEGER(I4B) :: ans(2)
    !! `ans(1)` is the dimension, `ans(2)` is the entity number
  END FUNCTION obj_SlaveDimTag1
END INTERFACE

!----------------------------------------------------------------------------
!                                           SlaveDimTag@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-12
! summary: Returns the dimension and entity number of slave cells
!
! Returns the dimension and the entity number of the slave cell of each
! facet element in `localElement`. Column `ii` of the result belongs to
! `localElement(ii)`.
!
! @note
! Each entry of `localElement` is a position in the `facetToCell` data.
! It follows the order of the facet mesh used to initiate `obj`.
! @endnote
!
! Examples
!
! - [test 1](|classes|DomainConnectivity/examples/SlaveDimTag_test_1.F90)
!
! See also: [[obj_SlaveDimTag1]]

INTERFACE
  MODULE PURE FUNCTION obj_SlaveDimTag2(obj, localElement) RESULT(ans)
    CLASS(DomainConnectivity_), INTENT(IN) :: obj
    !! Domain connectivity data
    INTEGER(I4B), INTENT(IN) :: localElement(:)
    !! positions of the facet elements, each from 1 to the number of facets
    INTEGER(I4B) :: ans(2, SIZE(localElement))
    !! row 1 is the dimension, row 2 is the entity number
  END FUNCTION obj_SlaveDimTag2
END INTERFACE

!----------------------------------------------------------------------------
!                                           SlaveDimTag@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-12
! summary: Returns the dimension and entity number of all slave cells
!
! Returns the dimension and the entity number of the slave cell of
! every facet element. The facets keep the order of `facetToCell`.
!
! If `isTranspose` is `.FALSE.`, the result has shape `[2, n]`.
! Column `ii` belongs to facet `ii`.
! If `isTranspose` is `.TRUE.`, the result has shape `[n, 2]`.
! Row `ii` belongs to facet `ii`.
!
! Here `n` is the number of facets. If `obj` holds no facet data, the
! result has shape `[0, 0]`.
!
! Examples
!
! - [test 1](|classes|DomainConnectivity/examples/SlaveDimTag_test_1.F90)
!
! See also: [[obj_SlaveDimTag1]], [[obj_SlaveDimTag2]]

INTERFACE
  MODULE PURE FUNCTION obj_SlaveDimTag3(obj, isTranspose) RESULT(ans)
    CLASS(DomainConnectivity_), INTENT(IN) :: obj
    !! Domain connectivity data
    LOGICAL(LGT), INTENT(IN) :: isTranspose
    !! `.FALSE.` gives shape `[2, n]`, `.TRUE.` gives shape `[n, 2]`
    INTEGER(I4B), ALLOCATABLE :: ans(:, :)
    !! the dimension and the entity number, as set by `isTranspose`
  END FUNCTION obj_SlaveDimTag3
END INTERFACE

!----------------------------------------------------------------------------
!                                                GlobalFacetID@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-12
! summary: Returns the global element number of a facet element
!
! Returns the global element number of one facet element in the facet
! mesh. `localElement` is the facet position in the `facetToCell` data.
!
! Examples
!
! - [test 1](|classes|DomainConnectivity/examples/GlobalFacetID_test_1.F90)
!
! See also: [[obj_GlobalFacetID2]], [[obj_GlobalFacetID3]]

INTERFACE
  MODULE PURE FUNCTION obj_GlobalFacetID1(obj, localElement) RESULT(ans)
    CLASS(DomainConnectivity_), INTENT(IN) :: obj
    !! Domain connectivity data
    INTEGER(I4B), INTENT(IN) :: localElement
    !! position of the facet element, from 1 to the number of facets
    INTEGER(I4B) :: ans
    !! global element number of the facet element in the facet mesh
  END FUNCTION obj_GlobalFacetID1
END INTERFACE

!----------------------------------------------------------------------------
!                                           GlobalFacetID@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-12
! summary: Returns the global element numbers of a list of facet elements
!
! Returns the global element number in the facet mesh of each facet in
! `localElement`. Entry `ii` of the result belongs to `localElement(ii)`.
!
! Examples
!
! - [test 1](|classes|DomainConnectivity/examples/GlobalFacetID_test_1.F90)
!
! See also: [[obj_GlobalFacetID1]], [[obj_GlobalFacetID3]]

INTERFACE
  MODULE PURE FUNCTION obj_GlobalFacetID2(obj, localElement) RESULT(ans)
    CLASS(DomainConnectivity_), INTENT(IN) :: obj
    !! Domain connectivity data
    INTEGER(I4B), INTENT(IN) :: localElement(:)
    !! positions of the facet elements, each from 1 to the number of facets
    INTEGER(I4B) :: ans(SIZE(localElement))
    !! global element numbers of the facet elements in the facet mesh
  END FUNCTION obj_GlobalFacetID2
END INTERFACE

!----------------------------------------------------------------------------
!                                           GlobalFacetID@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-12
! summary: Returns the global element numbers of all facet elements
!
! Returns the global element number in the facet mesh of every facet
! element. Entry `ii` belongs to the facet at position `ii` in the
! `facetToCell` data. If `obj` holds no facet data, the result has
! size 0.
!
! Examples
!
! - [test 1](|classes|DomainConnectivity/examples/GlobalFacetID_test_1.F90)
!
! See also: [[obj_GlobalFacetID1]], [[obj_GlobalFacetID2]]

INTERFACE
  MODULE PURE FUNCTION obj_GlobalFacetID3(obj) RESULT(ans)
    CLASS(DomainConnectivity_), INTENT(IN) :: obj
    !! Domain connectivity data
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! global element numbers of the facet elements in the facet mesh
  END FUNCTION obj_GlobalFacetID3
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetTotalFacet@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the number of facet elements in the connectivity data
!
! Returns the number of entries in the `facetToCell` data.
! It returns 0 if `obj` holds no facet data.
!
! Examples
!
! - [test 1](|classes|DomainConnectivity/examples/GetTotalFacet_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_GetTotalFacet(obj) RESULT(ans)
    CLASS(DomainConnectivity_), INTENT(IN) :: obj
    !! Domain connectivity data
    INTEGER(I4B) :: ans
    !! number of facet elements
  END FUNCTION obj_GetTotalFacet
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE DomainConnectivity_Class

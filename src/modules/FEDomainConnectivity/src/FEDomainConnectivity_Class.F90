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
! date: 2024-04-08
! summary: FEDomain connectivity class

MODULE FEDomainConnectivity_Class
USE AbstractDomain_Class, ONLY: AbstractDomain_
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT

IMPLICIT NONE

PRIVATE

PUBLIC :: FEDomainConnectivity_
PUBLIC :: FEDomainConnectivityPointer_
PUBLIC :: FEDomainConnectivityDeallocate

!----------------------------------------------------------------------------
!                                                        FacetConnectivity_
!----------------------------------------------------------------------------

TYPE :: FacetConnectivity_
  INTEGER(I4B) :: facetID = 0
  !! global element number of the facet element in the facet mesh
  INTEGER(I4B) :: GlobalCellData(4, 2) = 0
  !! data of the master cell (column 1) and the slave cell (column 2).
  !! Row 1 is the global element number of the cell.
  !! Row 2 is the local facet number of the cell that touches the facet.
  !! Row 3 is the dimension of the mesh that holds the cell.
  !! Row 4 is the entity number of the mesh that holds the cell.
END TYPE FacetConnectivity_

!----------------------------------------------------------------------------
!                                                       FEDomainConnectivity_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-31
! summary: Stores connectivity maps between two domains or two meshes
!
! The object can hold three kinds of maps.
!
! 1. A node to node map, `nodeToNode`. It pairs each node of the first
!    domain with the node of the second domain at the same position.
! 2. A cell to cell map, `cellToCell`. It pairs each cell of the first
!    domain with the cell of the second domain in the same region.
! 3. A facet to cell map, `facetToCell`. It gives the master and slave
!    cells that share a facet element.
!
! Build the maps with `InitiateNodeToNodeData`, `InitiateCellToCellData`
! and `InitiateFacetToCellData`. Read them with the `Get...` methods.
! The flags `isNodeToNode`, `isCellToCell` and `isFacetToCell` tell which
! maps exist. Call `DEALLOCATE` to remove all the data.
!
! @note
! An object holds the node map and the cell map of one pair of domains or
! meshes only. Call `DEALLOCATE` before you use it for another pair.
! @endnote
!
!{!pages/docs-api/FEDomainConnectivity/FEDomainConnectivity_.md!}

TYPE :: FEDomainConnectivity_
  PRIVATE
  LOGICAL(LGT), PUBLIC :: isFacetToCell = .FALSE.
  !! true if the facet to cell data `facetToCell` exists
  LOGICAL(LGT), PUBLIC :: isNodeToNode = .FALSE.
  !! true if the node to node map `nodeToNode` exists
  LOGICAL(LGT), PUBLIC :: isCellToCell = .FALSE.
  !! true if the cell to cell map `cellToCell` exists
  INTEGER(I4B), ALLOCATABLE :: nodeToNode(:)
  !! node to node map
  !! Its size is the largest node number of the first domain or mesh.
  !! `nodeToNode(i)` is the node number in the second domain or mesh
  !! for node `i` of the first one. It is 0 if there is no such node.
  INTEGER(I4B), ALLOCATABLE :: cellToCell(:)
  !! cell to cell map
  !! `cellToCell(ielem)` is the global element number in the second
  !! domain or mesh for the cell with local number `ielem` in the first
  !! one. It is 0 if there is no such cell.
  INTEGER(I4B), ALLOCATABLE :: cellToCellExtraData(:, :)
  !! extra data for each mapped cell
  !! Column `iel1` belongs to the cell with local number `iel1` of the
  !! first domain.
  !! Row 1 is the dimension of the cell `cellToCell(iel1)`.
  !! Row 2 is the entity number (mesh id) of that cell.
  TYPE(FacetConnectivity_), ALLOCATABLE :: facetToCell(:)
  !! facet to cell data, one entry for each facet element

CONTAINS
  PRIVATE

  ! CONSTRUCTOR:
  ! @ConstructorMethods

  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate1
  !! deallocates the data stored in the object

  FINAL :: obj_Final
  !! finalizer

  ! SET:
  ! @NodeMethods

  PROCEDURE, PASS(obj) :: InitiateNodeToNodeData1 => &
    obj_InitiateNodeToNodeData1
  !! builds `nodeToNode` between two domains

  PROCEDURE, PASS(obj) :: InitiateNodeToNodeData2 => &
    obj_InitiateNodeToNodeData2
  !! builds `nodeToNode` between two meshes

  GENERIC, PUBLIC :: InitiateNodeToNodeData => &
    InitiateNodeToNodeData1, InitiateNodeToNodeData2
  !! builds `nodeToNode` between two domains or two meshes

  PROCEDURE, PUBLIC, PASS(obj) :: GetNodeToNodePointer => &
    obj_GetNodeToNodePointer
  !! returns a pointer to `nodeToNode`

  ! SET:
  ! @CellMethods

  PROCEDURE, PASS(obj) :: obj_InitiateCellToCellData1
  !! builds `cellToCell` between two domains

  PROCEDURE, PASS(obj) :: obj_InitiateCellToCellData2
  !! builds `cellToCell` between two meshes

  GENERIC, PUBLIC :: InitiateCellToCellData => &
    obj_InitiateCellToCellData1, obj_InitiateCellToCellData2
  !! builds `cellToCell` between two domains or two meshes

  PROCEDURE, PUBLIC, PASS(obj) :: GetCellToCellPointer => &
    obj_GetCellToCellPointer
  !! returns a pointer to `cellToCell`

  PROCEDURE, PUBLIC, PASS(obj) :: GetDimEntityNum => &
    obj_GetDimEntityNum
  !! returns the dimension and entity number of the mesh that holds
  !! the mapped cell in the second domain

  ! SET:
  ! @FacetMethods

  PROCEDURE, PASS(obj) :: obj_InitiateFacetToCellData1
  !! builds `facetToCell` from one cell mesh, facets on its boundary
  PROCEDURE, PASS(obj) :: obj_InitiateFacetToCellData2
  !! builds `facetToCell` from a master and a slave domain
  PROCEDURE, PASS(obj) :: obj_InitiateFacetToCellData3
  !! builds `facetToCell` from one cell mesh, facets may be internal
  PROCEDURE, PASS(obj) :: obj_InitiateFacetToCellData4
  !! builds `facetToCell` from one cell domain
  GENERIC, PUBLIC :: InitiateFacetToCellData => &
    obj_InitiateFacetToCellData1, &
    obj_InitiateFacetToCellData2, &
    obj_InitiateFacetToCellData3, &
    obj_InitiateFacetToCellData4
  !! builds the facet to cell data `facetToCell`

  PROCEDURE, PASS(obj) :: MasterCellNumber1 => obj_MasterCellNumber1
  !! returns the master cell number of one facet element
  PROCEDURE, PASS(obj) :: MasterCellNumber2 => obj_MasterCellNumber2
  !! returns the master cell numbers of a list of facet elements
  PROCEDURE, PASS(obj) :: MasterCellNumber3 => obj_MasterCellNumber3
  !! returns the master cell numbers of all facet elements
  GENERIC, PUBLIC :: MasterCellNumber => &
    MasterCellNumber1, &
    MasterCellNumber2, &
    MasterCellNumber3
  !! returns master cell numbers of facet elements

  PROCEDURE, PUBLIC, PASS(obj) :: GetMasterCellNumber => &
    obj_GetMasterCellNumber
  !! copies the master cell numbers of all facets into an array

  PROCEDURE, PUBLIC, PASS(obj) :: GetSlaveCellNumber => &
    obj_GetSlaveCellNumber
  !! copies the slave cell numbers of all facets into an array

  PROCEDURE, PASS(obj) :: SlaveCellNumber1 => obj_SlaveCellNumber1
  !! returns the slave cell number of one facet element
  PROCEDURE, PASS(obj) :: SlaveCellNumber2 => obj_SlaveCellNumber2
  !! returns the slave cell numbers of a list of facet elements
  PROCEDURE, PASS(obj) :: SlaveCellNumber3 => obj_SlaveCellNumber3
  !! returns the slave cell numbers of all facet elements
  GENERIC, PUBLIC :: SlaveCellNumber => &
    SlaveCellNumber1, &
    SlaveCellNumber2, &
    SlaveCellNumber3
  !! returns slave cell numbers of facet elements

  PROCEDURE, PASS(obj) :: MasterFacetLocalID1 => obj_MasterFacetLocalID1
  !! returns the local facet ID in the master cell of one facet
  PROCEDURE, PASS(obj) :: MasterFacetLocalID2 => obj_MasterFacetLocalID2
  !! returns the local facet IDs in the master cells of a list of facets
  PROCEDURE, PASS(obj) :: MasterFacetLocalID3 => obj_MasterFacetLocalID3
  !! returns the local facet IDs in the master cells of all facets
  GENERIC, PUBLIC :: MasterFacetLocalID => &
    MasterFacetLocalID1, &
    MasterFacetLocalID2, &
    MasterFacetLocalID3
  !! returns local facet IDs in master cells

  PROCEDURE, PUBLIC, PASS(obj) :: GetMasterFacetLocalID => &
    obj_GetMasterFacetLocalID
  !! copies the local facet IDs in the master cells into an array

  PROCEDURE, PASS(obj) :: SlaveFacetLocalID1 => obj_SlaveFacetLocalID1
  !! returns the local facet ID in the slave cell of one facet
  PROCEDURE, PASS(obj) :: SlaveFacetLocalID2 => obj_SlaveFacetLocalID2
  !! returns the local facet IDs in the slave cells of a list of facets
  PROCEDURE, PASS(obj) :: SlaveFacetLocalID3 => obj_SlaveFacetLocalID3
  !! returns the local facet IDs in the slave cells of all facets
  GENERIC, PUBLIC :: SlaveFacetLocalID => &
    SlaveFacetLocalID1, &
    SlaveFacetLocalID2, &
    SlaveFacetLocalID3
  !! returns local facet IDs in slave cells

  PROCEDURE, PUBLIC, PASS(obj) :: GetSlaveFacetLocalID => &
    obj_GetSlaveFacetLocalID
  !! copies the local facet IDs in the slave cells into an array

  PROCEDURE, PASS(obj) :: MasterDimTag1 => obj_MasterDimTag1
  !! returns the dim and entity number of the master cell of one facet
  PROCEDURE, PASS(obj) :: MasterDimTag2 => obj_MasterDimTag2
  !! returns the dim and entity number of the master cells of facets
  PROCEDURE, PASS(obj) :: MasterDimTag3 => obj_MasterDimTag3
  !! returns the dim and entity number of the master cells of all facets
  GENERIC, PUBLIC :: MasterDimTag => &
    MasterDimTag1, &
    MasterDimTag2, &
    MasterDimTag3
  !! returns the dim and entity number of master cells

  PROCEDURE, PUBLIC, PASS(obj) :: GetMasterDimTag => obj_GetMasterDimTag
  !! copies the dim and entity number of the master cells into an array

  PROCEDURE, PASS(obj) :: SlaveDimTag1 => obj_SlaveDimTag1
  !! returns the dim and entity number of the slave cell of one facet
  PROCEDURE, PASS(obj) :: SlaveDimTag2 => obj_SlaveDimTag2
  !! returns the dim and entity number of the slave cells of facets
  PROCEDURE, PASS(obj) :: SlaveDimTag3 => obj_SlaveDimTag3
  !! returns the dim and entity number of the slave cells of all facets
  GENERIC, PUBLIC :: SlaveDimTag => &
    SlaveDimTag1, &
    SlaveDimTag2, &
    SlaveDimTag3
  !! returns the dim and entity number of slave cells

  PROCEDURE, PUBLIC, PASS(obj) :: GetSlaveDimTag => obj_GetSlaveDimTag
  !! copies the dim and entity number of the slave cells into an array

  PROCEDURE, PRIVATE, PASS(obj) :: GlobalFacetID1 => obj_GlobalFacetID1
  !! returns the global ID of one facet element
  PROCEDURE, PRIVATE, PASS(obj) :: GlobalFacetID2 => obj_GlobalFacetID2
  !! returns the global IDs of a list of facet elements
  PROCEDURE, PRIVATE, PASS(obj) :: GlobalFacetID3 => obj_GlobalFacetID3
  !! returns the global IDs of all facet elements
  GENERIC, PUBLIC :: GlobalFacetID => &
    GlobalFacetID1, &
    GlobalFacetID2, &
    GlobalFacetID3
  !! returns global IDs of facet elements

  PROCEDURE, PUBLIC, PASS(obj) :: GetGlobalFacetID => obj_GetGlobalFacetID
  !! copies the global IDs of all facet elements into an array

  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalFacet => obj_GetTotalFacet
  !! returns the number of facet elements in `facetToCell`

  PROCEDURE, PUBLIC, PASS(obj) :: DisplayFacetToCellData => &
    obj_DisplayFacetToCellData
  !! displays the facet to cell data

END TYPE FEDomainConnectivity_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

TYPE :: FEDomainConnectivityPointer_
  CLASS(FEDomainConnectivity_), POINTER :: Ptr => NULL()
  !! pointer to a `FEDomainConnectivity_` object
END TYPE FEDomainConnectivityPointer_

!----------------------------------------------------------------------------
!                                          Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-08
! summary: Deallocates the data stored in [[FEDomainConnectivity_]]
!
! Frees the arrays `nodeToNode`, `cellToCell`, `cellToCellExtraData` and
! `facetToCell`. It also sets `isFacetToCell`, `isNodeToNode` and
! `isCellToCell` to `.FALSE.`.
!
! After this call you can initiate the maps again.
!
! Changes:
!   - 2026-12-20: The routine also frees `cellToCellExtraData`.
!
! Examples
!
! - [test 1](|classes|FEDomainConnectivity/examples/Deallocate_test_1.F90)
!
! See also: [[FEDomainConnectivityDeallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate1(obj)
    CLASS(FEDomainConnectivity_), INTENT(INOUT) :: obj
    !! connectivity object to clear
  END SUBROUTINE obj_Deallocate1
END INTERFACE

!----------------------------------------------------------------------------
!                                               Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary: Deallocates a vector of [[FEDomainConnectivity_]]
!
! Clears each element of `obj` with `DEALLOCATE`, then frees `obj`.
! Does nothing if `obj` is not allocated.
!
! Examples
!
! - [test 1](|classes|FEDomainConnectivity/examples/Deallocate_test_1.F90)
!
! See also: [[FEDomainConnectivity_:DEALLOCATE]]

INTERFACE FEDomainConnectivityDeallocate
  MODULE SUBROUTINE obj_Deallocate2(obj)
    TYPE(FEDomainConnectivity_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! vector of connectivity objects, freed on return
  END SUBROUTINE obj_Deallocate2
END INTERFACE FEDomainConnectivityDeallocate

!----------------------------------------------------------------------------
!                                               Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary: Deallocates a vector of [[FEDomainConnectivityPointer_]]
!
! For each element of `obj`, clears the object its pointer points to
! and nullifies the pointer. Then it frees `obj`.
! Does nothing if `obj` is not allocated.
!
! Examples
!
! - [test 1](|classes|FEDomainConnectivity/examples/Deallocate_test_1.F90)
!
! See also: [[FEDomainConnectivity_:DEALLOCATE]]

INTERFACE FEDomainConnectivityDeallocate
  MODULE SUBROUTINE obj_Deallocate3(obj)
    TYPE(FEDomainConnectivityPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! vector of pointers to connectivity objects, freed on return
  END SUBROUTINE obj_Deallocate3
END INTERFACE FEDomainConnectivityDeallocate

!----------------------------------------------------------------------------
!                                                  Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Finalizer of [[FEDomainConnectivity_]]
!
! Frees the data of `obj` when the object goes out of scope.
! It calls `DEALLOCATE`. You do not need to call it yourself.
!
! See also: [[FEDomainConnectivity_:DEALLOCATE]]

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(FEDomainConnectivity_), INTENT(INOUT) :: obj
    !! connectivity object to finalize
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                          DisplayFacetToCellData@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-08
! summary: Displays the facet to cell data of the object
!
! Writes `msg`, then says whether `facetToCell` holds data.
! If it holds no data, the routine stops there.
!
! Otherwise it writes a header line and one line per facet. Each line
! has the facet ID, followed by the master and slave cell data.
!
! Examples
!
! - [test 1](|classes|FEDomainConnectivity/examples/DisplayFacetToCellData_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_DisplayFacetToCellData(obj, msg, unitno)
    CLASS(FEDomainConnectivity_), INTENT(IN) :: obj
    !! connectivity object to display
    CHARACTER(*), INTENT(IN) :: msg
    !! message written first
    INTEGER(I4B), INTENT(IN), OPTIONAL :: unitno
    !! unit number of the output file; default is the screen
  END SUBROUTINE obj_DisplayFacetToCellData
END INTERFACE

!----------------------------------------------------------------------------
!                                         InitiateNodeToNodeData@NodeMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-10
! summary: Generates the node to node map between two domains
!
! Fills `obj%nodeToNode`. For each node `i` of `domain1`,
! `obj%nodeToNode(i)` is the node number in `domain2` at the same
! position. The array has one entry for each node number up to the
! largest node number of `domain1`.
!
! The routine looks at nodes in the region where the bounding
! boxes of the two domains overlap. It pairs two nodes when their
! coordinates are equal. An entry stays 0 when `domain2` has no such node.
!
! @note
! The map covers the mesh of dimension `nsd` of each domain. A node of the
! mesh file that is in no element of dimension `nsd` has no match.
! @endnote
!
! @note
! If `obj%isNodeToNode` is true, the routine does nothing.
! Call `DEALLOCATE` first to build the map again, also for another pair of
! domains.
! @endnote
!
! Changes:
!   - 2026-12-20: The coordinates come from the meshes. Before, the map was
!     wrong if the node numbers had gaps.
!
! Examples
!
! - [test 1](|classes|FEDomainConnectivity/examples/InitiateNodeToNodeData_test_1.F90)
! - [test 3](|classes|FEDomainConnectivity/examples/InitiateNodeToNodeData_test_3.F90)
!   node numbers with gaps
!
! See also: [[FEDomainConnectivity_:GetNodeToNodePointer]]

INTERFACE
  MODULE SUBROUTINE obj_InitiateNodeToNodeData1(obj, domain1, domain2)
    CLASS(FEDomainConnectivity_), INTENT(INOUT) :: obj
    !! connectivity object to fill
    CLASS(AbstractDomain_), INTENT(INOUT) :: domain1
    !! primary domain; its node numbers index `nodeToNode`
    CLASS(AbstractDomain_), INTENT(INOUT) :: domain2
    !! secondary domain; the values of `nodeToNode` are its node numbers
  END SUBROUTINE obj_InitiateNodeToNodeData1
END INTERFACE

!----------------------------------------------------------------------------
!                                         InitiateNodeToNodeData@NodeMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-09
! summary: Generates the node to node map between two meshes
!
! Fills `obj%nodeToNode`. For each node `i` of `mesh1`,
! `obj%nodeToNode(i)` is the node number in `mesh2` at the same
! position. The array has one entry for each node number up to the
! largest node number of `mesh1`.
!
! The routine looks at nodes in the region where the bounding
! boxes of the two meshes overlap. It pairs two nodes when their
! coordinates are equal. An entry stays 0 when `mesh2` has no such node.
!
! @note
! If `obj%isNodeToNode` is true, the routine does nothing.
! Call `DEALLOCATE` first to build the map again, also for another pair of
! meshes.
! @endnote
!
! Examples
!
! - [test 2](|classes|FEDomainConnectivity/examples/InitiateNodeToNodeData_test_2.F90)
!
! See also: [[FEDomainConnectivity_:GetNodeToNodePointer]]

INTERFACE
  MODULE SUBROUTINE obj_InitiateNodeToNodeData2(obj, mesh1, mesh2)
    CLASS(FEDomainConnectivity_), INTENT(INOUT) :: obj
    !! connectivity object to fill
    CLASS(AbstractMesh_), INTENT(INOUT) :: mesh1
    !! primary mesh; its node numbers index `nodeToNode`
    CLASS(AbstractMesh_), INTENT(INOUT) :: mesh2
    !! secondary mesh; the values of `nodeToNode` are its node numbers
  END SUBROUTINE obj_InitiateNodeToNodeData2
END INTERFACE

!----------------------------------------------------------------------------
!                                           getNodeToNodePointer@NodeMethods
!----------------------------------------------------------------------------
!> author: Vikas Sharma, Ph. D.
! date: 2021-11-10
! summary: Returns a pointer to the node to node map
!
! Returns a pointer to `obj%nodeToNode`. The pointer does not copy the
! data, so it stays valid while `obj` keeps the array.
!
! The pointer is not associated if the map does not exist.
!
! @warning
! Do not use the pointer after `DEALLOCATE`.
! @endwarning
!
! Changes:
!   - 2026-12-20: The pointer is null if the map does not exist. Before,
!     it pointed to an array that was not allocated.
!
! Returns:
!   ans : INTEGER(I4B), POINTER - the array `obj%nodeToNode`
!
! Examples
!
! - [test 1](|classes|FEDomainConnectivity/examples/InitiateNodeToNodeData_test_1.F90)
! - [test 2](|classes|FEDomainConnectivity/examples/InitiateNodeToNodeData_test_2.F90)
!
! See also: [[FEDomainConnectivity_:InitiateNodeToNodeData]]

INTERFACE
  MODULE FUNCTION obj_GetNodeToNodePointer(obj) RESULT(ans)
    CLASS(FEDomainConnectivity_), TARGET, INTENT(IN) :: obj
    !! connectivity object that holds the map
    INTEGER(I4B), POINTER :: ans(:)
    !! pointer to `obj%nodeToNode`
  END FUNCTION obj_GetNodeToNodePointer
END INTERFACE

!----------------------------------------------------------------------------
!                                        InitiateCellToCellData@CellMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-10
! summary: Generates the cell to cell map between two domains
!
! Fills `obj%cellToCell`. For the cell with local number `iel` in
! `domain1`, `obj%cellToCell(iel)` is the global element number of the
! cell of `domain2` that covers the same region. The map covers the cells
! of the highest dimension of `domain1`.
!
! The routine first maps the nodes of `domain1` to nodes of `domain2`. It
! keeps the node map if `obj%isNodeToNode` is already true, so that map
! must be of the same pair. A debug build raises an error if the size of
! the node map is not the largest node number of `domain1`. The routine then
! looks for a cell of `domain2` with the same topology and the same vertices.
!
! The routine also stores the dimension and the entity number of the
! mapped cell. Use `GetDimEntityNum` to get them.
!
! The array has one entry for each cell of `domain1`. An entry is 0
! when the cell is not active or `domain2` has no matching cell.
!
! @note
! The two domains must cover the same region with one to one matching
! cells of the same shape. The element order may differ, for example
! `Triangle3` cells in one domain and `Triangle6` cells in the other.
! @endnote
!
! @note
! If `obj%isCellToCell` is true, the routine does nothing.
! Call `DEALLOCATE` first to build the map again.
! @endnote
!
! Changes:
!   - 2026-12-20: The routine compares only the vertices of two cells of the
!     same topology, and it stores the dimension and the entity number of
!     the mapped cell. It checks the size of the node map in a debug
!     build.
!   - 2026-12-20: The routine skips the cells of `domain1` that are not
!     active, like the routine for two meshes.
!
! Examples
!
! - [test 1](|classes|FEDomainConnectivity/examples/InitiateCellToCellData_test_1.F90)
! - [test 3](|classes|FEDomainConnectivity/examples/InitiateCellToCellData_test_3.F90)
!   inactive cells, extra data, node map of another pair
!
! See also: [[FEDomainConnectivity_:InitiateNodeToNodeData]]

INTERFACE
  MODULE SUBROUTINE obj_InitiateCellToCellData1(obj, domain1, domain2)
    CLASS(FEDomainConnectivity_), INTENT(INOUT) :: obj
    !! connectivity object to fill
    CLASS(AbstractDomain_), INTENT(INOUT) :: domain1
    !! primary domain; its local cell numbers index `cellToCell`
    CLASS(AbstractDomain_), INTENT(INOUT) :: domain2
    !! secondary domain; `cellToCell` holds its global element numbers
  END SUBROUTINE obj_InitiateCellToCellData1
END INTERFACE

!----------------------------------------------------------------------------
!                                        InitiateCellToCellData@CellMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-10
! summary: Generates the cell to cell map between two meshes
!
! Fills `obj%cellToCell`. For the active cell with local number `iel`
! in `mesh1`, `obj%cellToCell(iel)` is the global element number of the
! cell of `mesh2` that covers the same region.
!
! The routine first maps the nodes of `mesh1` to nodes of `mesh2`. It
! keeps the node map if `obj%isNodeToNode` is already true, so that map
! must be of the same pair. A debug build raises an error if the size of
! the node map is not the largest node number of `mesh1`. The routine then
! looks for a cell of `mesh2` with the same topology and the same vertices.
!
! The routine also stores the dimension and the entity number of the
! mapped cell. Use `GetDimEntityNum` to get them.
!
! The array has one entry for each cell of `mesh1`. An entry is 0
! when the cell is not active or `mesh2` has no matching cell.
!
! @note
! The two meshes must cover the same region with one to one matching
! cells of the same shape. The element order may differ, for example
! `Triangle3` cells in one mesh and `Triangle6` cells in the other.
! @endnote
!
! @note
! If `obj%isCellToCell` is true, the routine does nothing.
! Call `DEALLOCATE` first to build the map again.
! @endnote
!
! Changes:
!   - 2026-12-20: The routine compares only the vertices of two cells of the
!     same topology, and it stores the dimension and the entity number of
!     the mapped cell. It checks the size of the node map in a debug
!     build.
!
! Examples
!
! - [test 2](|classes|FEDomainConnectivity/examples/InitiateCellToCellData_test_2.F90)
! - [test 3](|classes|FEDomainConnectivity/examples/InitiateCellToCellData_test_3.F90)
!   inactive cells, extra data, node map of another pair
!
! See also: [[FEDomainConnectivity_:InitiateNodeToNodeData]]

INTERFACE
  MODULE SUBROUTINE obj_InitiateCellToCellData2(obj, mesh1, mesh2)
    CLASS(FEDomainConnectivity_), INTENT(INOUT) :: obj
    !! connectivity object to fill
    CLASS(AbstractMesh_), INTENT(INOUT) :: mesh1
    !! primary mesh; its local cell numbers index `cellToCell`
    CLASS(AbstractMesh_), INTENT(INOUT) :: mesh2
    !! secondary mesh; `cellToCell` holds its global element numbers
  END SUBROUTINE obj_InitiateCellToCellData2
END INTERFACE

!----------------------------------------------------------------------------
!                                           getCellToCellPointer@CellMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-10
! summary: Returns a pointer to the cell to cell map
!
! Returns a pointer to `obj%cellToCell`. The pointer does not copy the
! data, so it stays valid while `obj` keeps the array.
!
! The pointer is not associated if the map does not exist.
!
! @warning
! Do not use the pointer after `DEALLOCATE`.
! @endwarning
!
! Changes:
!   - 2026-12-20: The pointer is null if the map does not exist. Before,
!     it pointed to an array that was not allocated.
!
! Returns:
!   ans : INTEGER(I4B), POINTER - the array `obj%cellToCell`
!
! Examples
!
! - [test 1](|classes|FEDomainConnectivity/examples/InitiateCellToCellData_test_1.F90)
! - [test 2](|classes|FEDomainConnectivity/examples/InitiateCellToCellData_test_2.F90)
!
! See also: [[FEDomainConnectivity_:InitiateCellToCellData]]

INTERFACE
  MODULE FUNCTION obj_GetCellToCellPointer(obj) RESULT(ans)
    CLASS(FEDomainConnectivity_), TARGET, INTENT(IN) :: obj
    !! connectivity object that holds the map
    INTEGER(I4B), POINTER :: ans(:)
    !! pointer to `obj%cellToCell`
  END FUNCTION obj_GetCellToCellPointer
END INTERFACE

!----------------------------------------------------------------------------
!                                                getDimEntityNum@CellMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-10
! summary: Returns the dimension and entity number of a mapped cell
!
! Returns two integers for the cell of the second domain that is mapped to
! the cell with local number `localElement` of the first domain. The first
! value is the dimension of the mapped cell. The second value is its entity
! number (mesh id). Both are 0 if there is no mapped cell.
!
! @note
! Call `InitiateCellToCellData` first. In a debug build, the routine raises
! an error if the data is not there or if `localElement` is out of bounds.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - `[dim, entityNum]`, size 2
!
! Changes:
!   - 2026-12-20: `InitiateCellToCellData` fills the data. The argument is
!     a local cell number, like the index of `cellToCell`. The function
!     checks its input in a debug build, so it is not pure anymore.
!
! Examples
!
! - [test 3](|classes|FEDomainConnectivity/examples/InitiateCellToCellData_test_3.F90)
!
! See also: [[FEDomainConnectivity_:GetCellToCellPointer]]

INTERFACE
  MODULE FUNCTION obj_GetDimEntityNum(obj, localElement) RESULT(ans)
    CLASS(FEDomainConnectivity_), INTENT(IN) :: obj
    !! connectivity object that holds the data
    INTEGER(I4B), INTENT(IN) :: localElement
    !! local cell number in the first domain
    INTEGER(I4B) :: ans(2)
    !! dimension and entity number of the mapped cell
  END FUNCTION obj_GetDimEntityNum
END INTERFACE

!----------------------------------------------------------------------------
!                                       InitiateFacetToCellData@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-03-14
! summary: Generates the facet to cell data from one cell mesh
!
! Fills `obj%facetToCell` for the facet elements of `facetFEMesh`,
! using the cells of `cellFEMesh`. Use this routine when `facetFEMesh`
! lies on the boundary of `cellFEMesh`. Do not use it for an internal
! boundary.
!
! Call the routine once for the master cells and once for the slave cells
! to fill both sides. Use the same `facetFEMesh` in both calls. A call
! changes only the data of its side.
!
! The routine uses [[DomainConnectivity_Class:obj_InitiateFacetToCellData1]].
!
! Changes:
!   - 2026-12-20: The routine is implemented. Before, it did nothing.
!   - 2026-12-20: There is no argument `entityNum` anymore. A mesh holds all
!     entities of its dimension, and the entity comes from the cell.
!
! Examples
!
! - [test 1](|classes|FEDomainConnectivity/examples/InitiateFacetToCellData_test_1.F90)
!
! See also: [[FEDomainConnectivity_:InitiateFacetToCellData]]

INTERFACE
  MODULE SUBROUTINE obj_InitiateFacetToCellData1(obj, facetFEMesh, &
                                                 cellFEMesh, dim, isMaster)
    CLASS(FEDomainConnectivity_), INTENT(INOUT) :: obj
    !! connectivity object to fill
    CLASS(AbstractMesh_), INTENT(INOUT) :: facetFEMesh
    !! mesh of facet elements
    CLASS(AbstractMesh_), INTENT(INOUT) :: cellFEMesh
    !! mesh of cell elements
    INTEGER(I4B), INTENT(IN) :: dim
    !! dimension of `cellFEMesh`
    LOGICAL(LGT), INTENT(IN) :: isMaster
    !! if true, the cells of `cellFEMesh` are master cells
    !! if false, they are slave cells
  END SUBROUTINE obj_InitiateFacetToCellData1
END INTERFACE

!----------------------------------------------------------------------------
!                                      InitiateFacetToCellData@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-08
! summary: Generates the facet to cell data from a master and a slave domain
!
! Fills `obj%facetToCell` for the facet elements of `facetFEMesh`.
! It finds the master cell in `masterFEDomain` and the slave cell in
! `slaveFEDomain`.
!
! Use this routine when `facetFEMesh` lies on the boundary of both
! domains. It cannot represent an internal boundary.
!
! The cells come from the meshes of the domains whose dimension is one more
! than the dimension of `facetFEMesh`.
! If `obj%isFacetToCell` is true, the routine does nothing.
!
! The routine uses [[DomainConnectivity_Class:obj_InitiateFacetToCellData2]].
!
! Changes:
!   - 2026-12-20: The routine is implemented. Before, it did nothing.
!
! Examples
!
! - [test 1](|classes|FEDomainConnectivity/examples/InitiateFacetToCellData_test_1.F90)
!
! See also: [[FEDomainConnectivity_:InitiateFacetToCellData]]

INTERFACE
  MODULE SUBROUTINE obj_InitiateFacetToCellData2(obj, facetFEMesh, &
                                                 masterFEDomain, &
                                                 slaveFEDomain)
    CLASS(FEDomainConnectivity_), INTENT(INOUT) :: obj
    !! connectivity object to fill
    CLASS(AbstractMesh_), INTENT(INOUT) :: facetFEMesh
    !! mesh of facet elements
    CLASS(AbstractDomain_), INTENT(INOUT) :: masterFEDomain
    !! domain of master cells
    CLASS(AbstractDomain_), INTENT(INOUT) :: slaveFEDomain
    !! domain of slave cells
  END SUBROUTINE obj_InitiateFacetToCellData2
END INTERFACE

!----------------------------------------------------------------------------
!                                       InitiateFacetToCellData@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-03-14
! summary: Generates the facet to cell data from one cell mesh
!
! Fills `obj%facetToCell` for the facet elements of `facetFEMesh`,
! using the cells of `cellFEMesh`. The facet mesh may be an internal
! boundary of `cellFEMesh`. A facet can then have two cells.
!
! The cell with the lowest number is the master cell, the other one is the
! slave cell.
! If `obj%isFacetToCell` is true, the routine does nothing.
!
! The routine uses [[DomainConnectivity_Class:obj_InitiateFacetToCellData3]].
!
! Changes:
!   - 2026-12-20: The routine is implemented. Before, it did nothing.
!   - 2026-12-20: There is no argument `entityNum` anymore. A mesh holds all
!     entities of its dimension, and the entity comes from the cell.
!
! Examples
!
! - [test 1](|classes|FEDomainConnectivity/examples/InitiateFacetToCellData_test_1.F90)
!
! See also: [[FEDomainConnectivity_:InitiateFacetToCellData]]

INTERFACE
  MODULE SUBROUTINE obj_InitiateFacetToCellData3(obj, facetFEMesh, &
                                                 cellFEMesh, dim)
    CLASS(FEDomainConnectivity_), INTENT(INOUT) :: obj
    !! connectivity object to fill
    CLASS(AbstractMesh_), INTENT(INOUT) :: facetFEMesh
    !! mesh of facet elements
    CLASS(AbstractMesh_), INTENT(INOUT) :: cellFEMesh
    !! mesh of cell elements
    INTEGER(I4B), INTENT(IN) :: dim
    !! dimension of `cellFEMesh`
  END SUBROUTINE obj_InitiateFacetToCellData3
END INTERFACE

!----------------------------------------------------------------------------
!                                       InitiateFacetToCellData@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-03-14
! summary: Generates the facet to cell data from one cell domain
!
! Fills `obj%facetToCell` for the facet elements of `facetFEMesh`,
! using the cells of `cellFEDomain`. The facet mesh may be an internal
! boundary of the domain. A facet can then have two cells.
!
! The cells come from the mesh of `cellFEDomain` whose dimension is one more
! than the dimension of `facetFEMesh`.
! The cell with the lowest number is the master cell, the other one is the
! slave cell.
! If `obj%isFacetToCell` is true, the routine does nothing.
!
! The routine uses [[DomainConnectivity_Class:obj_InitiateFacetToCellData4]].
!
! Changes:
!   - 2026-12-20: The routine is implemented. Before, it did nothing.
!
! Examples
!
! - [test 1](|classes|FEDomainConnectivity/examples/InitiateFacetToCellData_test_1.F90)
!
! See also: [[FEDomainConnectivity_:InitiateFacetToCellData]]

INTERFACE
  MODULE SUBROUTINE obj_InitiateFacetToCellData4(obj, facetFEMesh, &
                                                 cellFEDomain)
    CLASS(FEDomainConnectivity_), INTENT(INOUT) :: obj
    !! connectivity object to fill
    CLASS(AbstractMesh_), INTENT(INOUT) :: facetFEMesh
    !! mesh of facet elements
    CLASS(AbstractDomain_), INTENT(INOUT) :: cellFEDomain
    !! domain of cell elements
  END SUBROUTINE obj_InitiateFacetToCellData4
END INTERFACE

!----------------------------------------------------------------------------
!                                                    CellNumber@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-08
! summary: Returns the master cell number of one facet element
!
! Returns the number of the master cell of the facet element
! `localElement`. The result is 0 when the facet has no master cell.
!
! @note
! `localElement` is the position of the facet in `obj%facetToCell`. It
! runs from 1 to `GetTotalFacet`. Call `InitiateFacetToCellData` first.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - master cell number, or 0
!
! See also: [[FEDomainConnectivity_:GetMasterCellNumber]]

INTERFACE
  MODULE PURE FUNCTION obj_MasterCellNumber1(obj, localElement) RESULT(ans)
    CLASS(FEDomainConnectivity_), INTENT(IN) :: obj
    !! connectivity object that holds the facet to cell data
    INTEGER(I4B), INTENT(IN) :: localElement
    !! position of the facet element in `obj%facetToCell`
    INTEGER(I4B) :: ans
    !! master cell number
  END FUNCTION obj_MasterCellNumber1
END INTERFACE

!----------------------------------------------------------------------------
!                                                    CellNumber@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-08
! summary: Returns the master cell numbers of a list of facet elements
!
! Returns the master cell number of each facet element in
! `localElement`. An entry is 0 when that facet has no master cell.
!
! @note
! Each entry of `localElement` is a position in `obj%facetToCell`. It
! runs from 1 to `GetTotalFacet`. Call `InitiateFacetToCellData` first.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - master cell numbers, same size as `localElement`
!
! See also: [[FEDomainConnectivity_:GetMasterCellNumber]]

INTERFACE
  MODULE PURE FUNCTION obj_MasterCellNumber2(obj, localElement) RESULT(ans)
    CLASS(FEDomainConnectivity_), INTENT(IN) :: obj
    !! connectivity object that holds the facet to cell data
    INTEGER(I4B), INTENT(IN) :: localElement(:)
    !! positions of the facet elements in `obj%facetToCell`
    INTEGER(I4B) :: ans(SIZE(localElement))
    !! master cell numbers
  END FUNCTION obj_MasterCellNumber2
END INTERFACE

!----------------------------------------------------------------------------
!                                                    CellNumber@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-08
! summary: Returns the master cell numbers of all facet elements
!
! Returns the master cell number of every facet element, in the order
! of `obj%facetToCell`. An entry is 0 when that facet has no master
! cell. The result is empty when `obj%facetToCell` holds no data.
!
! Returns:
!   ans : INTEGER(I4B), ALLOCATABLE - master cell numbers, one per facet
!
! Examples
!
! - [test 1](|classes|FEDomainConnectivity/examples/GetTotalFacet_test_1.F90)
!
! See also: [[FEDomainConnectivity_:GetMasterCellNumber]]

INTERFACE
  MODULE PURE FUNCTION obj_MasterCellNumber3(obj) RESULT(ans)
    CLASS(FEDomainConnectivity_), INTENT(IN) :: obj
    !! connectivity object that holds the facet to cell data
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! master cell numbers
  END FUNCTION obj_MasterCellNumber3
END INTERFACE

!----------------------------------------------------------------------------
!                                                    CellNumber@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-08
! summary: Copies the master cell numbers of all facets into an array
!
! Writes the master cell number of every facet element into `VALUE`,
! in the order of `obj%facetToCell`. An entry is 0 when that facet has
! no master cell. The routine does not allocate `VALUE`.
!
! @note
! `VALUE` must hold at least `GetTotalFacet` entries. The routine
! changes nothing when `obj%facetToCell` holds no data.
! @endnote
!
! Examples
!
! - [test 1](|classes|FEDomainConnectivity/examples/GetTotalFacet_test_1.F90)
!
! See also: [[FEDomainConnectivity_:MasterCellNumber]]

INTERFACE
  MODULE PURE SUBROUTINE obj_GetMasterCellNumber(obj, VALUE)
    CLASS(FEDomainConnectivity_), INTENT(IN) :: obj
    !! connectivity object that holds the facet to cell data
    INTEGER(I4B), INTENT(INOUT) :: VALUE(:)
    !! master cell numbers, `SIZE(VALUE)` is at least `GetTotalFacet`
  END SUBROUTINE obj_GetMasterCellNumber
END INTERFACE

!----------------------------------------------------------------------------
!                                                    CellNumber@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-08
! summary: Returns the slave cell number of one facet element
!
! Returns the number of the slave cell of the facet element
! `localElement`. The result is 0 when the facet has no slave cell.
! Such a facet is an orphan.
!
! @note
! `localElement` is the position of the facet in `obj%facetToCell`. It
! runs from 1 to `GetTotalFacet`. Call `InitiateFacetToCellData` first.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - slave cell number, or 0
!
! See also: [[FEDomainConnectivity_:GetSlaveCellNumber]]

INTERFACE
  MODULE PURE FUNCTION obj_SlaveCellNumber1(obj, localElement) RESULT(ans)
    CLASS(FEDomainConnectivity_), INTENT(IN) :: obj
    !! connectivity object that holds the facet to cell data
    INTEGER(I4B), INTENT(IN) :: localElement
    !! position of the facet element in `obj%facetToCell`
    INTEGER(I4B) :: ans
    !! slave cell number
  END FUNCTION obj_SlaveCellNumber1
END INTERFACE

!----------------------------------------------------------------------------
!                                                    CellNumber@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-08
! summary: Returns the slave cell numbers of a list of facet elements
!
! Returns the slave cell number of each facet element in
! `localElement`. An entry is 0 when that facet has no slave cell.
!
! @note
! Each entry of `localElement` is a position in `obj%facetToCell`. It
! runs from 1 to `GetTotalFacet`. Call `InitiateFacetToCellData` first.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - slave cell numbers, same size as `localElement`
!
! See also: [[FEDomainConnectivity_:GetSlaveCellNumber]]

INTERFACE
  MODULE PURE FUNCTION obj_SlaveCellNumber2(obj, localElement) RESULT(ans)
    CLASS(FEDomainConnectivity_), INTENT(IN) :: obj
    !! connectivity object that holds the facet to cell data
    INTEGER(I4B), INTENT(IN) :: localElement(:)
    !! positions of the facet elements in `obj%facetToCell`
    INTEGER(I4B) :: ans(SIZE(localElement))
    !! slave cell numbers
  END FUNCTION obj_SlaveCellNumber2
END INTERFACE

!----------------------------------------------------------------------------
!                                                    CellNumber@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-08
! summary: Returns the slave cell numbers of all facet elements
!
! Returns the slave cell number of every facet element, in the order
! of `obj%facetToCell`. An entry is 0 when that facet has no slave
! cell. The result is empty when `obj%facetToCell` holds no data.
!
! Returns:
!   ans : INTEGER(I4B), ALLOCATABLE - slave cell numbers, one per facet
!
! Examples
!
! - [test 1](|classes|FEDomainConnectivity/examples/GetTotalFacet_test_1.F90)
!
! See also: [[FEDomainConnectivity_:GetSlaveCellNumber]]

INTERFACE
  MODULE PURE FUNCTION obj_SlaveCellNumber3(obj) RESULT(ans)
    CLASS(FEDomainConnectivity_), INTENT(IN) :: obj
    !! connectivity object that holds the facet to cell data
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! slave cell numbers
  END FUNCTION obj_SlaveCellNumber3
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetSlaveCellNumber@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-08
! summary: Copies the slave cell numbers of all facets into an array
!
! Writes the slave cell number of every facet element into `VALUE`,
! in the order of `obj%facetToCell`. An entry is 0 when that facet has
! no slave cell. The routine does not allocate `VALUE`.
!
! @note
! `VALUE` must hold at least `GetTotalFacet` entries. The routine
! changes nothing when `obj%facetToCell` holds no data.
! @endnote
!
! Examples
!
! - [test 1](|classes|FEDomainConnectivity/examples/GetTotalFacet_test_1.F90)
!
! See also: [[FEDomainConnectivity_:SlaveCellNumber]]

INTERFACE
  MODULE PURE SUBROUTINE obj_GetSlaveCellNumber(obj, VALUE)
    CLASS(FEDomainConnectivity_), INTENT(IN) :: obj
    !! connectivity object that holds the facet to cell data
    INTEGER(I4B), INTENT(INOUT) :: VALUE(:)
    !! slave cell numbers, `SIZE(VALUE)` is at least `GetTotalFacet`
  END SUBROUTINE obj_GetSlaveCellNumber
END INTERFACE

!----------------------------------------------------------------------------
!                                          masterFacetLocalID@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-08
! summary: Returns the local facet ID in the master cell of one facet
!
! Returns the local number of the face of the master cell that touches
! the facet element `localElement`. The local number counts the faces
! of the master cell, not of the mesh.
!
! @note
! `localElement` is the position of the facet in `obj%facetToCell`. It
! runs from 1 to `GetTotalFacet`. Call `InitiateFacetToCellData` first.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - local facet ID in the master cell
!
! See also: [[FEDomainConnectivity_:GetMasterFacetLocalID]]

INTERFACE
  MODULE PURE FUNCTION obj_MasterFacetLocalID1(obj, localElement) RESULT(ans)
    CLASS(FEDomainConnectivity_), INTENT(IN) :: obj
    !! connectivity object that holds the facet to cell data
    INTEGER(I4B), INTENT(IN) :: localElement
    !! position of the facet element in `obj%facetToCell`
    INTEGER(I4B) :: ans
    !! local facet ID in the master cell
  END FUNCTION obj_MasterFacetLocalID1
END INTERFACE

!----------------------------------------------------------------------------
!                                           masterFacetLocalID@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-08
! summary: Returns the local facet IDs in the master cells of a list of facets
!
! Returns, for each facet element in `localElement`, the local number
! of the face of the master cell that touches it.
!
! @note
! Each entry of `localElement` is a position in `obj%facetToCell`. It
! runs from 1 to `GetTotalFacet`. Call `InitiateFacetToCellData` first.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - local facet IDs, same size as `localElement`
!
! See also: [[FEDomainConnectivity_:GetMasterFacetLocalID]]

INTERFACE
  MODULE PURE FUNCTION obj_MasterFacetLocalID2(obj, localElement) RESULT(ans)
    CLASS(FEDomainConnectivity_), INTENT(IN) :: obj
    !! connectivity object that holds the facet to cell data
    INTEGER(I4B), INTENT(IN) :: localElement(:)
    !! positions of the facet elements in `obj%facetToCell`
    INTEGER(I4B) :: ans(SIZE(localElement))
    !! local facet IDs in the master cells
  END FUNCTION obj_MasterFacetLocalID2
END INTERFACE

!----------------------------------------------------------------------------
!                                           masterFacetLocalID@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-08
! summary: Returns the local facet IDs in the master cells of all facets
!
! Returns, for every facet element, the local number of the face of the
! master cell that touches it. The order follows `obj%facetToCell`.
! The result is empty when `obj%facetToCell` holds no data.
!
! Returns:
!   ans : INTEGER(I4B), ALLOCATABLE - local facet IDs, one per facet
!
! Examples
!
! - [test 1](|classes|FEDomainConnectivity/examples/GetTotalFacet_test_1.F90)
!
! See also: [[FEDomainConnectivity_:GetMasterFacetLocalID]]

INTERFACE
  MODULE PURE FUNCTION obj_MasterFacetLocalID3(obj) RESULT(ans)
    CLASS(FEDomainConnectivity_), INTENT(IN) :: obj
    !! connectivity object that holds the facet to cell data
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! local facet IDs in the master cells
  END FUNCTION obj_MasterFacetLocalID3
END INTERFACE

!----------------------------------------------------------------------------
!                                        GetMasterFacetLocalID@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-08
! summary: Copies the local facet IDs in the master cells into an array
!
! Writes, for every facet element, the local number of the face of the
! master cell that touches it into `VALUE`. The order follows
! `obj%facetToCell`. The routine does not allocate `VALUE`.
!
! @note
! `VALUE` must hold at least `GetTotalFacet` entries. The routine
! changes nothing when `obj%facetToCell` holds no data.
! @endnote
!
! Examples
!
! - [test 1](|classes|FEDomainConnectivity/examples/GetTotalFacet_test_1.F90)
!
! See also: [[FEDomainConnectivity_:MasterFacetLocalID]]

INTERFACE
  MODULE PURE SUBROUTINE obj_GetMasterFacetLocalID(obj, VALUE)
    CLASS(FEDomainConnectivity_), INTENT(IN) :: obj
    !! connectivity object that holds the facet to cell data
    INTEGER(I4B), INTENT(INOUT) :: VALUE(:)
    !! local facet IDs, `SIZE(VALUE)` is at least `GetTotalFacet`
  END SUBROUTINE obj_GetMasterFacetLocalID
END INTERFACE

!----------------------------------------------------------------------------
!                                          slaveFacetLocalID@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-08
! summary: Returns the local facet ID in the slave cell of one facet
!
! Returns the local number of the face of the slave cell that touches
! the facet element `localElement`. The local number counts the faces
! of the slave cell, not of the mesh.
!
! @note
! `localElement` is the position of the facet in `obj%facetToCell`. It
! runs from 1 to `GetTotalFacet`. Call `InitiateFacetToCellData` first.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - local facet ID in the slave cell
!
! See also: [[FEDomainConnectivity_:GetSlaveFacetLocalID]]

INTERFACE
  MODULE PURE FUNCTION obj_SlaveFacetLocalID1(obj, localElement) RESULT(ans)
    CLASS(FEDomainConnectivity_), INTENT(IN) :: obj
    !! connectivity object that holds the facet to cell data
    INTEGER(I4B), INTENT(IN) :: localElement
    !! position of the facet element in `obj%facetToCell`
    INTEGER(I4B) :: ans
    !! local facet ID in the slave cell
  END FUNCTION obj_SlaveFacetLocalID1
END INTERFACE

!----------------------------------------------------------------------------
!                                           slaveFacetLocalID@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-08
! summary: Returns the local facet IDs in the slave cells of a list of facets
!
! Returns, for each facet element in `localElement`, the local number
! of the face of the slave cell that touches it.
!
! @note
! Each entry of `localElement` is a position in `obj%facetToCell`. It
! runs from 1 to `GetTotalFacet`. Call `InitiateFacetToCellData` first.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - local facet IDs, same size as `localElement`
!
! See also: [[FEDomainConnectivity_:GetSlaveFacetLocalID]]

INTERFACE
  MODULE PURE FUNCTION obj_SlaveFacetLocalID2(obj, localElement) RESULT(ans)
    CLASS(FEDomainConnectivity_), INTENT(IN) :: obj
    !! connectivity object that holds the facet to cell data
    INTEGER(I4B), INTENT(IN) :: localElement(:)
    !! positions of the facet elements in `obj%facetToCell`
    INTEGER(I4B) :: ans(SIZE(localElement))
    !! local facet IDs in the slave cells
  END FUNCTION obj_SlaveFacetLocalID2
END INTERFACE

!----------------------------------------------------------------------------
!                                           slaveFacetLocalID@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-08
! summary: Returns the local facet IDs in the slave cells of all facets
!
! Returns, for every facet element, the local number of the face of the
! slave cell that touches it. The order follows `obj%facetToCell`.
! The result is empty when `obj%facetToCell` holds no data.
!
! Changes:
!   - 2026-12-20: The function returns the local facet IDs. Before, it
!     returned the slave cell numbers.
!
! Returns:
!   ans : INTEGER(I4B), ALLOCATABLE - local facet IDs, one per facet
!
! Examples
!
! - [test 1](|classes|FEDomainConnectivity/examples/GetTotalFacet_test_1.F90)
! - [test 2](|classes|FEDomainConnectivity/examples/InitiateFacetToCellData_test_1.F90)
!
! See also: [[FEDomainConnectivity_:GetSlaveFacetLocalID]]

INTERFACE
  MODULE PURE FUNCTION obj_SlaveFacetLocalID3(obj) RESULT(ans)
    CLASS(FEDomainConnectivity_), INTENT(IN) :: obj
    !! connectivity object that holds the facet to cell data
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! local facet IDs in the slave cells
  END FUNCTION obj_SlaveFacetLocalID3
END INTERFACE

!----------------------------------------------------------------------------
!                                         GetSlaveFacetLocalID@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-08
! summary: Copies the local facet IDs in the slave cells into an array
!
! Writes, for every facet element, the local number of the face of the
! slave cell that touches it into `VALUE`. The order follows
! `obj%facetToCell`. The routine does not allocate `VALUE`.
!
! @note
! `VALUE` must hold at least `GetTotalFacet` entries. The routine
! changes nothing when `obj%facetToCell` holds no data.
! @endnote
!
! Examples
!
! - [test 1](|classes|FEDomainConnectivity/examples/GetTotalFacet_test_1.F90)
!
! See also: [[FEDomainConnectivity_:SlaveFacetLocalID]]

INTERFACE
  MODULE PURE SUBROUTINE obj_GetSlaveFacetLocalID(obj, VALUE)
    CLASS(FEDomainConnectivity_), INTENT(IN) :: obj
    !! connectivity object that holds the facet to cell data
    INTEGER(I4B), INTENT(INOUT) :: VALUE(:)
    !! local facet IDs, `SIZE(VALUE)` is at least `GetTotalFacet`
  END SUBROUTINE obj_GetSlaveFacetLocalID
END INTERFACE

!----------------------------------------------------------------------------
!                                                  masterDimTag@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-08
! summary: Returns the dim and entity number of the master cell of a facet
!
! Returns the dimension and the entity number of the mesh that holds
! the master cell of the facet element `localElement`.
!
! @note
! `localElement` is the position of the facet in `obj%facetToCell`. It
! runs from 1 to `GetTotalFacet`. Call `InitiateFacetToCellData` first.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - `ans(1)` is the dimension, `ans(2)` is the
!   entity number
!
! See also: [[FEDomainConnectivity_:GetMasterDimTag]]

INTERFACE
  MODULE PURE FUNCTION obj_MasterDimTag1(obj, localElement) RESULT(ans)
    CLASS(FEDomainConnectivity_), INTENT(IN) :: obj
    !! connectivity object that holds the facet to cell data
    INTEGER(I4B), INTENT(IN) :: localElement
    !! position of the facet element in `obj%facetToCell`
    INTEGER(I4B) :: ans(2)
    !! dimension and entity number of the master cell mesh
  END FUNCTION obj_MasterDimTag1
END INTERFACE

!----------------------------------------------------------------------------
!                                                 masterDimTag@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-08
! summary: Returns the dim and entity number of the master cells of facets
!
! Returns, for each facet element in `localElement`, the dimension and
! the entity number of the mesh that holds its master cell.
!
! @note
! Each entry of `localElement` is a position in `obj%facetToCell`. It
! runs from 1 to `GetTotalFacet`. Call `InitiateFacetToCellData` first.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - array of size `2` by `SIZE(localElement)`.
!   Column `ii` holds the dimension and the entity number for
!   `localElement(ii)`.
!
! See also: [[FEDomainConnectivity_:GetMasterDimTag]]

INTERFACE
  MODULE PURE FUNCTION obj_MasterDimTag2(obj, localElement) RESULT(ans)
    CLASS(FEDomainConnectivity_), INTENT(IN) :: obj
    !! connectivity object that holds the facet to cell data
    INTEGER(I4B), INTENT(IN) :: localElement(:)
    !! positions of the facet elements in `obj%facetToCell`
    INTEGER(I4B) :: ans(2, SIZE(localElement))
    !! dimension and entity number of the master cell meshes
  END FUNCTION obj_MasterDimTag2
END INTERFACE

!----------------------------------------------------------------------------
!                                                  masterDimTag@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-08
! summary: Returns the dim and entity number of the master cells of all facets
!
! Returns, for every facet element, the dimension and the entity number
! of the mesh that holds its master cell. The order follows
! `obj%facetToCell`.
!
! The shape of `ans` depends on `isTranspose`.
!
! - If `isTranspose` is false, `ans` has 2 rows and one column per facet.
! - If `isTranspose` is true, `ans` has one row per facet and 2 columns.
!
! The first entry of each pair is the dimension. The second is the entity
! number. The result is empty when `obj%facetToCell` holds no data.
!
! Returns:
!   ans : INTEGER(I4B), ALLOCATABLE - dimension and entity number pairs
!
! Examples
!
! - [test 1](|classes|FEDomainConnectivity/examples/GetTotalFacet_test_1.F90)
!
! See also: [[FEDomainConnectivity_:GetMasterDimTag]]

INTERFACE
  MODULE PURE FUNCTION obj_MasterDimTag3(obj, isTranspose) RESULT(ans)
    CLASS(FEDomainConnectivity_), INTENT(IN) :: obj
    !! connectivity object that holds the facet to cell data
    LOGICAL(LGT), INTENT(IN) :: isTranspose
    !! if true, `ans` has one row per facet instead of one column
    INTEGER(I4B), ALLOCATABLE :: ans(:, :)
    !! dimension and entity number of the master cell meshes
  END FUNCTION obj_MasterDimTag3
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetMasterDimTag@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-08
! summary: Copies the dim and entity number of the master cells into an array
!
! Writes, for every facet element, the dimension and the entity number
! of the mesh that holds its master cell into `VALUE`. The order follows
! `obj%facetToCell`. The routine does not allocate `VALUE`.
!
! - If `isTranspose` is false, facet `ii` fills `VALUE(1:2, ii)`.
! - If `isTranspose` is true, facet `ii` fills `VALUE(ii, 1:2)`.
!
! The first entry of each pair is the dimension. The second is the entity
! number.
!
! @note
! `VALUE` must have room for `GetTotalFacet` facets in the layout above.
! The routine changes nothing when `obj%facetToCell` holds no data.
! @endnote
!
! Examples
!
! - [test 1](|classes|FEDomainConnectivity/examples/GetTotalFacet_test_1.F90)
!
! See also: [[FEDomainConnectivity_:MasterDimTag]]

INTERFACE
  MODULE PURE SUBROUTINE obj_GetMasterDimTag(obj, isTranspose, VALUE)
    CLASS(FEDomainConnectivity_), INTENT(IN) :: obj
    !! connectivity object that holds the facet to cell data
    LOGICAL(LGT), INTENT(IN) :: isTranspose
    !! if true, `VALUE` has one row per facet
    INTEGER(I4B), INTENT(INOUT) :: VALUE(:, :)
    !! dimension and entity number of the master cell meshes
  END SUBROUTINE obj_GetMasterDimTag
END INTERFACE

!----------------------------------------------------------------------------
!                                                  slaveDimTag@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-08
! summary: Returns the dim and entity number of the slave cell of a facet
!
! Returns the dimension and the entity number of the mesh that holds
! the slave cell of the facet element `localElement`.
!
! @note
! `localElement` is the position of the facet in `obj%facetToCell`. It
! runs from 1 to `GetTotalFacet`. Call `InitiateFacetToCellData` first.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - `ans(1)` is the dimension, `ans(2)` is the
!   entity number
!
! See also: [[FEDomainConnectivity_:GetSlaveDimTag]]

INTERFACE
  MODULE PURE FUNCTION obj_SlaveDimTag1(obj, localElement) RESULT(ans)
    CLASS(FEDomainConnectivity_), INTENT(IN) :: obj
    !! connectivity object that holds the facet to cell data
    INTEGER(I4B), INTENT(IN) :: localElement
    !! position of the facet element in `obj%facetToCell`
    INTEGER(I4B) :: ans(2)
    !! dimension and entity number of the slave cell mesh
  END FUNCTION obj_SlaveDimTag1
END INTERFACE

!----------------------------------------------------------------------------
!                                           slaveDimTag@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-08
! summary: Returns the dim and entity number of the slave cells of facets
!
! Returns, for each facet element in `localElement`, the dimension and
! the entity number of the mesh that holds its slave cell.
!
! @note
! Each entry of `localElement` is a position in `obj%facetToCell`. It
! runs from 1 to `GetTotalFacet`. Call `InitiateFacetToCellData` first.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - array of size `2` by `SIZE(localElement)`.
!   Column `ii` holds the dimension and the entity number for
!   `localElement(ii)`.
!
! See also: [[FEDomainConnectivity_:GetSlaveDimTag]]

INTERFACE
  MODULE PURE FUNCTION obj_SlaveDimTag2(obj, localElement) RESULT(ans)
    CLASS(FEDomainConnectivity_), INTENT(IN) :: obj
    !! connectivity object that holds the facet to cell data
    INTEGER(I4B), INTENT(IN) :: localElement(:)
    !! positions of the facet elements in `obj%facetToCell`
    INTEGER(I4B) :: ans(2, SIZE(localElement))
    !! dimension and entity number of the slave cell meshes
  END FUNCTION obj_SlaveDimTag2
END INTERFACE

!----------------------------------------------------------------------------
!                                           slaveDimTag@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-08
! summary: Returns the dim and entity number of the slave cells of all facets
!
! Returns, for every facet element, the dimension and the entity number
! of the mesh that holds its slave cell. The order follows
! `obj%facetToCell`.
!
! The shape of `ans` depends on `isTranspose`.
!
! - If `isTranspose` is false, `ans` has 2 rows and one column per facet.
! - If `isTranspose` is true, `ans` has one row per facet and 2 columns.
!
! The first entry of each pair is the dimension. The second is the entity
! number. The result is empty when `obj%facetToCell` holds no data.
!
! Changes:
!   - 2026-12-20: `ans` has two rows (columns) for the dimension and the
!     entity number. Before, it had none.
!
! Returns:
!   ans : INTEGER(I4B), ALLOCATABLE - dimension and entity number pairs
!
! Examples
!
! - [test 1](|classes|FEDomainConnectivity/examples/GetTotalFacet_test_1.F90)
! - [test 2](|classes|FEDomainConnectivity/examples/InitiateFacetToCellData_test_1.F90)
!
! See also: [[FEDomainConnectivity_:GetSlaveDimTag]]

INTERFACE
  MODULE PURE FUNCTION obj_SlaveDimTag3(obj, isTranspose) RESULT(ans)
    CLASS(FEDomainConnectivity_), INTENT(IN) :: obj
    !! connectivity object that holds the facet to cell data
    LOGICAL(LGT), INTENT(IN) :: isTranspose
    !! if true, `ans` has one row per facet instead of one column
    INTEGER(I4B), ALLOCATABLE :: ans(:, :)
    !! dimension and entity number of the slave cell meshes
  END FUNCTION obj_SlaveDimTag3
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetSlaveDimTag@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-08
! summary: Copies the dim and entity number of the slave cells into an array
!
! Writes, for every facet element, the dimension and the entity number
! of the mesh that holds its slave cell into `VALUE`. The order follows
! `obj%facetToCell`. The routine does not allocate `VALUE`.
!
! - If `isTranspose` is false, facet `ii` fills `VALUE(1:2, ii)`.
! - If `isTranspose` is true, facet `ii` fills `VALUE(ii, 1:2)`.
!
! The first entry of each pair is the dimension. The second is the entity
! number.
!
! @note
! `VALUE` must have room for `GetTotalFacet` facets in the layout above.
! The routine changes nothing when `obj%facetToCell` holds no data.
! @endnote
!
! Examples
!
! - [test 1](|classes|FEDomainConnectivity/examples/GetTotalFacet_test_1.F90)
!
! See also: [[FEDomainConnectivity_:SlaveDimTag]]

INTERFACE
  MODULE PURE SUBROUTINE obj_GetSlaveDimTag(obj, isTranspose, VALUE)
    CLASS(FEDomainConnectivity_), INTENT(IN) :: obj
    !! connectivity object that holds the facet to cell data
    LOGICAL(LGT), INTENT(IN) :: isTranspose
    !! if true, `VALUE` has one row per facet
    INTEGER(I4B), INTENT(INOUT) :: VALUE(:, :)
    !! dimension and entity number of the slave cell meshes
  END SUBROUTINE obj_GetSlaveDimTag
END INTERFACE

!----------------------------------------------------------------------------
!                                                GlobalFacetID@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-08
! summary: Returns the global ID of one facet element
!
! Returns the global element number, in the facet mesh, of the facet
! element at position `localElement` in `obj%facetToCell`.
!
! @note
! `localElement` runs from 1 to `GetTotalFacet`. The routine does not
! check the range. Call `InitiateFacetToCellData` first.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - global element number of the facet element
!
! See also: [[FEDomainConnectivity_:GetGlobalFacetID]]

INTERFACE
  MODULE PURE FUNCTION obj_GlobalFacetID1(obj, localElement) RESULT(ans)
    CLASS(FEDomainConnectivity_), INTENT(IN) :: obj
    !! connectivity object that holds the facet to cell data
    INTEGER(I4B), INTENT(IN) :: localElement
    !! position of the facet element in `obj%facetToCell`
    INTEGER(I4B) :: ans
    !! global element number of the facet element
  END FUNCTION obj_GlobalFacetID1
END INTERFACE

!----------------------------------------------------------------------------
!                                           GlobalFacetID@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-08
! summary: Returns the global IDs of a list of facet elements
!
! Returns the global element number, in the facet mesh, of each facet
! element listed in `localElement`. Entry `i` of the result belongs to
! `localElement(i)`.
!
! @note
! Each entry of `localElement` runs from 1 to `GetTotalFacet`. The
! routine does not check the range. Call `InitiateFacetToCellData` first.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - global element numbers, `SIZE(localElement)`
!
! See also: [[FEDomainConnectivity_:GetGlobalFacetID]]

INTERFACE
  MODULE PURE FUNCTION obj_GlobalFacetID2(obj, localElement) RESULT(ans)
    CLASS(FEDomainConnectivity_), INTENT(IN) :: obj
    !! connectivity object that holds the facet to cell data
    INTEGER(I4B), INTENT(IN) :: localElement(:)
    !! positions of the facet elements in `obj%facetToCell`
    INTEGER(I4B) :: ans(SIZE(localElement))
    !! global element numbers of the facet elements
  END FUNCTION obj_GlobalFacetID2
END INTERFACE

!----------------------------------------------------------------------------
!                                           GlobalFacetID@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-08
! summary: Returns the global IDs of all facet elements
!
! Returns the global element number, in the facet mesh, of every facet
! element. The order follows `obj%facetToCell`. The result is empty when
! `obj%facetToCell` holds no data.
!
! Returns:
!   ans : INTEGER(I4B), ALLOCATABLE - global element numbers, one per facet
!
! Examples
!
! - [test 1](|classes|FEDomainConnectivity/examples/GetTotalFacet_test_1.F90)
!
! See also: [[FEDomainConnectivity_:GetGlobalFacetID]]

INTERFACE
  MODULE PURE FUNCTION obj_GlobalFacetID3(obj) RESULT(ans)
    CLASS(FEDomainConnectivity_), INTENT(IN) :: obj
    !! connectivity object that holds the facet to cell data
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! global element numbers of the facet elements
  END FUNCTION obj_GlobalFacetID3
END INTERFACE

!----------------------------------------------------------------------------
!                                           GetGlobalFacetID@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-08
! summary: Copies the global IDs of all facet elements into an array
!
! Writes the global element number, in the facet mesh, of every facet
! element into `VALUE`. The order follows `obj%facetToCell`.
!
! `VALUE` must hold at least `GetTotalFacet` entries. The routine writes
! the first `GetTotalFacet` entries and leaves the others unchanged.
! When `obj%facetToCell` holds no data, it changes nothing.
!
! Examples
!
! - [test 1](|classes|FEDomainConnectivity/examples/GetTotalFacet_test_1.F90)
!
! See also: [[FEDomainConnectivity_:GlobalFacetID3]]

INTERFACE
  MODULE PURE SUBROUTINE obj_GetGlobalFacetID(obj, VALUE)
    CLASS(FEDomainConnectivity_), INTENT(IN) :: obj
    !! connectivity object that holds the facet to cell data
    INTEGER(I4B), INTENT(INOUT) :: VALUE(:)
    !! global element numbers, `SIZE(VALUE)` is at least `GetTotalFacet`
  END SUBROUTINE obj_GetGlobalFacetID
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetTotalFacet@FacetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the number of facet elements in the facet to cell data
!
! Returns the size of `obj%facetToCell`. The result is 0 when
! `obj%facetToCell` is not allocated.
!
! Returns:
!   ans : INTEGER(I4B) - number of facet elements
!
! Examples
!
! - [test 1](|classes|FEDomainConnectivity/examples/GetTotalFacet_test_1.F90)
!
! See also: [[FEDomainConnectivity_:GlobalFacetID3]]

INTERFACE
  MODULE PURE FUNCTION obj_GetTotalFacet(obj) RESULT(ans)
    CLASS(FEDomainConnectivity_), INTENT(IN) :: obj
    !! connectivity object that holds the facet to cell data
    INTEGER(I4B) :: ans
    !! number of facet elements
  END FUNCTION obj_GetTotalFacet
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE FEDomainConnectivity_Class

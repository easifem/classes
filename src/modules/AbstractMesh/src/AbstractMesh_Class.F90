! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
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

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Abstract mesh class
!
! This module defines AbstractMesh_, the abstract class for finite element
! meshes, and AbstractMeshPointer_.

MODULE AbstractMesh_Class
USE Basetype, ONLY: BoundingBox_
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: math => TypeMathOpt
USE CPUTime_Class, ONLY: CPUTime_
USE ElemData_Class, ONLY: ElemData_
USE ElemData_Class, ONLY: ElemDataPointer_
USE ElemDataBinaryTree_Class, ONLY: ElemDataBinaryTree_
USE ElemDataList_Class, ONLY: ElemDataList_
USE ExceptionHandler_Class, ONLY: e
USE FacetData_Class, ONLY: FacetData_
USE GlobalData, ONLY: DFP, I4B, LGT
USE GlobalData, ONLY: INT8
USE HDF5File_Class, ONLY: HDF5File_
USE Kdtree2_Module, ONLY: Kdtree2_
USE Kdtree2_Module, ONLY: Kdtree2Result_
USE NodeData_Class, ONLY: NodeDataPointer_
USE NodeDataBinaryTree_Class, ONLY: NodeDataBinaryTree_
USE NodeDataList_Class, ONLY: NodeDataList_
USE String_Class, ONLY: String
USE VTKFile_Class, ONLY: VTKFile_
IMPLICIT NONE
PRIVATE

PUBLIC :: AbstractMesh_
PUBLIC :: AbstractMeshPointer_
PUBLIC :: AbstractMeshDeallocate
PUBLIC :: AbstractMeshDisplay
PUBLIC :: AbstractMeshGetParam
PUBLIC :: AbstractMeshImport
PUBLIC :: AbstractMeshGetFacetConnectivity
PUBLIC :: AbstractMeshPointerDeallocate

!----------------------------------------------------------------------------
!                                                             AbstractMesh_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Abstract class for meshes
!
! AbstractMesh_ holds the elements of one dimension (points, curves, surfaces
! or volumes) of a mesh, read from a HDF5 mesh file. FEMesh_ is a concrete
! mesh.
!
! Numbering:
!
! - Global element and node numbers are the numbers in the mesh file.
! - Local node numbers follow the order of the global node numbers;
!   local_Nptrs(global) gives the local number.
! - Local element numbers follow the order of the elements in the file;
!   local_elemNumber(global) gives the local number.
! - Most methods take a global number; with islocal = .TRUE. they take a local
!   number.
!
! Data:
!
! - nodeData(:) stores, for each local node, its global number, type (internal
!   or boundary), coordinates, and the node to elements and node to nodes
!   data.
! - elementData(:) stores, for each local element, its global number,
!   connectivity, mesh id, neighbours, boundary data, edges, faces and
!   materials.
! - facetData(:) stores the facet elements.
!
! Initiate reads the mesh and initiates the element to elements data, which
! marks boundary elements and boundary nodes and numbers the faces. The other
! data is initiated on demand by the Initiate... methods (node to elements,
! node to nodes, extra node to nodes, boundary data, edges, facet elements,
! kdtree).
!
! See also: [[obj_Initiate]]

TYPE, ABSTRACT :: AbstractMesh_
  PRIVATE
  LOGICAL(LGT) :: isInitiated = .FALSE.
  !! logical flag denoting for whether mesh data is Initiated or not
  LOGICAL(LGT) :: showTime = .FALSE.
  !! If true, then we show the time taken by various mesh operations
  !! This is for checking the performance of a subclass
  LOGICAL(LGT) :: readFromFile = .TRUE.
  !! True if the mesh is read from a file
  LOGICAL(LGT) :: isNodeToElementsInitiated = .FALSE.
  !! Node to elements mapping
  LOGICAL(LGT) :: isNodeToNodesInitiated = .FALSE.
  !! Node to nodes mapping
  LOGICAL(LGT) :: isExtraNodeToNodesInitiated = .FALSE.
  !! Node to nodes mapping
  LOGICAL(LGT) :: isElementToElementsInitiated = .FALSE.
  !! Element to elements mapping
  LOGICAL(LGT) :: isEdgeConnectivityInitiated = .FALSE.
  !! This is Set to true when edge connectivity is initiated
  !! See InitiateEdgeConnectivity method
  LOGICAL(LGT) :: isFaceConnectivityInitiated = .FALSE.
  !! This is Set to true when face connectivity is initiated
  !! See InitiateFaceConnectivity method
  LOGICAL(LGT) :: isBoundaryDataInitiated = .FALSE.
  !! Boundary data
  LOGICAL(LGT) :: isFacetDataInitiated = .FALSE.
  !! FacetData
  INTEGER(I4B) :: uid = 0
  !! Unique id of the mesh
  !! In case of Mesh_ it is entityNumber of the mesh
  INTEGER(I4B) :: tElements_topology_wise(8) = 0
  !! point, line, triangle, quadrangle, tetrahedron, hexahedron, prism,
  !! pyramid (it is calculated in the postprocessing step)
  INTEGER(I4B) :: tElemTopologies = 0, elemTopologies(8) = 0
  !! total element topologies, name of element topologies are stored in
  !! elemTopologies(1:tElemTopologies)
  !! this info is computed in a postprocessing step
  INTEGER(I4B) :: maxNNE = 0
  !! maximum number of nodes in element
  INTEGER(I4B) :: maxElemOrder = 0
  !! largest order of the elements in the mesh
  !! It is computed and stored by GetOrder()
  LOGICAL(LGT) :: isMaxElemOrderSet = .FALSE.
  !! True if maxElemOrder has been computed
  INTEGER(I4B) :: nsd = 0
  !! number of spatial dimension of the mesh
  INTEGER(I4B) :: xidim = 0
  !! xidimension of elements present inside the mesh
  !! for point xidim = 0
  !! for line/curve xidim = 1
  !! for surface xidim = 2
  !! for volume xidim = 3
  INTEGER(I4B) :: maxNptrs = 0
  !! largest node number present inside the mesh
  INTEGER(I4B) :: minNptrs = 0
  !! minimum node number present inside the mesh
  INTEGER(I4B) :: maxElemNum = 0
  !! largest element number present inside the mesh
  INTEGER(I4B) :: minElemNum = 0
  !! minimum element number present inside the mesh
  INTEGER(I4B) :: tNodes = 0
  !! total number of nodes present inside the mesh
  INTEGER(I4B) :: tEdges = 0
  !! total number of edges inside the mesh
  INTEGER(I4B) :: tFaces = 0
  !! total number of faces inside the mesh
  INTEGER(I4B) :: tElements = 0
  !! total number of elements present inside the mesh
  !! It is the size of elemNumber vector
  REAL(DFP) :: minX = 0.0
  !! minimum value of x coordinate
  REAL(DFP) :: maxX = 0.0
  !! maximum value of x coordinate
  REAL(DFP) :: minY = 0.0
  !! minimum value of y coordinate
  REAL(DFP) :: maxY = 0.0
  !! maximum value of y coordinate
  REAL(DFP) :: minZ = 0.0
  !! minimum value of z coordinate
  REAL(DFP) :: maxZ = 0.0
  !! maximum value of z coordinate
  REAL(DFP) :: x = 0.0
  !! x coorindate of centroid
  REAL(DFP) :: y = 0.0
  !! y coordinate of centroid
  REAL(DFP) :: z = 0.0
  !! z coordinate of centroid

  INTEGER(I4B), ALLOCATABLE :: boundingEntity(:)
  !! Bounding entity numbers of the current entity

  INTEGER(I4B), ALLOCATABLE :: local_elemNumber(:)
  !! List of local element numbers, the lowerbound is `minElemNum`
  !! and upper bound is `maxElemNum`. In this way, local_elemNumber(iel)
  !! returns the local element number of global element number iel.

  INTEGER(I4B), ALLOCATABLE :: local_Nptrs(:)
  !! Returns local node number from a global node number
  !! Its length is from 1 to maxNptrs
  !! Helpul in finding if a global node is present inside the mesh or not

  REAL(DFP), ALLOCATABLE :: quality(:, :)
  !! Quality measures of the elements, made by `SetQuality`. One row for each
  !! measure and one column for each local element.

  TYPE(NodeDataPointer_), ALLOCATABLE :: nodeData(:)
  !! Node data

  TYPE(ElemDataPointer_), ALLOCATABLE :: elementData(:)
  !! element data

  TYPE(FacetData_), ALLOCATABLE :: facetData(:)
  !! facet data

  TYPE(ElemDataList_) :: elementDataList
  !! ElemData list

  TYPE(ElemDataBinaryTree_) :: elementDataBinaryTree
  !! ElemData binary tree

  TYPE(NodeDataList_) :: nodeDataList
  !! NodeData list

  TYPE(NodeDataBinaryTree_) :: nodeDataBinaryTree
  !! NodeData binary tree

  TYPE(Kdtree2_), POINTER :: kdtree => NULL()
  !! kdtree of the node coordinates

  TYPE(Kdtree2Result_), ALLOCATABLE :: kdresult(:)
  !! results of kdtree searches

CONTAINS
  ! @ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Initiate the mesh from a HDF5 mesh file
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Deallocate the data of the mesh
  PROCEDURE, PUBLIC, PASS(obj) :: isEmpty => obj_isEmpty
  !! Returns true if the mesh is empty
  PROCEDURE, PUBLIC, PASS(obj) :: InitiateDynamicDataStructure => &
    obj_InitiateDynamicDataStructure
  !! Initiate the dynamic data structure of the mesh
  PROCEDURE, PUBLIC, PASS(obj) :: DeallocateKdtree => obj_DeallocateKdtree
  !! Deallocate the kdtree of the mesh

  ! @NodeDataMethods
  PROCEDURE, PUBLIC, PASS(obj) :: InitiateKdtree => obj_InitiateKdtree
  !! Initiate the kdtree of the mesh
  PROCEDURE, PUBLIC, PASS(obj) :: InitiateNodeToElements => &
    obj_InitiateNodeToElements
  !! Initiate the node to elements data
  PROCEDURE, PUBLIC, PASS(obj) :: InitiateNodeToNodes => &
    obj_InitiateNodetoNodes
  !! Initiate the node to nodes data
  PROCEDURE, PUBLIC, PASS(obj) :: InitiateExtraNodeToNodes => &
    obj_InitiateExtraNodetoNodes
  !! Initiate the extra node to nodes data

  ! @ElementDataMethods
  PROCEDURE, PUBLIC, PASS(obj) :: InitiateElementToElements => &
    obj_InitiateElementToElements
  !! Initiate the element to elements data

  ! @BoundaryDataMethods
  PROCEDURE, PUBLIC, PASS(obj) :: InitiateBoundaryData => &
    obj_InitiateBoundaryData
  !! Initiate the boundary data

  ! @EdgeDataMethods
  PROCEDURE, PUBLIC, PASS(obj) :: InitiateEdgeConnectivity => &
    obj_InitiateEdgeConnectivity
  !! Initiate the edge connectivity

  ! @FaceDataMethods
  PROCEDURE, PUBLIC, PASS(obj) :: InitiateFaceConnectivity => &
    obj_InitiateFaceConnectivity
  !! Initiate the face connectivity

  ! @FacetDataMethods
  PROCEDURE, PUBLIC, PASS(obj) :: InitiateFacetElements => &
    obj_InitiateFacetElements
  !! Initiate the facet elements

  ! @GetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: GetElemType => obj_GetElemType
  !! Get the element type of an element
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalElementsTopologyWise => &
    obj_GetTotalElementsTopologyWise
  !! Get the total number of elements of each topology
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalTopology => obj_GetTotalTopology
  !! Get the number of topologies in the mesh
  PROCEDURE, PASS(obj) :: GetElemTopology1 => obj_GetElemTopology1
  !! Get the topologies present in the mesh
  PROCEDURE, PASS(obj) :: GetElemTopology2 => obj_GetElemTopology2
  !! Get the topology of an element
  GENERIC, PUBLIC :: GetElemTopology => GetElemTopology1, GetElemTopology2
  !! Get the element topology
  PROCEDURE, PUBLIC, PASS(obj) :: GetElemTopologyIndx => &
    obj_GetElemTopologyIndx
  !! Get the topology index of an element
  PROCEDURE, PUBLIC, PASS(obj) :: GetElemData => obj_GetElemData
  !! Get a copy of the element data
  PROCEDURE, PUBLIC, PASS(obj) :: GetElemDataPointer => &
    obj_GetElemDataPointer
  !! Get a pointer to the element data
  PROCEDURE, PUBLIC, PASS(obj) :: GetNNE => obj_GetNNE
  !! Get the number of nodes in an element
  PROCEDURE, PUBLIC, PASS(obj) :: GetMaxNNE => obj_GetMaxNNE
  !! Get the maximum number of nodes in an element
  PROCEDURE, PUBLIC, PASS(obj) :: Size => obj_Size
  !! Get the total number of elements
  PROCEDURE, PASS(obj) :: GetElemNum1 => obj_GetElemNum1
  !! Get the element numbers of the mesh
  PROCEDURE, PASS(obj) :: GetElemNum2 => obj_GetElemNum2
  !! Get the element numbers of a mesh id
  GENERIC, PUBLIC :: GetElemNum => GetElemNum1, GetElemNum2
  !! Get the element numbers
  PROCEDURE, PASS(obj) :: GetElemNum1_ => obj_GetElemNum1_
  !! Get the element numbers without allocation
  PROCEDURE, PASS(obj) :: GetElemNum2_ => obj_GetElemNum2_
  !! Get the element numbers of a mesh id
  PROCEDURE, PASS(obj) :: GetElemNum3_ => obj_GetElemNum3_
  !! Get the element numbers of mesh ids
  GENERIC, PUBLIC :: GetElemNum_ => GetElemNum1_, GetElemNum2_, GetElemNum3_
  !! Get the element numbers without allocation
  PROCEDURE, PUBLIC, PASS(obj) :: GetBoundingEntity => obj_GetBoundingEntity
  !! Get the bounding entities of the mesh
  PROCEDURE, PASS(obj) :: GetNptrs1 => obj_GetNptrs1
  !! Get the global node numbers of the mesh
  PROCEDURE, PASS(obj) :: GetNptrs2 => obj_GetNptrs2
  !! Get the global node numbers of a mesh id
  GENERIC, PUBLIC :: GetNptrs => GetNptrs1, GetNptrs2
  !! Get the global node numbers
  PROCEDURE, PASS(obj) :: GetNptrs1_ => obj_GetNptrs1_
  !! Get the global node numbers without allocation
  PROCEDURE, PASS(obj) :: GetNptrs2_ => obj_GetNptrs2_
  !! Get the global node numbers of a mesh id
  PROCEDURE, PASS(obj) :: GetNptrs3_ => obj_GetNptrs3_
  !! Get the global node numbers of a list of elements
  GENERIC, PUBLIC :: GetNptrs_ => GetNptrs1_, GetNptrs2_, GetNptrs3_
  !! Get the global node numbers without allocation
  PROCEDURE, PUBLIC, PASS(obj) :: GetNptrsInBox => obj_GetNptrsInBox
  !! Get the global nodes in a bounding box
  PROCEDURE, PUBLIC, PASS(obj) :: GetNptrsInBox_ => obj_GetNptrsInBox_
  !! Get the global nodes in a bounding box without allocation
  PROCEDURE, PUBLIC, PASS(obj) :: &
    GetElemNumberInBox => obj_GetElemNumberInBox
  !! Get the elements around nodes in a box
  PROCEDURE, PUBLIC, PASS(obj) :: &
    GetElemNumberInBox_ => obj_GetElemNumberInBox_
  !! Get the elements around nodes in a box without allocation
  PROCEDURE, PUBLIC, PASS(obj) :: GetNodeNumInBox_ => obj_GetNodeNumInBox_
  !! Get the nodes in one or more boxes without allocation
  PROCEDURE, PUBLIC, PASS(obj) :: GetElemNumInBox_ => obj_GetElemNumInBox_
  !! Get the elements which have all nodes in a box, without allocation
  PROCEDURE, PUBLIC, PASS(obj) :: GetInternalNptrs => obj_GetInternalNptrs
  !! Get the global numbers of internal nodes
  PROCEDURE, PUBLIC, PASS(obj) :: GetInternalNptrs_ => obj_GetInternalNptrs_
  !! Get the global numbers of internal nodes without allocation
  PROCEDURE, PUBLIC, PASS(obj) :: GetBoundaryNptrs => obj_GetBoundaryNptrs
  !! Get the global numbers of boundary nodes
  PROCEDURE, PUBLIC, PASS(obj) :: isBoundaryNode => obj_isBoundaryNode
  !! Returns true if a node is a boundary node
  PROCEDURE, PASS(obj) :: isNodePresent1 => obj_isNodePresent1
  !! Returns true if a node is present in the mesh
  PROCEDURE, PASS(obj) :: isNodePresent2 => obj_isNodePresent2
  !! Returns true for each node present in the mesh
  GENERIC, PUBLIC :: isNodePresent => isNodePresent1, isNodePresent2
  !! Returns true if nodes are present
  PROCEDURE, PUBLIC, PASS(obj) :: GetNodeMask => obj_GetNodeMask
  !! Get a mask of the nodes present in the mesh
  PROCEDURE, PUBLIC, PASS(obj) :: isAnyNodePresent => obj_isAnyNodePresent
  !! Returns true if any of the nodes is present
  PROCEDURE, PUBLIC, PASS(obj) :: isAllNodePresent => obj_isAllNodePresent
  !! Returns true if all the nodes are present
  PROCEDURE, PUBLIC, PASS(obj) :: isElementPresent => obj_isElementPresent
  !! Returns true if an element is present
  PROCEDURE, PUBLIC, PASS(obj) :: isBoundaryElement => obj_isBoundaryElement
  !! Returns true if an element is a boundary element
  PROCEDURE, PUBLIC, PASS(obj) :: isDomainBoundaryElement => &
    obj_isDomainBoundaryElement
  !! Returns true if an element is a domain boundary element
  PROCEDURE, PUBLIC, PASS(obj) :: isDomainFacetElement => &
    obj_isDomainFacetElement
  !! Returns true if a facet element is a domain boundary facet
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalInternalNodes => &
    obj_GetTotalInternalNodes
  !! Get the number of internal nodes
  PROCEDURE, PASS(obj) :: GetTotalNodes1 => obj_GetTotalNodes1
  !! Get the number of nodes in the mesh
  PROCEDURE, PASS(obj) :: GetTotalNodes2 => obj_GetTotalNodes2
  !! Get the number of nodes of a mesh id
  PROCEDURE, PASS(obj) :: GetTotalNodes3 => obj_GetTotalNodes3
  !! Get the number of nodes of a list of elements
  GENERIC, PUBLIC :: GetTotalNodes => GetTotalNodes1, GetTotalNodes2, &
    GetTotalNodes3
  !! Get the number of nodes
  PROCEDURE, PASS(obj) :: GetTotalVertexNodes1 => obj_GetTotalVertexNodes1
  !! Get the number of vertex nodes
  PROCEDURE, PASS(obj) :: GetTotalVertexNodes2 => obj_GetTotalVertexNodes2
  !! Get the number of vertex nodes of a mesh id
  PROCEDURE, PASS(obj) :: GetTotalVertexNodes3 => obj_GetTotalVertexNodes3
  !! Get the number of vertex nodes of a list of elements
  PROCEDURE, PASS(obj) :: GetTotalVertexNodes4 => obj_GetTotalVertexNodes4
  !! Get the number of vertex nodes of an element
  GENERIC, PUBLIC :: GetTotalVertexNodes => GetTotalVertexNodes1, &
    GetTotalVertexNodes2, GetTotalVertexNodes3, GetTotalVertexNodes4
  !! Get the number of vertex nodes
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalFaces => obj_GetTotalFaces
  !! Get the number of faces in the mesh
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalEdges => obj_GetTotalEdges
  !! Get the number of edges in the mesh
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalCells => obj_Size
  !! Get the number of cells (elements)
  PROCEDURE, PASS(obj) :: GetTotalElements1 => obj_Size
  !! Get the total number of elements
  PROCEDURE, PASS(obj) :: GetTotalElements2 => obj_GetTotalElements2
  !! Get the number of elements of a mesh id
  PROCEDURE, PASS(obj) :: GetTotalElements3 => obj_GetTotalElements3
  !! Get the number of elements of mesh ids
  GENERIC, PUBLIC :: GetTotalElements => GetTotalElements1, &
    GetTotalElements2, GetTotalElements3
  !! Get the number of elements
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalBoundaryElements => &
    obj_GetTotalBoundaryElements
  !! Get the number of boundary elements
  PROCEDURE, PASS(obj) :: GetBoundingBox1 => obj_GetBoundingBox1
  !! Get the bounding box of the mesh
  PROCEDURE, PASS(obj) :: GetBoundingBox2 => obj_GetBoundingBox2
  !! Get the bounding box of node coordinates
  GENERIC, PUBLIC :: GetBoundingBox => GetBoundingBox1, &
    GetBoundingBox2
  !! Get the bounding box
  PROCEDURE, PUBLIC, PASS(obj) :: GetConnectivity => &
    obj_GetConnectivity
  !! Get the connectivity of an element
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: GetConnectivity1_ => &
    obj_GetConnectivity1_
  !! Get the connectivity of an element
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: GetConnectivity2_ => &
    obj_GetConnectivity2_
  !! Get all connectivities of an element
  GENERIC, PUBLIC :: GetConnectivity_ => GetConnectivity1_, &
    GetConnectivity2_
  !! Get the connectivity without allocation
  PROCEDURE, PUBLIC, PASS(obj) :: GetOrientation => obj_GetOrientation
  !! Get the orientation flags of an element
  PROCEDURE, PUBLIC, PASS(obj) :: GetCellOrientation => obj_GetCellOrientation
  !! Get the cell orientation of an element
  PROCEDURE, PUBLIC, PASS(obj) :: GetFaceOrientation => obj_GetFaceOrientation
  !! Get the face orientation of an element
  PROCEDURE, PUBLIC, PASS(obj) :: GetEdgeOrientation => obj_GetEdgeOrientation
  !! Get the edge orientation of an element
  PROCEDURE, PUBLIC, PASS(obj) :: GetNodeConnectivity => &
    obj_GetNodeConnectivity
  !! Get the vertex connectivity of all elements
  PROCEDURE, PASS(obj) :: GetLocalNodeNumber1 => &
    obj_GetLocalNodeNumber1
  !! Get the local numbers of global nodes
  PROCEDURE, PASS(obj) :: GetLocalNodeNumber2 => &
    obj_GetLocalNodeNumber2
  !! Get the local number of a global node
  GENERIC, PUBLIC :: GetLocalNodeNumber => GetLocalNodeNumber1, &
    GetLocalNodeNumber2
  !! Get local node numbers
  PROCEDURE, PUBLIC, PASS(obj) :: GetLocalNodeNumber_ => &
    obj_GetLocalNodeNumber1_
  !! Get the local numbers of global nodes without allocation
  PROCEDURE, PASS(obj) :: GetGlobalNodeNumber1 => &
    obj_GetGlobalNodeNumber1
  !! Get the global numbers of local nodes
  PROCEDURE, PASS(obj) :: GetGlobalNodeNumber2 => &
    obj_GetGlobalNodeNumber2
  !! Get the global number of a local node
  GENERIC, PUBLIC :: GetGlobalNodeNumber => GetGlobalNodeNumber1, &
    GetGlobalNodeNumber2
  !! Get global node numbers
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalBoundaryNodes => &
    obj_GetTotalBoundaryNodes
  !! Get the number of boundary nodes
  PROCEDURE, PASS(obj) :: GetGlobalElemNumber1 => obj_GetGlobalElemNumber1
  !! Get the global numbers of local elements
  PROCEDURE, PASS(obj) :: GetGlobalElemNumber2 => obj_GetGlobalElemNumber2
  !! Get the global number of a local element
  GENERIC, PUBLIC :: GetGlobalElemNumber => &
    GetGlobalElemNumber1, GetGlobalElemNumber2
  !! Get global element numbers
  PROCEDURE, PASS(obj) :: GetLocalElemNumber1 => obj_GetLocalElemNumber1
  !! Get the local numbers of global elements
  PROCEDURE, PASS(obj) :: GetLocalElemNumber2 => obj_GetLocalElemNumber2
  !! Get the local number of a global element
  GENERIC, PUBLIC :: GetLocalElemNumber => &
    GetLocalElemNumber1, GetLocalElemNumber2
  !! Get local element numbers
  PROCEDURE, PASS(obj) :: GetNodeToElements1 => obj_GetNodeToElements1
  !! Get the elements around a node
  PROCEDURE, PASS(obj) :: GetNodeToElements2 => obj_GetNodeToElements2
  !! Get the elements around a list of nodes
  GENERIC, PUBLIC :: GetNodeToElements => &
    GetNodeToElements1, GetNodeToElements2
  !! Get the elements around nodes
  PROCEDURE, PASS(obj) :: GetNodeToElements1_ => obj_GetNodeToElements1_
  !! Get the elements around a node without allocation
  PROCEDURE, PASS(obj) :: GetNodeToElements2_ => obj_GetNodeToElements2_
  !! Get the elements around nodes without allocation
  GENERIC, PUBLIC :: GetNodeToElements_ => &
    GetNodeToElements1_, GetNodeToElements2_
  !! Get the elements around nodes without allocation
  PROCEDURE, PASS(obj) :: GetNodeToNodes1 => obj_GetNodeToNodes1
  !! Get the nodes connected to a node
  PROCEDURE, PASS(obj) :: GetNodeToNodes2 => obj_GetNodeToNodes2
  !! Get the nodes connected to a list of nodes
  GENERIC, PUBLIC :: GetNodeToNodes => &
    GetNodeToNodes1, GetNodeToNodes2
  !! Get the nodes connected to nodes
  PROCEDURE, PASS(obj) :: GetNodeToNodes1_ => obj_GetNodeToNodes1_
  !! Get the nodes connected to a node without allocation
  PROCEDURE, PASS(obj) :: GetNodeToNodes2_ => obj_GetNodeToNodes2_
  !! Get the nodes connected to nodes without allocation
  GENERIC, PUBLIC :: GetNodeToNodes_ => &
    GetNodeToNodes1_, GetNodeToNodes2_
  !! Get the nodes connected to nodes without allocation
  PROCEDURE, PUBLIC, PASS(obj) :: GetElementToElements => &
    obj_GetElementToElements
  !! Get the elements around an element
  PROCEDURE, PASS(obj) :: GetElementToElements1_ => &
    obj_GetElementToElements1_
  !! Get the neighbour elements without allocation
  PROCEDURE, PASS(obj) :: GetElementToElements2_ => &
    obj_GetElementToElements2_
  !! Get the elements around an element without allocation
  GENERIC, PUBLIC :: GetElementToElements_ => GetElementToElements1_, &
    GetElementToElements2_
  !! Get the neighbours without allocation
  PROCEDURE, PUBLIC, PASS(obj) :: GetBoundaryElementData => &
    obj_GetBoundaryElementData
  !! Get the boundary facets of an element
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalFacetElements => &
    obj_GetTotalFacetElements
  !! Get the number of facet elements
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalBoundaryFacetElements => &
    obj_GetTotalBoundaryFacetElements
  !! Get the number of boundary facet elements
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalInternalFacetElements => &
    obj_GetTotalInternalFacetElements
  !! Get the number of internal facet elements
  PROCEDURE, PUBLIC, PASS(obj) :: GetMasterCellNumber => &
    obj_GetMasterCellNumber
  !! Get the master cell of a facet element
  PROCEDURE, PUBLIC, PASS(obj) :: GetSlaveCellNumber => &
    obj_GetSlaveCellNumber
  !! Get the slave cell of a facet element
  PROCEDURE, PUBLIC, PASS(obj) :: GetCellNumber => &
    obj_GetCellNumber
  !! Get the master and slave cells of a facet
  PROCEDURE, PUBLIC, PASS(obj) :: GetLocalFacetID => &
    obj_GetLocalFacetID
  !! Get the local facet ID of a facet element
  PROCEDURE, PUBLIC, PASS(obj) :: GetGlobalFaceNumber => &
    obj_GetGlobalFaceNumber
  !! Get the global face number of a local face
  PROCEDURE, PUBLIC, PASS(obj) :: GetGlobalEdgeNumber => &
    obj_GetGlobalEdgeNumber
  !! Get the global edge number of a local edge
  PROCEDURE, PUBLIC, PASS(obj) :: FindFace => obj_FindFace
  !! Find a face in an element
  PROCEDURE, PUBLIC, PASS(obj) :: FindEdge => obj_FindEdge
  !! Find an edge in an element
  PROCEDURE, PUBLIC, PASS(obj) :: GetFacetConnectivity => &
    obj_GetFacetConnectivity
  !! Get the connectivity of a facet of an element
  PROCEDURE, PUBLIC, PASS(obj) :: GetFacetConnectivity_ => &
    obj_GetFacetConnectivity_
  !! Get the connectivity of a facet without allocation
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalFacetConnectivity => &
    obj_GetTotalFacetConnectivity
  !! Get the number of nodes of a facet
  PROCEDURE, PASS(obj) :: GetOrder1 => obj_GetOrder1
  !! Get the largest order of the elements in the mesh
  PROCEDURE, PASS(obj) :: GetOrder2 => obj_GetOrder2
  !! Get the order of an element
  GENERIC, PUBLIC :: GetOrder => GetOrder1, GetOrder2
  !! Get the order of elements
  PROCEDURE, PUBLIC, PASS(obj) :: GetOrder_ => obj_GetOrder_
  !! Get the order of all elements
  PROCEDURE, PUBLIC, PASS(obj) :: GetNSD => obj_GetNSD
  !! Get the number of spatial dimensions
  PROCEDURE, PUBLIC, PASS(obj) :: GetXidimension => &
    obj_GetXidimension
  !! Get the dimension of the elements
  PROCEDURE, PUBLIC, PASS(obj) :: GetMaterial => obj_GetMaterial1
  !! Get the material id of a medium of an element
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalMaterial1 => obj_GetTotalMaterial1
  !! Get the number of media of an element
  GENERIC, PUBLIC :: GetTotalMaterial => GetTotalMaterial1
  !! Get the number of media of an element
  PROCEDURE, PUBLIC, PASS(obj) :: GetParam => obj_GetParam
  !! Get the parameters of the mesh
  PROCEDURE, PUBLIC, PASS(obj) :: GetMinElemNumber => obj_GetMinElemNumber
  !! Get the minimum element number
  PROCEDURE, PUBLIC, PASS(obj) :: GetMaxElemNumber => obj_GetMaxElemNumber
  !! Get the maximum element number
  PROCEDURE, PUBLIC, PASS(obj) :: GetMinNodeNumber => obj_GetMinNodeNumber
  !! Get the minimum node number
  PROCEDURE, PUBLIC, PASS(obj) :: GetMaxNodeNumber => obj_GetMaxNodeNumber
  !! Get the maximum node number

  PROCEDURE, PUBLIC, PASS(obj) :: isInit => obj_isInit
  !! Returns true if the mesh is initiated
  PROCEDURE, PUBLIC, PASS(obj) :: isNodeToElements => obj_isNodeToElements
  !! Returns true if node to elements data is initiated
  PROCEDURE, PUBLIC, PASS(obj) :: isNodeToNodes => obj_isNodeToNodes
  !! Returns true if node to nodes data is initiated
  PROCEDURE, PUBLIC, PASS(obj) :: isExtraNodeToNodes => obj_isExtraNodeToNodes
  !! Returns true if extra node to nodes data is initiated
  PROCEDURE, PUBLIC, PASS(obj) :: isElementToElements => &
    obj_isElementToElements
  !! Returns true if element to elements data is initiated
  PROCEDURE, PUBLIC, PASS(obj) :: isEdgeConnectivity => obj_isEdgeConnectivity
  !! Returns true if the edge connectivity is initiated
  PROCEDURE, PUBLIC, PASS(obj) :: isFaceConnectivity => obj_isFaceConnectivity
  !! Returns true if the face connectivity is initiated
  PROCEDURE, PUBLIC, PASS(obj) :: isBoundaryData => obj_isBoundaryData
  !! Returns true if the boundary data is initiated
  PROCEDURE, PUBLIC, PASS(obj) :: isFacetData => obj_isFacetData
  !! Returns true if the facet data is initiated
  PROCEDURE, PUBLIC, PASS(obj) :: isElementActive => obj_isElementActive
  !! Returns true if an element is active
  PROCEDURE, PUBLIC, PASS(obj) :: GetFacetParam => obj_GetFacetParam
  !! Get the parameters of a facet element
  PROCEDURE, PASS(obj) :: GetTotalEntities1 => obj_GetTotalEntities1
  !! Get the number of entities of an element
  PROCEDURE, PASS(obj) :: GetTotalEntities2 => obj_GetTotalEntities2
  !! Get the number of entities of the mesh
  GENERIC, PUBLIC :: GetTotalEntities => GetTotalEntities1, GetTotalEntities2
  !! Get the number of entities
  PROCEDURE, PASS(obj) :: GetNodeCoord1 => obj_GetNodeCoord1
  !! Get node coordinates
  PROCEDURE, PASS(obj) :: GetNodeCoord2 => obj_GetNodeCoord2
  !! Get the coordinates of all nodes
  PROCEDURE, PASS(obj) :: GetNodeCoord3 => obj_GetNodeCoord3
  !! Get the coordinates of the nodes of an element
  PROCEDURE, PASS(obj) :: GetNodeCoord4 => obj_GetNodeCoord4
  !! Get the coordinates of a list of nodes
  PROCEDURE, PASS(obj) :: GetNodeCoord5 => obj_GetNodeCoord5
  !! Get the coordinates of a node

  GENERIC, PUBLIC :: GetNodeCoord => GetNodeCoord1, GetNodeCoord2, &
    GetNodeCoord3, GetNodeCoord4, GetNodeCoord5
  !! Get node coordinates
  PROCEDURE, PASS(obj) :: GetNearestNode1 => obj_GetNearestNode1
  !! Get the node nearest to a point
  PROCEDURE, PASS(obj) :: GetNearestNode2 => obj_GetNearestNode2
  !! Get the nn nodes nearest to a point
  GENERIC, PUBLIC :: GetNearestNode => GetNearestNode1, GetNearestNode2
  !! Get the nearest nodes to a point
  PROCEDURE, PUBLIC, PASS(obj) :: GetMaxNodeToElements => &
    obj_GetMaxNodeToElements
  !! Get the maximum number of elements around a node
  PROCEDURE, PUBLIC, PASS(obj) :: GetMaxElementToElements => &
    obj_GetMaxElementToElements
  !! Get the maximum number of elements around an element
  PROCEDURE, PUBLIC, PASS(obj) :: GetMaxNodeToNodes => &
    obj_GetMaxNodeToNodes
  !! Get the maximum number of nodes around a node
  PROCEDURE, PUBLIC, PASS(obj) :: GetVtkUnstructuredGridData => &
    obj_GetVtkUnstructuredGridData
  !! Get unstructured grid data for vtk

  ! @SetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: SetShowTime => obj_SetShowTime
  !! Set the showTime option
  PROCEDURE, PASS(obj) :: SetNodeCoord1 => obj_SetNodeCoord1
  !! Set the coordinates of all nodes
  PROCEDURE, PASS(obj) :: SetNodeCoord2 => obj_SetNodeCoord2
  !! Set the coordinates of a list of nodes
  GENERIC, PUBLIC :: SetNodeCoord => SetNodeCoord1, SetNodeCoord2
  !! Set the node coordinates
  PROCEDURE, PASS(obj) :: SetBoundingBox1 => obj_SetBoundingBox1
  !! Set the bounding box parameters of the mesh
  PROCEDURE, PASS(obj) :: SetBoundingBox2 => obj_SetBoundingBox2
  !! Set the bounding box parameters from node coordinates
  GENERIC, PUBLIC :: SetBoundingBox => SetBoundingBox1, &
    SetBoundingBox2
  !! Set the bounding box parameters
  PROCEDURE, PASS(obj) :: SetSparsity1 => obj_SetSparsity1
  !! Set the sparsity pattern of a matrix
  PROCEDURE, PASS(obj) :: SetSparsity2 => obj_SetSparsity2
  !! Set the sparsity pattern of a matrix
  PROCEDURE, PASS(obj) :: SetSparsity3 => obj_SetSparsity3
  !! Set the sparsity pattern between two meshes
  PROCEDURE, PASS(obj) :: SetSparsity4 => obj_SetSparsity4
  !! Set the sparsity pattern between two meshes with number maps
  GENERIC, PUBLIC :: SetSparsity => SetSparsity1, SetSparsity2, &
    SetSparsity3, SetSparsity4
  !! Set the sparsity pattern of a matrix
  PROCEDURE, PASS(obj) :: SetTotalMedium1 => obj_SetTotalMedium1
  !! Set the number of media of an element
  PROCEDURE, PASS(obj) :: SetTotalMedium2 => obj_SetTotalMedium2
  !! Set the number of media of all elements
  GENERIC, PUBLIC :: SetTotalMedium => SetTotalMedium1, SetTotalMedium2
  !! Set the number of media of elements
  PROCEDURE, PASS(obj) :: SetMaterial1 => obj_SetMaterial1
  !! Set the material of a medium in an entity
  PROCEDURE, PASS(obj) :: SetMaterial2 => obj_SetMaterial2
  !! Set the material of a medium in all elements
  PROCEDURE, PASS(obj) :: SetMaterial3 => obj_SetMaterial3
  !! Set the material of a medium in an element
  GENERIC, PUBLIC :: SetMaterial => SetMaterial1, SetMaterial2, &
    SetMaterial3
  !! Set the material of a medium
  PROCEDURE, PUBLIC, PASS(obj) :: SetFacetElementType => &
    obj_SetFacetElementType
  !! Set the element type of an element
  PROCEDURE, PUBLIC, PASS(obj) :: SetQuality => obj_SetQuality
  !! Compute quality measures of the elements
  PROCEDURE, PUBLIC, PASS(obj) :: SetParam => obj_SetParam
  !! Set the parameters of the mesh
  PROCEDURE, PUBLIC, PASS(obj) :: SetFacetParam => obj_SetFacetParam
  !! Set the parameters of a facet element

  ! @IOMethods
  PROCEDURE, PUBLIC, PASS(obj) :: IMPORT => obj_Import
  !! Import the mesh from a HDF5 mesh file
  PROCEDURE, PUBLIC, PASS(obj) :: Export => obj_Export
  !! Export the mesh to a HDF5 file
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the content of the mesh
  PROCEDURE, PUBLIC, PASS(obj) :: DisplayNodeData => &
    obj_DisplayNodeData
  !! Display the node data
  PROCEDURE, PUBLIC, PASS(obj) :: DisplayElementData => &
    obj_DisplayElementData
  !! Display the element data
  PROCEDURE, PUBLIC, PASS(obj) :: DisplayFacetData => &
    obj_DisplayFacetData
  !! Display the facet data
  PROCEDURE, PUBLIC, PASS(obj) :: DisplayInternalFacetData => &
    obj_DisplayInternalFacetData
  !! Display the internal facet data
  PROCEDURE, PUBLIC, PASS(obj) :: DisplayBoundaryFacetData => &
    obj_DisplayBoundaryFacetData
  !! Display the boundary facet data
  PROCEDURE, PUBLIC, PASS(obj) :: DisplayMeshInfo => &
    obj_DisplayMeshInfo
  !! Display the statistics of the mesh

  ! @VTKMethods
  PROCEDURE, PUBLIC, PASS(obj) :: ExportToVTK => obj_ExportToVTK
  !! Export the mesh to a VTK file
  PROCEDURE, PUBLIC, PASS(obj) :: WriteData_vtk => obj_WriteData_vtk
  !! Write the mesh in a VTK file (.vtu)
  PROCEDURE, PUBLIC, PASS(obj) :: WriteData_vtk_r1 => obj_WriteData_vtk_r1
  !! Write the mesh and a scalar nodal data
  PROCEDURE, PUBLIC, PASS(obj) :: WriteData_vtk_r2 => obj_WriteData_vtk_r2
  !! Write the mesh and nodal data
  PROCEDURE, PUBLIC, PASS(obj) :: WriteData_vtk_r3 => obj_WriteData_vtk_r3
  !! Write the mesh and vector nodal data
  GENERIC, PUBLIC :: WriteData => WriteData_vtk, WriteData_vtk_r1, &
    WriteData_vtk_r2, WriteData_vtk_r3
  !! Write the mesh (and data) in a VTK file
END TYPE AbstractMesh_

!----------------------------------------------------------------------------
!                                                   AbstractMeshPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Pointer to a mesh
!
! `ptr` points to an `AbstractMesh_` object.
!
! See also: [[AbstractMeshPointerDeallocate]]

TYPE :: AbstractMeshPointer_
  CLASS(AbstractMesh_), POINTER :: ptr => NULL()
END TYPE AbstractMeshPointer_

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-18
! summary: Initiate the mesh from a HDF5 mesh file
!
! Reads a mesh from an HDF5 mesh file into `obj`.
!
! The routine does these steps in order.
!
! 1. It deallocates `obj`.
! 2. It reads the mesh with [[obj_Import]].
! 3. It marks `obj` as initiated.
!
! - If `dim` is absent, the routine reads the mesh stored in `group`.
! - If you pass `dim`, it reads all entities of dimension `dim`.
! - If you pass `dim` and `entities`, it reads these entities.
!
! The mesh keeps the global node and element numbers of the file.
! The routine also builds the element to elements data. This data marks
! the boundary elements and the boundary nodes.
!
! See also: [[obj_Import]], [[obj_Deallocate]],
!   [[obj_InitiateElementToElements]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj, hdf5, group, dim, entities)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! mesh file, open with read access
    CHARACTER(*), INTENT(IN), OPTIONAL :: group
    !! group in the mesh file; default is the root
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dim
    !! dimension of the entities: 0 points, 1 curves, 2 surfaces, 3 volumes
    INTEGER(I4B), INTENT(IN), OPTIONAL :: entities(:)
    !! entity numbers of dimension `dim`
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                             Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Deallocate the data of the mesh
!
! Frees all data of the mesh and resets its counters to zero.
! Afterwards `IsEmpty` is true and `IsInit` is false.
!
! The routine also frees the kdtree, see [[obj_DeallocateKdtree]].
!
! @warning
! The routine frees the node and element data. Do not use a pointer from
! [[obj_GetElemDataPointer]] afterwards.
! @endwarning
!
! Changes:
!   - 2026-12-19: The routine frees the kdtree. Before, a mesh read into the
!     same object was searched with the tree of the old mesh.
!   - 2026-12-20: The routine frees the node and element data. Before, each
!     mesh leaked them.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/Deallocate_test_1.F90)
!
! See also: [[obj_Initiate]], [[obj_isEmpty]], [[obj_DeallocateKdtree]]

INTERFACE AbstractMeshDeallocate
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
  END SUBROUTINE obj_Deallocate
END INTERFACE AbstractMeshDeallocate

!----------------------------------------------------------------------------
!                                                 isEmpty@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-31
! summary: Returns true if the mesh is empty
!
! The mesh is empty when it has no elements or no nodes.
!
! Returns:
!   ans : LOGICAL(LGT) - true if the mesh has no elements or no nodes
!
! See also: [[obj_Deallocate]], [[obj_isInit]]

INTERFACE
  MODULE FUNCTION obj_isEmpty(obj) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    LOGICAL(LGT) :: ans
    !! true if the mesh has no elements or no nodes
  END FUNCTION obj_isEmpty
END INTERFACE

!----------------------------------------------------------------------------
!                           InitiateDynamicDataStructure@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-31
! summary: Initiate the dynamic data structure of the mesh
!
! Stores the element data and the node data of the mesh in linked lists
! and in binary trees. The routine does not change the static data.
! It returns at once if the mesh has no elements.
!
! @note
! Call [[obj_Initiate]] first.
! @endnote

INTERFACE
  MODULE SUBROUTINE obj_InitiateDynamicDataStructure(obj)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
  END SUBROUTINE obj_InitiateDynamicDataStructure
END INTERFACE

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-10
! summary: Deallocate the kdtree of the mesh
!
! Frees the kdtree of the mesh and the stored search results.
! The routine does nothing if there is no kdtree.
!
! [[obj_Deallocate]] calls this routine.
!
! Changes:
!   - 2026-12-20: The routine frees the tree object. Before, it freed only
!     the content of the tree.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/Deallocate_test_1.F90)
!
! See also: [[obj_InitiateKdtree]], [[obj_GetNearestNode1]]

INTERFACE
  MODULE SUBROUTINE obj_DeallocateKdtree(obj)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
  END SUBROUTINE obj_DeallocateKdtree
END INTERFACE

!----------------------------------------------------------------------------
!                                               Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-16
! summary: Deallocate an array of mesh pointers
!
! Frees every mesh in an array of mesh pointers. Then it deallocates the
! array.
!
! For each associated pointer, the routine deallocates the mesh data. It
! then frees the mesh object.
!
! @warning
! The array must own its meshes. Each pointer must come from `ALLOCATE`,
! for example from `FEMesh_Pointer`. It must not point to a `TARGET`
! variable. Two entries must not point to the same mesh. Other pointers
! to these meshes dangle after the call.
! @endwarning
!
! Changes:
!   - 2026-10-23: The routine frees the mesh objects. They leaked before.

INTERFACE
  MODULE SUBROUTINE AbstractMeshPointerDeallocate(obj)
    TYPE(AbstractMeshPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! array of mesh pointers
  END SUBROUTINE AbstractMeshPointerDeallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Import@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-18
! summary: Import the mesh from a HDF5 mesh file
!
! Reads the mesh from an HDF5 mesh file into `obj`.
!
! - If `dim` is absent, the routine reads the mesh stored in `group`.
! - If you pass `dim`, it reads all entities of dimension `dim`.
! - If you pass `dim` and `entities`, it reads these entities.
!
! After reading, the routine builds the element to elements data.
!
! @note
! `Import` does not deallocate `obj` and does not mark it as initiated.
! Use [[obj_Initiate]] for that.
! @endnote
!
! The file stores the node coordinates in any order. Its dataset
! `local_nptrs` gives the column of each global node.
!
! Changes:
!   - 2026-12-19: The coordinates follow `local_nptrs`. Before, the nodes
!     got wrong coordinates if the file did not list them as 1, 2, 3, ...
!     If `dim` is absent, the routine also counts the element topologies.
!   - 2026-12-20: If several entities are read, the bounding box covers
!     all of them. Before, it was the box of the last one.
!     The numbers of the bounding entities can have gaps. Before, the
!     routine wrote outside an array.
!   - 2027-01-02: The routine calls no `realloc` with size 0 when it
!     collects the bounding entities. Before, it did for entities without
!     bounding entities, such as points. A debug build did it also for
!     the first entity with bounding entities (#1995).
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/Import_test_1.F90)
! - [test 2](|classes|AbstractMesh/examples/Import_test_2.F90)
! - [test 3](|classes|AbstractMesh/examples/Import_test_3.F90)
! - [test 4](|classes|AbstractMesh/examples/Import_test_4.F90)
!   points, curves and the surface of a square
!
! See also: [[obj_Initiate]]

INTERFACE AbstractMeshImport
  MODULE SUBROUTINE obj_Import(obj, hdf5, group, dim, entities)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! mesh file, open with read access
    CHARACTER(*), INTENT(IN), OPTIONAL :: group
    !! group in the mesh file; default is the root
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dim
    !! dimension of the entities: 0 points, 1 curves, 2 surfaces, 3 volumes
    INTEGER(I4B), INTENT(IN), OPTIONAL :: entities(:)
    !! entity numbers of dimension `dim`
  END SUBROUTINE obj_Import
END INTERFACE AbstractMeshImport

!----------------------------------------------------------------------------
!                                                    GetNodeCoord@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Read the node coordinates of the mesh from a mesh file
!
! Reads the coordinates of all nodes of the mesh from an HDF5 file.
! The routine reallocates `nodeCoord` to the shape `[3, n]`. Here `n` is
! the number of nodes of the mesh. Column `i` holds the coordinates of
! the local node `i`.
!
! The routine looks for the `nodeCoord` dataset in three places.
!
! 1. `group` itself, if it is a dataset.
! 2. The dataset `nodeCoord` inside `group`.
! 3. The dataset `nodeCoord` inside the parent group of `group`.
!
! @note
! Call [[obj_Initiate]] first. Open the file with read access.
! @endnote
!
! `GetNodeCoord` is a generic method. Other forms return the coordinates
! of all nodes. They also return the coordinates of the nodes of an
! element or of a list of nodes.
!
! Changes:
!   - 2026-12-19: The coordinates follow the dataset `local_nptrs`.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/Import_test_1.F90)
!
! See also: [[obj_GetNodeCoord2]], [[obj_GetNodeCoord3]],
!   [[obj_GetNodeCoord4]], [[obj_GetNodeCoord5]]

INTERFACE
  MODULE SUBROUTINE obj_GetNodeCoord1(obj, nodeCoord, hdf5, group)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: nodeCoord(:, :)
    !! node coordinates in `xiJ` format; the routine reallocates it
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! mesh file, open with read access
    CHARACTER(*), INTENT(IN) :: group
    !! group in the mesh file
  END SUBROUTINE obj_GetNodeCoord1
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Export@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Export the mesh to a HDF5 file
!
! This routine will write the mesh to a group of an HDF5 file.
! It is not implemented yet and writes nothing. Debug builds raise an
! error.
!
! @todo
! Write the mesh in the format that [[obj_Import]] reads.
! @endtodo

INTERFACE
  MODULE SUBROUTINE obj_Export(obj, hdf5, group)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file, open with write access
    CHARACTER(*), INTENT(IN) :: group
    !! group in the HDF5 file
  END SUBROUTINE obj_Export
END INTERFACE

!----------------------------------------------------------------------------
!                                                     ExportToVTK@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Export the mesh to a VTK file
!
! Writes the mesh as one piece of a VTK unstructured grid file.
!
! If `vtk` is not initiated, the routine creates a new file named
! `filename`. In that case you must pass `filename`.
!
! The routine does these steps in order.
!
! 1. If `opentag` is true, it writes the `Piece` tag.
! 2. It writes the points. It uses `nodeCoord` if given. Otherwise it
!    uses the node coordinates of the mesh.
! 3. If `content` is true, it writes the cells.
! 4. If `closetag` is true, it closes the `Piece` tag.
!
! All three flags are true by default.
!
! The file has all nodes of the mesh, but only the active elements.
!
! @note
! `nodeCoord` must have the shape `[3, n]`, where `n` is the number of
! nodes of the mesh.
! @endnote
!
! Changes:
!   - 2026-12-20: The cells are the active elements. Before, the file
!     counted the inactive elements, and their data were undefined.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ExportToVTK_test_1.F90)
! - [test 2](|classes|FEMesh/examples/WriteData_test_1.F90)
!
! See also: [[obj_WriteData_vtk]]

INTERFACE
  MODULE SUBROUTINE obj_ExportToVTK(obj, vtk, nodeCoord, filename, &
                                    opentag, content, closetag)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    TYPE(VTKFile_), INTENT(INOUT) :: vtk
    !! VTK file
    REAL(DFP), INTENT(IN), OPTIONAL :: nodeCoord(:, :)
    !! node coordinates in `xiJ` format, shape `[3, n]` with `n` nodes
    CHARACTER(*), INTENT(IN), OPTIONAL :: filename
    !! name of the VTK file, needed if `vtk` is not initiated
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: opentag
    !! if true (default), write the Piece tag
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: closetag
    !! if true (default), close the Piece tag
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: content
    !! if true (default), write the cells
  END SUBROUTINE obj_ExportToVTK
END INTERFACE

!----------------------------------------------------------------------------
!                                                       WriteData@VTKMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-04
! summary: Write the mesh in a VTK file (.vtu)
!
! Writes the mesh to a new VTK unstructured grid file (`.vtu`).
! The file uses the binary appended format.
!
! This form writes the mesh without nodal data. The other forms of the
! generic method `WriteData` also write nodal data. See
! [[obj_WriteData_vtk_r1]], [[obj_WriteData_vtk_r2]] and
! [[obj_WriteData_vtk_r3]].
!
! The file has only the active elements, see [[obj_ExportToVTK]].
!
! Changes:
!   - 2026-12-20: `filename` is not optional. Before, the routine used it
!     without a check.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ExportToVTK_test_1.F90)
! - [test 2](|classes|FEMesh/examples/WriteData_test_1.F90)
!
! See also: [[obj_WriteData_vtk_r1]], [[obj_WriteData_vtk_r2]],
!   [[obj_WriteData_vtk_r3]], [[obj_ExportToVTK]]

INTERFACE
  MODULE SUBROUTINE obj_WriteData_vtk(obj, filename)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    CHARACTER(*), INTENT(IN) :: filename
    !! name of the VTK file
  END SUBROUTINE obj_WriteData_vtk
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Write the mesh and a scalar nodal data
!
! Writes the mesh and one scalar value per node to a new VTK file.
! The file holds the data as point data named `dataName`.
!
! Changes:
!   - 2026-12-20: The file has only the active elements. The routine
!     deallocates its VTK file object. `filename` is not optional.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ExportToVTK_test_1.F90)
! - [test 2](|classes|FEMesh/examples/WriteData_test_1.F90)
!
! See also: [[obj_WriteData_vtk]]

INTERFACE
  MODULE SUBROUTINE obj_WriteData_vtk_r1(obj, filename, DATA, dataName)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    CHARACTER(*), INTENT(IN) :: filename
    !! name of the VTK file
    REAL(DFP), INTENT(IN) :: DATA(:)
    !! nodal data, `SIZE(DATA)` is the number of nodes
    TYPE(String), INTENT(IN) :: dataName
    !! name of the data
  END SUBROUTINE obj_WriteData_vtk_r1
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Write the mesh and nodal data
!
! Writes the mesh and nodal data to a new VTK file.
! The file holds the data as point data.
!
! - By default, row `i` of `DATA` is one scalar data named `dataNames(i)`.
! - If `isSingleData` is true, `DATA` is one data with `SIZE(DATA, 1)`
!   components per node. Its name is `dataNames(1)`.
!
! Changes:
!   - 2026-12-20: The file has only the active elements. The routine
!     deallocates its VTK file object. `filename` is not optional.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ExportToVTK_test_1.F90)
! - [test 2](|classes|FEMesh/examples/WriteData_test_1.F90)
!
! See also: [[obj_WriteData_vtk]]

INTERFACE
  MODULE SUBROUTINE obj_WriteData_vtk_r2(obj, filename, DATA, dataNames, &
                                         isSingleData)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    CHARACTER(*), INTENT(IN) :: filename
    !! name of the VTK file
    REAL(DFP), INTENT(IN) :: DATA(:, :)
    !! nodal data, rows are data (or components), columns are nodes
    ! row: number of data or number of components of data
    ! column: number of nodes in mesh
    TYPE(String), INTENT(IN) :: dataNames(:)
    !! names of the data
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isSingleData
    !! if true, `DATA` is one data with `SIZE(DATA, 1)` components;
    !! default is false
  END SUBROUTINE obj_WriteData_vtk_r2
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Write the mesh and vector nodal data
!
! Writes the mesh and vector nodal data to a new VTK file.
! The file holds the data as point data.
!
! `DATA(i, :, :)` is data `i`. It has `SIZE(DATA, 2)` components at each
! node. Its name is `dataNames(i)`.
!
! Changes:
!   - 2026-12-20: The file has only the active elements. The routine
!     deallocates its VTK file object. `filename` is not optional.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ExportToVTK_test_1.F90)
! - [test 2](|classes|FEMesh/examples/WriteData_test_1.F90)
!
! See also: [[obj_WriteData_vtk]]

INTERFACE
  MODULE SUBROUTINE obj_WriteData_vtk_r3(obj, filename, DATA, dataNames)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    CHARACTER(*), INTENT(IN) :: filename
    !! name of the VTK file
    REAL(DFP), INTENT(IN) :: DATA(:, :, :)
    !! nodal data, `DATA(i, :, :)` is data `i` with `SIZE(DATA, 2)`
    !! components
    ! dim1: number of data
    ! dim2: number of components of each data
    ! dim3: number of nodes in mesh
    TYPE(String), INTENT(IN) :: dataNames(:)
    !! names of the data
  END SUBROUTINE obj_WriteData_vtk_r3
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Display the content of the mesh
!
! Prints the message `msg` and then the state of the mesh.
!
! The output lists these items.
!
! 1. Whether the mesh is ready for use. If not, the routine stops here.
! 2. The status flags of the mesh data, such as the element to elements
!    data and the facet data.
! 3. The number of elements of each topology and the topologies present.
! 4. The number of nodes, edges, faces and elements.
! 5. The element and node number ranges and the bounding box.
! 6. The optional arrays that exist, with their sizes.
!
! It does not print the data of single nodes, elements or facets. Use
! [[obj_DisplayNodeData]], [[obj_DisplayElementData]] or
! [[obj_DisplayFacetData]] for that.
!
! See also: [[obj_DisplayMeshInfo]], [[obj_DisplayNodeData]],
!   [[obj_DisplayElementData]], [[obj_DisplayFacetData]]

INTERFACE AbstractMeshDisplay
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed first
    INTEGER(I4B), INTENT(IN), OPTIONAL :: unitno
    !! unit number of the output; default is stdout
  END SUBROUTINE obj_Display
END INTERFACE AbstractMeshDisplay

!----------------------------------------------------------------------------
!                                              DisplayNodeData@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Display the node data
!
! Prints the message `msg` and then the data of every node of the mesh.
! A blank line separates the nodes.
!
! See also: [[obj_Display]]

INTERFACE
  MODULE SUBROUTINE obj_DisplayNodeData(obj, msg, unitno)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed first
    INTEGER(I4B), INTENT(IN), OPTIONAL :: unitno
    !! unit number of the output; default is stdout
  END SUBROUTINE obj_DisplayNodeData
END INTERFACE

!----------------------------------------------------------------------------
!                                              DisplayElementData@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Display the element data
!
! Prints the message `msg` and then the data of one element.
!
! If `globalElement` is absent, it prints the data of every element.
! A blank line separates the elements.
!
! See also: [[obj_Display]]

INTERFACE
  MODULE SUBROUTINE obj_DisplayElementData(obj, msg, unitno, globalElement, &
                                           islocal)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed first
    INTEGER(I4B), INTENT(IN), OPTIONAL :: unitno
    !! unit number of the output; default is stdout
    INTEGER(I4B), INTENT(IN), OPTIONAL :: globalElement
    !! global element number, or local if `islocal` is true;
    !! if absent, the routine prints all elements
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number;
    !! default is false
  END SUBROUTINE obj_DisplayElementData
END INTERFACE

!----------------------------------------------------------------------------
!                                              DisplayFacetData@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Display the internal facet data
!
! Prints the message `msg` and then the data of the internal facets.
! An internal facet has two elements of the mesh on its sides.
!
! The routine first reports whether the facet data exists. If it does
! not, it prints nothing else. Call [[obj_InitiateFacetElements]] first.
!
! Changes:
!   - 2026-12-20: The routine prints only the internal facets. Before, it
!     printed every facet.
!
! See also: [[obj_Display]]

INTERFACE
  MODULE SUBROUTINE obj_DisplayInternalFacetData(obj, msg, unitno)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed first
    INTEGER(I4B), INTENT(IN), OPTIONAL :: unitno
    !! unit number of the output; default is stdout
  END SUBROUTINE obj_DisplayInternalFacetData
END INTERFACE

!----------------------------------------------------------------------------
!                                              DisplayFacetData@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Display the facet data
!
! Prints the message `msg` and then the data of every facet element.
!
! The routine first reports whether the facet data exists. If it does
! not, it prints nothing else. Call [[obj_InitiateFacetElements]] first.
!
! See also: [[obj_Display]]

INTERFACE
  MODULE SUBROUTINE obj_DisplayFacetData(obj, msg, unitno)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed first
    INTEGER(I4B), INTENT(IN), OPTIONAL :: unitno
    !! unit number of the output; default is stdout
  END SUBROUTINE obj_DisplayFacetData
END INTERFACE

!----------------------------------------------------------------------------
!                                        DisplayBoundaryFacetData@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Display the boundary facet data
!
! Prints the message `msg` and then the data of the boundary facets.
! This covers the facets on the boundary of the mesh and the facets on
! the domain boundary.
!
! The routine first reports whether the facet data exists. If it does
! not, it prints nothing else. Call [[obj_InitiateFacetElements]] first.
!
! Changes:
!   - 2026-12-20: The routine prints only the boundary facets. Before, it
!     printed every facet.
!
! See also: [[obj_Display]]

INTERFACE
  MODULE SUBROUTINE obj_DisplayBoundaryFacetData(obj, msg, unitno)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed first
    INTEGER(I4B), INTENT(IN), OPTIONAL :: unitno
    !! unit number of the output; default is stdout
  END SUBROUTINE obj_DisplayBoundaryFacetData
END INTERFACE

!----------------------------------------------------------------------------
!                                               DisplayMeshInfo@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-31
! summary: Display the statistics of the mesh
!
! Prints `msg`, then the total number of nodes, elements, edges and faces.
! The output goes to `unitno`, or to the screen if `unitno` is absent.
!
! See also: [[obj_Display]]

INTERFACE
  MODULE SUBROUTINE obj_DisplayMeshInfo(obj, msg, unitno)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed first
    INTEGER(I4B), INTENT(IN), OPTIONAL :: unitno
    !! unit number of the output; default is stdout
  END SUBROUTINE obj_DisplayMeshInfo
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetNodeCoord2@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-24
! summary: Get the coordinates of all nodes
!
! Returns the coordinates of all nodes of the mesh.
! Column `i` of `nodeCoord` holds the coordinates of local node `i`.
! `ncol` is the total number of nodes.
! `nrow` is the number of coordinates of each node.
!
! See also: [[obj_GetNodeCoord1]]

INTERFACE
  MODULE SUBROUTINE obj_GetNodeCoord2(obj, nodeCoord, nrow, ncol)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    REAL(DFP), INTENT(INOUT) :: nodeCoord(:, :)
    !! node coordinates in `xiJ` format; `SIZE(nodeCoord, 2)` must be at
    !! least the number of nodes
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written
  END SUBROUTINE obj_GetNodeCoord2
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetNodeCoord@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-24
! summary: Get the coordinates of the nodes of an element
!
! Returns the coordinates of the nodes of one element.
! Column `i` of `nodeCoord` holds the coordinates of node `i` in the
! element connectivity.
! If `islocal` is true, `globalElement` is a local element number.
!
! See also: [[obj_GetNodeCoord1]]

INTERFACE
  MODULE SUBROUTINE obj_GetNodeCoord3(obj, nodeCoord, nrow, &
                                      ncol, globalElement, islocal)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    REAL(DFP), INTENT(INOUT) :: nodeCoord(:, :)
    !! node coordinates in `xiJ` format
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! nrow - number of rows written
    !! ncol - number of columns written
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
  END SUBROUTINE obj_GetNodeCoord3
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetNodeCoord@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-24
! summary: Get the coordinates of a list of nodes
!
! Returns the coordinates of the nodes listed in `globalNode`.
! Column `i` of `nodeCoord` holds the coordinates of node `globalNode(i)`.
! If `islocal` is true, `globalNode` holds local node numbers.
!
! See also: [[obj_GetNodeCoord1]]

INTERFACE
  MODULE SUBROUTINE obj_GetNodeCoord4(obj, nodeCoord, nrow, ncol, &
                                      globalNode, islocal)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    REAL(DFP), INTENT(INOUT) :: nodeCoord(:, :)
    !! node coordinates in `xiJ` format
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! nrow - number of rows written
    !! ncol - number of columns written
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! global node numbers, or local if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, the given element or node number is a local number; default is
    !! false
  END SUBROUTINE obj_GetNodeCoord4
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetNodeCoord@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-24
! summary: Get the coordinates of a node
!
! Returns the coordinates of one node in `nodeCoord`.
! `tsize` is the number of coordinates written.
! If `islocal` is true, `globalNode` is a local node number.
!
! See also: [[obj_GetNodeCoord1]]

INTERFACE
  MODULE SUBROUTINE obj_GetNodeCoord5(obj, nodeCoord, tsize, &
                                      globalNode, islocal)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    REAL(DFP), INTENT(INOUT) :: nodeCoord(:)
    !! coordinates of the node
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of coordinates written
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! global node number, or local node number if islocal is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, the given element or node number is a local number; default is
    !! false
  END SUBROUTINE obj_GetNodeCoord5
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetNearestNode@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-10
! summary: Get the node nearest to a point
!
! Returns the global node number and the coordinates of the node nearest
! to the point `qv`.
! The routine reads the first `obj%nsd` entries of `qv` and ignores the
! rest. It creates the k-d tree on the first call if none exists.
!
! See also: [[obj_GetNearestNode2]], [[obj_InitiateKdtree]]

INTERFACE
  MODULE SUBROUTINE obj_GetNearestNode1(obj, qv, x, globalNode)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    REAL(DFP), INTENT(IN) :: qv(:)
    !! coordinates of the query point, SIZE(qv) >= nsd
    REAL(DFP), INTENT(INOUT) :: x(:)
    !! coordinates of the nearest node, SIZE(x) >= 3
    INTEGER(I4B), INTENT(OUT) :: globalNode
    !! global node number of the nearest node
  END SUBROUTINE obj_GetNearestNode1
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetNearestNode@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-11
! summary: Get the nn nodes nearest to a point
!
! Returns the `nn` nodes nearest to the point `qv`.
! It gives their global node numbers and coordinates.
! It creates the k-d tree on the first call if none exists.
! The order of the `nn` nodes is not fixed.
!
! See also: [[obj_GetNearestNode1]], [[obj_InitiateKdtree]]

INTERFACE
  MODULE SUBROUTINE obj_GetNearestNode2(obj, qv, x, globalNode, nn)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    REAL(DFP), INTENT(IN) :: qv(:)
    !! coordinates of the query point, SIZE(qv) >= nsd
    REAL(DFP), INTENT(INOUT) :: x(:, :)
    !! coordinates of the nearest nodes, SIZE(x, 2) >= nn
    INTEGER(I4B), INTENT(INOUT) :: globalNode(:)
    !! global node numbers, `SIZE(globalNode) >= nn`
    INTEGER(I4B), INTENT(IN) :: nn
    !! number of nearest nodes
  END SUBROUTINE obj_GetNearestNode2
END INTERFACE

!----------------------------------------------------------------------------
!                                    GetTotalElementsTopologyWise@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Get the total number of elements of each topology
!
! Returns the number of elements of each topology.
! The entries follow this order: Point, Line, Triangle, Quadrangle,
! Tetrahedron, Hexahedron, Prism, Pyramid.
!
! Returns:
!   ans(8) : INTEGER(I4B) - number of elements of each topology
!
! See also: [[obj_GetElemType]]

INTERFACE
  MODULE PURE FUNCTION obj_GetTotalElementsTopologyWise(obj) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B) :: ans(8)
    !! number of elements of each topology
  END FUNCTION obj_GetTotalElementsTopologyWise
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetTotalTopology@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Get the number of topologies in the mesh
!
! Returns the number of different element topologies in the mesh.
! A mesh of triangles and quadrangles has two.
!
! Returns:
!   ans : INTEGER(I4B) - number of different element topologies
!
! See also: [[obj_GetElemType]]

INTERFACE
  MODULE PURE FUNCTION obj_GetTotalTopology(obj) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B) :: ans
    !! number of different element topologies
  END FUNCTION obj_GetTotalTopology
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetElementTopology@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Get the topologies present in the mesh
!
! Returns the element topologies found in the mesh, for example
! `Quadrangle`. The result has 8 entries.
! The first `obj%GetTotalTopology()` entries hold the topologies.
! The remaining entries are zero.
!
! Returns:
!   ans(8) : INTEGER(I4B) - element topologies present in the mesh
!
! See also: [[obj_GetTotalTopology]], [[obj_GetElemType]]

INTERFACE
  MODULE FUNCTION obj_GetElemTopology1(obj) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B) :: ans(8)
    !! element topologies (for example Quadrangle) present in the mesh
  END FUNCTION obj_GetElemTopology1
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetElementTopology@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Get the topology of an element
!
! Returns the topology of an element, for example `Quadrangle`.
! The topology does not give the number of nodes of the element.
! Use [[obj_GetElemType]] for that.
!
! Pass `islocal=.TRUE.` when `globalElement` is a local element number.
!
! Returns:
!   ans : INTEGER(I4B) - element topology, for example Quadrangle
!
! See also: [[obj_GetElemType]], [[obj_GetElemTopologyIndx]]

INTERFACE
  MODULE FUNCTION obj_GetElemTopology2(obj, globalElement, islocal) &
    RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is
    !! false
    INTEGER(I4B) :: ans
    !! element topology, for example Quadrangle
  END FUNCTION obj_GetElemTopology2
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetElemTopologyIndx@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Get the topology index of an element
!
! Returns the index of the topology of an element.
! The index is the position of the topology in this list:
! `Point`, `Line`, `Triangle`, `Quadrangle`, `Tetrahedron`,
! `Hexahedron`, `Prism`, `Pyramid`.
! For example, a quadrangle has index 4.
!
! Pass `islocal=.TRUE.` when `globalElement` is a local element number.
!
! Returns:
!   ans : INTEGER(I4B) - index of the topology of the element
!
! See also: [[obj_GetElemType]], [[obj_GetElemTopology2]]

INTERFACE
  MODULE FUNCTION obj_GetElemTopologyIndx(obj, globalElement, islocal) &
    RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is
    !! false
    INTEGER(I4B) :: ans
    !! index of the topology of the element
  END FUNCTION obj_GetElemTopologyIndx
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetElemType@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-13
! summary: Get the element type of an element
!
! Returns the element name of an element, for example `Quadrangle4`.
! The element name includes the order, so it is finer than the topology.
! Use [[obj_GetElemTopology2]] to get the topology, here `Quadrangle`.
! Use [[obj_GetElemTopologyIndx]] to get the index of the topology.
!
! Pass `islocal=.TRUE.` when `globalElement` is a local element number.
!
! Returns:
!   ans : INTEGER(I4B) - element name, for example Quadrangle4
!
! See also: [[obj_GetElemTopology1]], [[obj_GetElemTopology2]],
!   [[obj_GetElemTopologyIndx]], [[obj_GetTotalTopology]],
!   [[obj_GetTotalElementsTopologyWise]]

INTERFACE
  MODULE FUNCTION obj_GetElemType(obj, globalElement, islocal) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is
    !! false
    INTEGER(I4B) :: ans
    !! element name, for example Quadrangle4
  END FUNCTION obj_GetElemType
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetElemData@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-18
! summary: Get a copy of the element data
!
! Copies the data of one element into `elemdata`.
! Changing `elemdata` does not change the mesh.
! Use [[obj_GetElemDataPointer]] to access the data without a copy.
!
! Pass `islocal=.TRUE.` when `globalElement` is a local element number.
!
! See also: [[obj_GetElemDataPointer]]

INTERFACE
  MODULE SUBROUTINE obj_GetElemData(obj, elemdata, globalElement, islocal)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    TYPE(ElemData_), INTENT(INOUT) :: elemdata
    !! copy of the element data
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is
    !! false
  END SUBROUTINE obj_GetElemData
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetElemDataPointer@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-18
! summary: Get a pointer to the element data
!
! Returns a pointer to the data of one element.
! The pointer refers to the data stored in the mesh, not to a copy.
!
! @warning
! Changing the data through the pointer changes the mesh.
! Do not use the pointer after you deallocate the mesh.
! @endwarning
!
! Pass `islocal=.TRUE.` when `globalElement` is a local element number.
!
! Returns:
!   ans : pointer to `ElemData_` - the element data
!
! See also: [[obj_GetElemData]]

INTERFACE
  MODULE FUNCTION obj_GetElemDataPointer(obj, globalElement, islocal) &
    RESULT(ans)
    CLASS(AbstractMesh_), TARGET, INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is
    !! false
    TYPE(ElemData_), POINTER :: ans
    !! pointer to the element data of the element
  END FUNCTION obj_GetElemDataPointer
END INTERFACE

!----------------------------------------------------------------------------
!                                                         GetNNE@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-25
! summary: Get the number of nodes in an element
!
! Returns the number of nodes of one element.
!
! Pass `islocal=.TRUE.` when `globalElement` is a local element number.
!
! Returns:
!   ans : INTEGER(I4B) - number of nodes of the element
!
! See also: [[obj_GetMaxNNE]]

INTERFACE
  MODULE FUNCTION obj_GetNNE(obj, globalElement, islocal) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is
    !! false
    INTEGER(I4B) :: ans
    !! number of nodes of the element
  END FUNCTION obj_GetNNE
END INTERFACE

!----------------------------------------------------------------------------
!                                                         GetNNE@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-25
! summary: Get the maximum number of nodes in an element
!
! Returns the largest number of nodes of any element in the mesh.
!
! Returns:
!   ans : INTEGER(I4B) - largest number of nodes of an element of the mesh
!
! See also: [[obj_GetNNE]]

INTERFACE
  MODULE FUNCTION obj_GetMaxNNE(obj) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B) :: ans
    !! largest number of nodes of an element of the mesh
  END FUNCTION obj_GetMaxNNE
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetTotalElements@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the total number of elements
!
! Returns the number of elements in the mesh.
! The count includes all elements, active or not.
! The bindings `Size`, `GetTotalCells` and `GetTotalElements` call this
! function.
! To count the active elements of some mesh ids, call
! `GetTotalElements` with `meshid`.
!
! Returns:
!   ans : INTEGER(I4B) - number of elements of the mesh
!
! See also: [[obj_GetTotalElements2]], [[obj_GetTotalElements3]]

INTERFACE
  MODULE FUNCTION obj_Size(obj) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B) :: ans
    !! number of elements of the mesh
  END FUNCTION obj_Size
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetTotalElements@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-17
! summary: Get the number of elements of a mesh id
!
! Returns the number of active elements whose mesh id equals `meshid`.
! The mesh id is the number of the entity that owns the element.
!
! Returns:
!   ans : INTEGER(I4B) - number of active elements with mesh id `meshid`
!
! See also: [[obj_Size]], [[obj_GetTotalElements3]]

INTERFACE
  MODULE FUNCTION obj_GetTotalElements2(obj, meshid) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: meshid
    !! mesh id (entity number) of the elements
    INTEGER(I4B) :: ans
    !! number of active elements with mesh id meshid
  END FUNCTION obj_GetTotalElements2
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetTotalElements@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-20
! summary: Get the number of elements of mesh ids
!
! Returns the number of active elements whose mesh id is in `meshid`.
! The mesh id is the number of the entity that owns the element.
!
! Returns:
!   ans : INTEGER(I4B) - number of active elements with a mesh id in
!     `meshid`
!
! See also: [[obj_Size]], [[obj_GetTotalElements2]]

INTERFACE
  MODULE FUNCTION obj_GetTotalElements3(obj, meshid) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: meshid(:)
    !! mesh ids (entity numbers)
    INTEGER(I4B) :: ans
    !! number of active elements with a mesh id in meshid
  END FUNCTION obj_GetTotalElements3
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetElemNum@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the element numbers of the mesh
!
! Returns the numbers of the active elements of the mesh.
! By default these are global element numbers.
! Pass `islocal=.TRUE.` to get local element numbers.
!
! `GetElemNum` has a second form that takes a mesh id.
! The `GetElemNum_` forms fill a caller-owned array and do not allocate.
!
! Returns:
!   ans(:) : INTEGER(I4B), allocatable - element numbers
!
! Changes:
!   - 2026-12-20: The result has only the active elements, as in the form
!     that takes a mesh id.
!
! Examples
!
! - [test 1](|classes|FEMesh/examples/GetElemNum_test_1.F90)
!
! See also: [[obj_GetElemNum2]], [[obj_GetElemNum1_]], [[obj_GetElemNum2_]],
!   [[obj_GetElemNum3_]]

INTERFACE
  MODULE FUNCTION obj_GetElemNum1(obj, islocal) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, the result holds local element numbers; default is false
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! element numbers
  END FUNCTION obj_GetElemNum1
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetElemNum@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-17
! summary: Get the element numbers of a mesh id
!
! Returns the numbers of the active elements with mesh id `meshid`.
! The mesh id is the number of the entity that owns the element.
!
! Pass `islocal=.TRUE.` to get local element numbers.
!
! Returns:
!   ans(:) : INTEGER(I4B), allocatable - element numbers
!
! See also: [[obj_GetElemNum1]], [[obj_GetElemNum2_]]

INTERFACE
  MODULE FUNCTION obj_GetElemNum2(obj, meshid, islocal) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: meshid
    !! mesh id (entity number) of the elements
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, the result holds local element numbers; default is false
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! element numbers
  END FUNCTION obj_GetElemNum2
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetElemNum_@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Get the element numbers of the mesh, without allocation
!
! Writes the element numbers of the active elements into `ans`.
! Pass `islocal=.TRUE.` to get local element numbers.
! `tsize` returns the number of entries written.
!
! @note
! `ans` must hold at least one entry for each active element.
! @endnote
!
! Changes:
!   - 2026-12-20: The routine skips the inactive elements.
!
! Examples
!
! - [test 1](|classes|FEMesh/examples/GetElemNum_test_1.F90)
!
! See also: [[obj_GetElemNum1]], [[obj_GetElemNum2_]]

INTERFACE
  MODULE SUBROUTINE obj_GetElemNum1_(obj, islocal, ans, tsize)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! if true, `ans` holds local element numbers
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! element numbers, `SIZE(ans)` must be at least `tsize`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written in `ans`
  END SUBROUTINE obj_GetElemNum1_
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetElemNum_@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Get the element numbers of a mesh id, without allocation
!
! Writes the element numbers of the active elements with mesh id
! `meshid` into `ans`.
! `tsize` returns the number of entries written.
!
! @note
! `ans` must be large enough for all selected elements.
! @endnote
!
! See also: [[obj_GetElemNum2]], [[obj_GetElemNum3_]]

INTERFACE
  MODULE SUBROUTINE obj_GetElemNum2_(obj, meshid, islocal, ans, tsize)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: meshid
    !! mesh id (entity number)
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! if true, `ans` holds local element numbers
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! element numbers, `SIZE(ans)` must be at least `tsize`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written in `ans`
  END SUBROUTINE obj_GetElemNum2_
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetElemNum_@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Get the element numbers of mesh ids, without allocation
!
! Writes the element numbers of the active elements whose mesh id is in
! `meshid` into `ans`.
! The numbers of each mesh id follow one after another.
! `tsize` returns the number of entries written.
!
! @note
! `ans` must be large enough for all selected elements.
! @endnote
!
! See also: [[obj_GetElemNum2]], [[obj_GetElemNum2_]]

INTERFACE
  MODULE SUBROUTINE obj_GetElemNum3_(obj, meshid, islocal, ans, tsize)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: meshid(:)
    !! mesh ids (entity numbers)
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! if true, `ans` holds local element numbers
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! element numbers, `SIZE(ans)` must be at least `tsize`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written in `ans`
  END SUBROUTINE obj_GetElemNum3_
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetBoundingEntity@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the bounding entities of the mesh
!
! Returns the numbers of the entities that bound the entities of the
! mesh.
! The sign of a number gives the orientation.
! The result is empty if the mesh has no bounding entities.
!
! If the mesh has several entities, an entity that bounds two or more of
! them lies inside the mesh. The result does not contain it.
!
! Changes:
!   - 2026-12-20: A shared entity is left out for every sign. Before, two
!     equal signs gave twice its number.
!
! Returns:
!   ans(:) : INTEGER(I4B), allocatable - bounding entity numbers
!
! Examples
!
! - [test 1](|classes|FEMesh/examples/GetBoundingEntity_test_1.F90)
! - [test 2](|classes|AbstractMesh/examples/Import_test_3.F90)

INTERFACE
  MODULE FUNCTION obj_GetBoundingEntity(obj) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! bounding entity numbers
  END FUNCTION obj_GetBoundingEntity
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetNptrs@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the global node numbers of the mesh
!
! Returns the global node numbers of all nodes of the mesh.
! The nodes follow the local node order.
!
! `GetNptrs` has a second form that takes a mesh id.
! The `GetNptrs_` forms fill a caller-owned array and do not allocate.
! `GetNptrs_` can also return the nodes of a list of elements.
!
! Returns:
!   ans : INTEGER(I4B) array of size `obj%tNodes` - global node numbers
!
! See also: [[obj_GetNptrs2]], [[obj_GetNptrs1_]], [[obj_GetNptrs2_]],
!   [[obj_GetNptrs3_]]

INTERFACE
  MODULE FUNCTION obj_GetNptrs1(obj) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B) :: ans(obj%tNodes)
    !! global node numbers, SIZE(ans) = number of nodes
  END FUNCTION obj_GetNptrs1
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetNptrs@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the global node numbers of a mesh id
!
! Returns the global node numbers of the active elements with mesh id
! `meshid`.
! A node shared by several elements appears once.
! The nodes follow the order of the element connectivity.
!
! Returns:
!   ans(:) : INTEGER(I4B), allocatable - global node numbers
!
! See also: [[obj_GetNptrs1]], [[obj_GetNptrs2_]]

INTERFACE
  MODULE FUNCTION obj_GetNptrs2(obj, meshid) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: meshid
    !! mesh id (entity number) of the elements
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! global node numbers
  END FUNCTION obj_GetNptrs2
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetNptrs@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-29
! summary: Get the global node numbers of the mesh, without allocation
!
! Writes the global node numbers of all nodes into `ans`.
! The nodes follow the local node order.
! `tsize` returns the number of nodes written.
!
! @note
! `ans` must hold at least `obj%tNodes` entries.
! @endnote
!
! See also: [[obj_GetNptrs1]], [[obj_GetNptrs2_]]

INTERFACE
  MODULE SUBROUTINE obj_GetNptrs1_(obj, ans, tsize)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! global node numbers, `SIZE(ans)` must be at least `tsize`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written in `ans`
  END SUBROUTINE obj_GetNptrs1_
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetNptrs@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Get the global node numbers of a mesh id, without allocation
!
! Writes the global node numbers of the active elements with mesh id
! `meshid` into `ans`.
! A node shared by several elements appears once.
! The nodes follow the order of the element connectivity.
! `tsize` returns the number of nodes written.
!
! @note
! `ans` must be large enough for all nodes of the mesh id.
! @endnote
!
! See also: [[obj_GetNptrs2]], [[obj_GetNptrs1_]]

INTERFACE
  MODULE SUBROUTINE obj_GetNptrs2_(obj, meshid, ans, tsize)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: meshid
    !! mesh id (entity number) of the elements
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! global node numbers, `SIZE(ans)` must be at least `tsize`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written in `ans`
  END SUBROUTINE obj_GetNptrs2_
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetNptrs@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Get the global node numbers of a list of elements
!
! Writes the global node numbers of the given elements into `ans`.
! Each node appears once, even if several elements share it.
! The nodes are in the order in which they are first found.
! The routine skips inactive elements.
!
! @note
! `ans` must be large enough to hold all distinct nodes of the elements.
! @endnote
!
! See also: [[obj_GetNptrs1]]

INTERFACE
  MODULE SUBROUTINE obj_GetNptrs3_(obj, globalElement, ans, tsize, islocal)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalElement(:)
    !! element numbers, local numbers if `islocal` is true
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! global node numbers, `SIZE(ans)` must be at least `tsize`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written in `ans`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` holds local element numbers.
    !! Default is false.
  END SUBROUTINE obj_GetNptrs3_
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetNptrs@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-10
! summary: Get the global nodes in a bounding box
!
! Returns the global numbers of the nodes that lie in `box`.
! The routine reallocates `nptrs` to the number of nodes found.
!
! The routine builds the kd-tree of the mesh nodes if it does not exist.
! It first finds the nodes within the radius of the box from its center.
! If `isStrict` is true, it drops the nodes outside the box.
! If `isStrict` is false, it returns all nodes found within that radius.
!
! See also: [[obj_GetNptrsInBox_]], [[obj_GetElemNumberInBox]],
!   [[obj_GetElemNumberInBox_]]

INTERFACE
  MODULE SUBROUTINE obj_GetNptrsInBox(obj, box, nptrs, isStrict)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: nptrs(:)
    !! global node numbers in the box, reallocated by the routine
    TYPE(BoundingBox_), INTENT(IN) :: box
    !! bounding box
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isStrict
    !! if true, the routine drops the nodes outside the box.
    !! Default is true.
  END SUBROUTINE obj_GetNptrsInBox
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetNptrs@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-10
! summary: Get the global nodes in a bounding box without allocation
!
! Writes the global numbers of the nodes in `box` into `nptrs`.
! It never allocates. `tnodes` returns the number of nodes found.
! The rules for `isStrict` are the same as in [[obj_GetNptrsInBox]].
!
! @note
! `nptrs` must be able to hold all nodes of the mesh.
! @endnote
!
! See also: [[obj_GetNptrsInBox]]

INTERFACE
  MODULE SUBROUTINE obj_GetNptrsInBox_(obj, box, nptrs, tnodes, isStrict)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    TYPE(BoundingBox_), INTENT(IN) :: box
    !! bounding box
    INTEGER(I4B), INTENT(INOUT) :: nptrs(:)
    !! global node numbers in the box, `SIZE(nptrs)` must be at least
    !! the number of nodes of the mesh
    INTEGER(I4B), INTENT(OUT) :: tnodes
    !! number of nodes found
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isStrict
    !! if true, the routine drops the nodes outside the box.
    !! Default is true.
  END SUBROUTINE obj_GetNptrsInBox_
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetNptrs@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-03
! summary: Get the elements around nodes in a box
!
! Returns the global numbers of the elements that contain the nodes in
! `box`. Nodes outside the box do not count.
! Each element appears once.
! The routine reallocates `elemNumber` to the number of elements found.
!
! See also: [[obj_GetNptrsInBox]]

INTERFACE
  MODULE SUBROUTINE obj_GetElemNumberInBox(obj, box, elemNumber)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: elemNumber(:)
    !! global element numbers, reallocated by the routine
    TYPE(BoundingBox_), INTENT(IN) :: box
    !! bounding box
  END SUBROUTINE obj_GetElemNumberInBox
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetNptrs@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-03
! summary: Get the elements around nodes in a box without allocation
!
! Writes the global numbers of the elements that contain the nodes in
! `box` into `elemNumber`. It never allocates.
! Nodes outside the box do not count.
! The routine also returns these nodes in `nptrs`.
!
! @note
! `nptrs` must be able to hold all nodes of the mesh.
! @endnote
!
! See also: [[obj_GetElemNumberInBox]], [[obj_GetNptrsInBox]]

INTERFACE
  MODULE SUBROUTINE obj_GetElemNumberInBox_(obj, box, elemNumber, &
                                            tElements, nptrs, tNodes)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    TYPE(BoundingBox_), INTENT(IN) :: box
    !! bounding box
    INTEGER(I4B), INTENT(INOUT) :: elemNumber(:)
    !! global element numbers, `SIZE(elemNumber)` must be at least
    !! `tElements`
    INTEGER(I4B), INTENT(OUT) :: tElements
    !! number of elements found
    INTEGER(I4B), INTENT(INOUT) :: nptrs(:)
    !! global node numbers in the box, `SIZE(nptrs)` must be at least
    !! the number of nodes of the mesh
    INTEGER(I4B), INTENT(OUT) :: tNodes
    !! number of nodes found
  END SUBROUTINE obj_GetElemNumberInBox_
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetNodeNumInBox_@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-24
! summary: Get the nodes in one or more boxes without allocation
!
! Writes the global numbers of the nodes in the boxes into `ans`.
! A node on the side of a box is in the box. A node is written once, even if
! several boxes have it.
!
! The routine tests every node of the mesh. It does not make the kd-tree.
! [[obj_GetNptrsInBox_]] searches in the ball around the box, and can lose
! nodes at the corners of the box due to round-off. This routine does not.
!
! Without `ans` the routine only counts them. Use this to find the size of
! `ans`.
!
! `box` can be an allocatable array which is not allocated. It is then
! absent, and `tsize` is 0.
!
! Examples
!
! - [test 1](|classes|FEMesh/examples/GetElemNumInBox_test_1.F90)
!
! See also: [[obj_GetElemNumInBox_]], [[obj_GetNptrsInBox_]]

INTERFACE
  MODULE SUBROUTINE obj_GetNodeNumInBox_(obj, box, ans, tsize)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    TYPE(BoundingBox_), OPTIONAL, INTENT(IN) :: box(:)
    !! bounding boxes
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: ans(:)
    !! global node numbers, the size must be at least `tsize`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries found
  END SUBROUTINE obj_GetNodeNumInBox_
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetElemNumInBox_@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-24
! summary: Get the elements which have all nodes in a box, without allocation
!
! Writes the global numbers of the active elements in the boxes into `ans`.
! An element is in a box if the box has all nodes of the element. A node on
! the side of a box is in the box. An element is written once, even if several
! boxes have it.
!
! [[obj_GetElemNumberInBox_]] is different: it returns the elements which
! have at least one node in the box.
!
! Without `ans` the routine only counts them. Use this to find the size of
! `ans`.
!
! `box` can be an allocatable array which is not allocated. It is then
! absent, and `tsize` is 0.
!
! Examples
!
! - [test 1](|classes|FEMesh/examples/GetElemNumInBox_test_1.F90)
!
! See also: [[obj_GetNodeNumInBox_]], [[obj_GetElemNumberInBox_]]

INTERFACE
  MODULE SUBROUTINE obj_GetElemNumInBox_(obj, box, ans, tsize)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    TYPE(BoundingBox_), OPTIONAL, INTENT(IN) :: box(:)
    !! bounding boxes
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: ans(:)
    !! global element numbers, the size must be at least `tsize`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries found
  END SUBROUTINE obj_GetElemNumInBox_
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetInternalNptrs@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the global numbers of internal nodes
!
! Returns the global numbers of all internal nodes of the mesh.
! An internal node is a node that is not a boundary node.
!
! Returns:
!   ans(:) : INTEGER(I4B), allocatable - global numbers of the internal nodes
!
! See also: [[obj_isBoundaryNode]], [[obj_GetInternalNptrs_]]

INTERFACE
  MODULE FUNCTION obj_GetInternalNptrs(obj) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! global numbers of the internal nodes
  END FUNCTION obj_GetInternalNptrs
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetInternalNptrs_@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-29
! summary: Get the global numbers of internal nodes without allocation
!
! Writes the global numbers of all internal nodes into `nptrs`.
! It never allocates.
!
! @note
! `SIZE(nptrs)` must be at least the number of internal nodes.
! Use `GetTotalInternalNodes` to get this number.
! @endnote
!
! See also: [[obj_GetInternalNptrs]]

INTERFACE
  MODULE SUBROUTINE obj_GetInternalNptrs_(obj, nptrs)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(INOUT) :: nptrs(:)
    !! global numbers of the internal nodes, `SIZE(nptrs)` must be at
    !! least the number of internal nodes
  END SUBROUTINE obj_GetInternalNptrs_
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetBoundaryNptrs@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the global numbers of boundary nodes
!
! Returns the global numbers of all boundary nodes of the mesh.
! A boundary node is a node that is not an internal node.
!
! Returns:
!   ans(:) : INTEGER(I4B), allocatable - global numbers of the boundary nodes
!
! See also: [[obj_isBoundaryNode]]

INTERFACE
  MODULE FUNCTION obj_GetBoundaryNptrs(obj) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! global numbers of the boundary nodes
  END FUNCTION obj_GetBoundaryNptrs
END INTERFACE

!----------------------------------------------------------------------------
!                                                 isBoundaryNode@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Returns true if a node is a boundary node
!
! Returns true if the node is not an internal node.
! The node number is a global number, unless `islocal` is true.
!
! Returns:
!   ans : LOGICAL(LGT) - true if the node is not an internal node
!
! See also: [[obj_GetBoundaryNptrs]], [[obj_GetInternalNptrs]],
!   [[obj_GetTotalBoundaryNodes]], [[obj_GetTotalInternalNodes]]

INTERFACE
  MODULE FUNCTION obj_isBoundaryNode(obj, globalNode, islocal) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! node number, a local number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalNode` is a local node number.
    !! Default is false.
    LOGICAL(LGT) :: ans
    !! true if the node is not an internal node
  END FUNCTION obj_isBoundaryNode
END INTERFACE

!----------------------------------------------------------------------------
!                                                  isNodePresent@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Returns true if a node is present in the mesh
!
! Checks one node.
! If `islocal` is true, the node number is a local number.
! The node is present when this number lies between 1 and the number of
! nodes of the mesh.
! Otherwise, the node is present when its global number belongs to the
! mesh.
!
! Returns:
!   ans : LOGICAL(LGT) - true if the node is present
!
! See also: [[obj_isNodePresent2]], [[obj_GetNodeMask]],
!   [[obj_isAnyNodePresent]], [[obj_isAllNodePresent]]

INTERFACE
  MODULE FUNCTION obj_isNodePresent1(obj, globalNode, islocal) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! node number, a local number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalNode` is a local node number.
    !! Default is false.
    LOGICAL(LGT) :: ans
    !! true if the node is present
  END FUNCTION obj_isNodePresent1
END INTERFACE

!----------------------------------------------------------------------------
!                                                  isNodePresent@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Returns true for each node present in the mesh
!
! Checks each node of `globalNode` and returns one flag per node.
! The flag `ans(i)` is true if `globalNode(i)` is present in the mesh.
!
! Returns:
!   ans : LOGICAL(LGT) array - one flag for each node in `globalNode`
!
! See also: [[obj_isNodePresent1]]

INTERFACE
  MODULE FUNCTION obj_isNodePresent2(obj, globalNode, islocal) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! node numbers, local numbers if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalNode` holds local node numbers.
    !! Default is false.
    LOGICAL(LGT) :: ans(SIZE(globalNode))
    !! `ans(i)` is true if `globalNode(i)` is present
  END FUNCTION obj_isNodePresent2
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetNodeMask@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-09
! summary: Get a mask of the nodes present in the mesh
!
! Sets every entry of `mask` to false.
! Then it sets `mask(i)` to true for each global node number `i` of the
! mesh.
!
! If `local_nptrs` is present, the routine sets `mask(local_nptrs(i))`
! instead.
!
! @note
! `SIZE(mask)` must be at least the largest node number of the mesh.
! `GetMaxNodeNumber` gives this number.
! @endnote
!
! See also: [[obj_isNodePresent1]]

INTERFACE
  MODULE SUBROUTINE obj_GetNodeMask(obj, mask, local_nptrs)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    LOGICAL(LGT), INTENT(INOUT) :: mask(:)
    !! mask, `SIZE(mask)` must be at least the largest node number
    INTEGER(I4B), INTENT(IN), OPTIONAL :: local_nptrs(:)
    !! map from a global node number to a mask entry
  END SUBROUTINE obj_GetNodeMask
END INTERFACE

!----------------------------------------------------------------------------
!                                                isAnyNodePresent@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Returns true if any of the nodes is present
!
! Returns true if at least one node of `globalNode` is present in the
! mesh. Otherwise it returns false.
!
! Returns:
!   ans : LOGICAL(LGT) - true if at least one node is present
!
! See also: [[obj_isNodePresent1]]

INTERFACE
  MODULE FUNCTION obj_isAnyNodePresent(obj, globalNode, islocal) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! node numbers, local numbers if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalNode` holds local node numbers.
    !! Default is false.
    LOGICAL(LGT) :: ans
    !! true if at least one node of `globalNode` is present
  END FUNCTION obj_isAnyNodePresent
END INTERFACE

!----------------------------------------------------------------------------
!                                                isAllNodePresent@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Returns true if all the nodes are present
!
! Returns true if every node of `globalNode` is present in the mesh.
! Otherwise it returns false.
!
! Returns:
!   ans : LOGICAL(LGT) - true if every node is present
!
! See also: [[obj_isNodePresent1]]

INTERFACE
  MODULE FUNCTION obj_isAllNodePresent(obj, globalNode, islocal) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! node numbers, local numbers if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalNode` holds local node numbers.
    !! Default is false.
    LOGICAL(LGT) :: ans
    !! true if every node of `globalNode` is present
  END FUNCTION obj_isAllNodePresent
END INTERFACE

!----------------------------------------------------------------------------
!                                                 isElementPresent@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Returns true if an element is present
!
! Returns true if the element belongs to the mesh.
! A local element number is present if it lies between 1 and the number
! of elements of the mesh.
! A global element number is present if the mesh holds an element with
! that number.
!
! Returns:
!   ans : LOGICAL(LGT) - true if the element is present
!
! See also: [[obj_isElementActive]]

INTERFACE
  MODULE FUNCTION obj_isElementPresent(obj, globalElement, islocal) &
    RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! element number, a local number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number.
    !! Default is false.
    LOGICAL(LGT) :: ans
    !! true if the element is present
  END FUNCTION obj_isElementPresent
END INTERFACE

!----------------------------------------------------------------------------
!                                               isBoundaryElement@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Returns true if an element is a boundary element
!
! Returns true if the element is a boundary element or a domain boundary
! element.
! A boundary element has a facet on the boundary of the mesh.
! The mesh sets this type when it initiates the element to elements data.
!
! Returns:
!   ans : LOGICAL(LGT) - true if the element is a boundary element
!
! See also: [[obj_isDomainBoundaryElement]], [[obj_GetTotalBoundaryElements]]

INTERFACE
  MODULE FUNCTION obj_isBoundaryElement(obj, globalElement, islocal) &
    RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! element number, a local number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number.
    !! Default is false.
    LOGICAL(LGT) :: ans
    !! true if the element is a boundary or domain boundary element
  END FUNCTION obj_isBoundaryElement
END INTERFACE

!----------------------------------------------------------------------------
!                                         isDomainBoundaryElement@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Returns true if an element is a domain boundary element
!
! Returns true if the type of the element is `DOMAIN_BOUNDARY_ELEMENT`.
! A domain boundary element is a boundary element that has no neighbour
! in another mesh.
!
! Returns:
!   ans : LOGICAL(LGT) - true if the element is a domain boundary element
!
! See also: [[obj_isBoundaryElement]]

INTERFACE
  MODULE FUNCTION obj_isDomainBoundaryElement(obj, globalElement, islocal) &
    RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! element number, a local number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number.
    !! Default is false.
    LOGICAL(LGT) :: ans
    !! true if the element is a domain boundary element
  END FUNCTION obj_isDomainBoundaryElement
END INTERFACE

!----------------------------------------------------------------------------
!                                            isDomainFacetElement@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Returns true if a facet element is a domain boundary facet
!
! Returns true if the type of the facet element is
! `DOMAIN_BOUNDARY_ELEMENT`.
!
! @note
! The facet elements must exist before you call this function.
! Create them with `InitiateFacetElements`.
! @endnote
!
! Returns:
!   ans : LOGICAL(LGT) - true if the facet is a domain boundary facet
!
! See also: [[obj_GetCellNumber]]

INTERFACE
  MODULE FUNCTION obj_isDomainFacetElement(obj, facetElement) &
    RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: facetElement
    !! facet element number
    LOGICAL(LGT) :: ans
    !! true if the facet is a domain boundary facet
  END FUNCTION obj_isDomainFacetElement
END INTERFACE

!----------------------------------------------------------------------------
!                                           GetTotalInternalNodes@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the number of internal nodes
!
! Returns the number of internal nodes of the mesh.
! An internal node is a node that is not a boundary node.
!
! Returns:
!   ans : INTEGER(I4B) - number of internal nodes
!
! See also: [[obj_isBoundaryNode]]

INTERFACE
  MODULE FUNCTION obj_GetTotalInternalNodes(obj) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B) :: ans
    !! number of internal nodes
  END FUNCTION obj_GetTotalInternalNodes
END INTERFACE

!----------------------------------------------------------------------------
!                                         GetTotalVertexNodes@MeshDataMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-05
! summary: Get the number of vertex nodes
!
! Returns the number of vertex nodes of the whole mesh.
! A vertex node is a corner node of the element.
! For a mesh of linear elements, every node is a vertex node.
! The routine counts each vertex node once, and skips inactive elements.
!
! Returns:
!   ans : INTEGER(I4B) - number of vertex nodes of the mesh
!
! See also: [[obj_GetTotalVertexNodes2]], [[obj_GetTotalVertexNodes3]],
!   [[obj_GetTotalVertexNodes4]], [[obj_GetTotalNodes1]]

INTERFACE
  MODULE FUNCTION obj_GetTotalVertexNodes1(obj) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B) :: ans
    !! number of vertex nodes of the mesh
  END FUNCTION obj_GetTotalVertexNodes1
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetTotalVertexNodes@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-05
! summary: Get the number of vertex nodes of a mesh id
!
! Returns the number of vertex nodes in the elements of the mesh id.
! A vertex node is a corner node of an element.
! The routine counts each vertex node once and skips inactive elements.
!
! Returns:
!   ans : INTEGER(I4B) - number of vertex nodes in the elements of the mesh id
!
! See also: [[obj_GetTotalVertexNodes1]]

INTERFACE
  MODULE FUNCTION obj_GetTotalVertexNodes2(obj, meshid) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: meshid
    !! mesh id (entity number) of the elements
    INTEGER(I4B) :: ans
    !! number of vertex nodes in the elements of the mesh id
  END FUNCTION obj_GetTotalVertexNodes2
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetTotalVertexNodes@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-05
! summary: Get the number of vertex nodes of a list of elements
!
! Returns the number of vertex nodes in the elements of `globalElement`.
! The routine counts a vertex node shared by several elements once.
! It skips inactive elements.
!
! Returns:
!   ans : INTEGER(I4B) - number of vertex nodes of the elements
!
! See also: [[obj_GetTotalVertexNodes1]]

INTERFACE
  MODULE FUNCTION obj_GetTotalVertexNodes3(obj, globalElement, islocal) &
    RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalElement(:)
    !! element numbers, local numbers if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` holds local element numbers.
    !! Default is false.
    INTEGER(I4B) :: ans
    !! number of vertex nodes of the elements
  END FUNCTION obj_GetTotalVertexNodes3
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetTotalVertexNodes@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-05
! summary: Get the number of vertex nodes of an element
!
! Returns the number of vertex nodes of one element.
! The routine does not check whether the element is active.
!
! Returns:
!   ans : INTEGER(I4B) - number of vertex nodes of the element
!
! See also: [[obj_GetTotalVertexNodes1]]

INTERFACE
  MODULE FUNCTION obj_GetTotalVertexNodes4(obj, globalElement, islocal) &
    RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! element number, a local number if `islocal` is true
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! if true, `globalElement` is a local element number
    INTEGER(I4B) :: ans
    !! number of vertex nodes of the element
  END FUNCTION obj_GetTotalVertexNodes4
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetTotalNodes@MeshDataMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the number of nodes in the mesh
!
! Returns the number of nodes of the whole mesh.
! The generic `GetTotalNodes` also accepts a mesh id or a list of
! elements, see the See also list.
!
! Returns:
!   ans : INTEGER(I4B) - number of nodes of the mesh
!
! See also: [[obj_GetTotalNodes2]], [[obj_GetTotalNodes3]],
!   [[obj_GetTotalVertexNodes1]]

INTERFACE
  MODULE FUNCTION obj_GetTotalNodes1(obj) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B) :: ans
    !! number of nodes of the mesh
  END FUNCTION obj_GetTotalNodes1
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetTotalNodes@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-17
! summary: Get the number of nodes of a mesh id
!
! Returns the number of nodes in the active elements of the mesh id.
! The routine counts each node once.
!
! Returns:
!   ans : INTEGER(I4B) - number of nodes in the active elements of the mesh id
!
! See also: [[obj_GetTotalNodes1]]

INTERFACE
  MODULE FUNCTION obj_GetTotalNodes2(obj, meshid) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: meshid
    !! mesh id (entity number) of the elements
    INTEGER(I4B) :: ans
    !! number of nodes in the active elements of the mesh id
  END FUNCTION obj_GetTotalNodes2
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetTotalNodes@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-17
! summary: Get the number of nodes of a list of elements
!
! Returns the number of nodes in the active elements of `globalElement`.
! The routine counts a node shared by several elements once.
! It skips inactive elements.
!
! Returns:
!   ans : INTEGER(I4B) - number of nodes of the active elements
!
! See also: [[obj_GetTotalNodes1]]

INTERFACE
  MODULE FUNCTION obj_GetTotalNodes3(obj, globalElement, islocal) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalElement(:)
    !! element numbers, local numbers if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` holds local element numbers.
    !! Default is false.
    INTEGER(I4B) :: ans
    !! number of nodes of the active elements
  END FUNCTION obj_GetTotalNodes3
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetTotalFaces@MeshDataMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the number of faces in the mesh
!
! Returns the number of faces stored in the mesh.
! `Initiate` numbers the faces of volume and surface meshes.
! `InitiateFaceConnectivity` also numbers them.
!
! Returns:
!   ans : INTEGER(I4B) - number of faces
!
! See also: [[obj_InitiateFaceConnectivity]]

INTERFACE
  MODULE PURE FUNCTION obj_GetTotalFaces(obj) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B) :: ans
    !! number of faces
  END FUNCTION obj_GetTotalFaces
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetTotalEdges@MeshDataMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the number of edges in the mesh
!
! Returns the number of edges stored in the mesh.
! `InitiateEdgeConnectivity` numbers the edges.
! Before that call, the number of edges is zero.
!
! Returns:
!   ans : INTEGER(I4B) - number of edges
!
! See also: [[obj_InitiateEdgeConnectivity]]

INTERFACE
  MODULE PURE FUNCTION obj_GetTotalEdges(obj) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B) :: ans
    !! number of edges
  END FUNCTION obj_GetTotalEdges
END INTERFACE

!----------------------------------------------------------------------------
!                                     GetTotalBoundaryNodes@MeshDataMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the number of boundary nodes
!
! Returns the number of nodes which are not internal nodes.
! This is the total number of nodes minus the number of internal nodes.
!
! Returns:
!   ans : INTEGER(I4B) - number of nodes which are not internal nodes
!
! See also: [[obj_isBoundaryNode]]

INTERFACE
  MODULE FUNCTION obj_GetTotalBoundaryNodes(obj) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B) :: ans
    !! number of nodes which are not internal nodes
  END FUNCTION obj_GetTotalBoundaryNodes
END INTERFACE

!----------------------------------------------------------------------------
!                                  GetTotalBoundaryElements@MeshDataMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the number of boundary elements
!
! Returns the number of boundary elements.
! The count includes domain boundary elements.
!
! Returns:
!   ans : INTEGER(I4B) - number of boundary and domain boundary elements
!
! See also: [[obj_isBoundaryElement]]

INTERFACE
  MODULE FUNCTION obj_GetTotalBoundaryElements(obj) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B) :: ans
    !! number of boundary and domain boundary elements
  END FUNCTION obj_GetTotalBoundaryElements
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetBoundingBox@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the bounding box of the mesh
!
! Returns the smallest box that contains all nodes of the mesh.
! The box is always three-dimensional.
!
! Returns:
!   ans : `BoundingBox_` - bounding box of the nodes of the mesh
!
! See also: [[obj_GetBoundingBox2]], [[obj_SetBoundingBox1]]

INTERFACE
  MODULE FUNCTION obj_GetBoundingBox1(obj) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    TYPE(BoundingBox_) :: ans
    !! bounding box of the nodes of the mesh
  END FUNCTION obj_GetBoundingBox1
END INTERFACE

!----------------------------------------------------------------------------
!                                            GetBoundingBox@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the bounding box of node coordinates
!
! Returns the bounding box of the node coordinates in `nodes`.
! It skips nodes that do not belong to the mesh.
! The box has the same dimension as the number of rows of `nodes`.
!
! Returns:
!   ans : `BoundingBox_` - bounding box of the nodes of the mesh
!
! See also: [[obj_GetBoundingBox1]]

INTERFACE
  MODULE FUNCTION obj_GetBoundingBox2(obj, nodes, local_nptrs) &
    RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    REAL(DFP), INTENT(IN) :: nodes(:, :)
    !! node coordinates, one column per node. Column `i` is global node
    !! `i`, or global node `j` with `local_nptrs(j) = i`
    INTEGER(I4B), INTENT(IN), OPTIONAL :: local_nptrs(:)
    !! map from a global node number to a column of `nodes`
    TYPE(BoundingBox_) :: ans
    !! bounding box of the nodes of the mesh
  END FUNCTION obj_GetBoundingBox2
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetConnectivity@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the connectivity of an element
!
! Returns the connectivity of an element as an allocated vector.
! By default it holds the global vertex numbers of the element.
!
! `opt` selects the connectivity. The values are `"V"` (vertices, the
! default), `"E"` (edges), `"F"` (faces), `"C"` (cell) and `"A"` (all).
! With `"A"` the entries come in the order vertices, edges, faces, cell.
!
! @note
! Call `InitiateEdgeConnectivity` before you ask for edges.
! @endnote
!
! Returns:
!   ans(:) : INTEGER(I4B), allocatable - connectivity of the element
!
! See also: [[obj_GetConnectivity1_]], [[obj_GetConnectivity2_]]

INTERFACE
  MODULE FUNCTION obj_GetConnectivity(obj, globalElement, islocal, opt) &
    RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! connectivity of the element
    CHARACTER(*), INTENT(IN), OPTIONAL :: opt
    !! `"V"` vertex (default), `"E"` edges, `"F"` faces, `"C"` cell, `"A"` all
  END FUNCTION obj_GetConnectivity
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetConnectivity@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-12
! summary: Get the connectivity of an element
!
! Writes the connectivity of an element into the array `ans`.
! This method does not allocate memory.
! It returns the same values as [[obj_GetConnectivity]].
!
! `opt` selects the connectivity. The values are `"V"` (vertices, the
! default), `"E"` (edges), `"F"` (faces), `"C"` (cell) and `"A"` (all).
! With `"A"` the entries come in the order vertices, edges, faces, cell.
!
! @note
! `ans` must be large enough for the connectivity.
! `tsize` is the number of entries written.
! @endnote
!
! See also: [[obj_GetConnectivity]], [[obj_GetConnectivity2_]]

INTERFACE
  MODULE SUBROUTINE obj_GetConnectivity1_(obj, globalElement, ans, tsize, &
                                          islocal, opt)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if islocal is true
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! connectivity, size must be at least tsize
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written in ans
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, the given element or node number is a local number; default is
    !! false
    CHARACTER(*), INTENT(IN), OPTIONAL :: opt
    !! `"V"` vertex (default), `"E"` edges, `"F"` faces, `"C"` cell, `"A"` all
  END SUBROUTINE obj_GetConnectivity1_
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetConnectivity@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-14
! summary: Get all connectivities of an element
!
! Returns the connectivity of an element in four separate vectors.
! The vectors hold the cell, face, edge and node numbers.
! Each `t*Con` argument is the number of entries written in its vector.
!
! See also: [[obj_GetConnectivity1_]]

INTERFACE
  MODULE SUBROUTINE obj_GetConnectivity2_(obj, cellCon, faceCon, edgeCon, &
                                          nodeCon, tCellCon, tFaceCon, &
                                          tEdgeCon, tnodeCon, globalElement, &
                                          islocal)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(INOUT) :: cellCon(:)
    !! cell number of the element
    INTEGER(I4B), INTENT(INOUT) :: faceCon(:)
    !! global face numbers of the element
    INTEGER(I4B), INTENT(INOUT) :: edgeCon(:)
    !! global edge numbers of the element
    INTEGER(I4B), INTENT(INOUT) :: nodeCon(:)
    !! global node numbers of the element
    INTEGER(I4B), INTENT(OUT) :: tCellCon
    !! number of entries written in `cellCon`
    INTEGER(I4B), INTENT(OUT) :: tFaceCon
    !! number of entries written in `faceCon`
    INTEGER(I4B), INTENT(OUT) :: tEdgeCon
    !! number of entries written in `edgeCon`
    INTEGER(I4B), INTENT(OUT) :: tnodeCon
    !! number of entries written in `nodeCon`
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
  END SUBROUTINE obj_GetConnectivity2_
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetOrientation@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-14
! summary: Get the orientation flags of an element
!
! Returns the cell, face and edge orientation of an element in one call.
!
! An edge has orientation 1 when its first node has the lower global
! node number. Otherwise the orientation is -1.
!
! @note
! Call `InitiateEdgeConnectivity` before this method.
! @endnote
!
! See also: [[obj_GetCellOrientation]], [[obj_GetFaceOrientation]],
!   [[obj_GetEdgeOrientation]]

INTERFACE
  MODULE SUBROUTINE obj_GetOrientation(obj, cellOrient, faceOrient, &
                                       edgeOrient, tCellOrient, tFaceOrient, &
                                       tEdgeOrient, globalElement, islocal)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(INOUT) :: cellOrient(:)
    !! cell orientation
    INTEGER(I4B), INTENT(INOUT) :: faceOrient(:, :)
    !! face orientation, one column per face
    INTEGER(I4B), INTENT(INOUT) :: edgeOrient(:)
    !! edge orientation
    INTEGER(I4B), INTENT(OUT) :: tCellOrient
    !! number of entries written in `cellOrient`
    INTEGER(I4B), INTENT(OUT) :: tFaceOrient(2)
    !! number of rows and columns written in `faceOrient`
    INTEGER(I4B), INTENT(OUT) :: tEdgeOrient
    !! number of entries written in `edgeOrient`
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
  END SUBROUTINE obj_GetOrientation
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetOrientation@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-02
! summary: Get the cell orientation of an element
!
! Returns the cell orientation of an element.
! `tsize` is the number of entries written in `ans`.
!
! See also: [[obj_GetOrientation]]

INTERFACE
  MODULE SUBROUTINE obj_GetCellOrientation(obj, ans, tsize, &
                                           globalElement, islocal)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! cell orientation
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written in ans
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
  END SUBROUTINE obj_GetCellOrientation
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetOrientation@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-14
! summary: Get the face orientation of an element
!
! Returns the orientation of each face of an element.
! Column `j` of `ans` holds the orientation of face `j`.
! `nrow` and `ncol` give the rows and columns of `ans` that it fills.
!
! See also: [[obj_GetOrientation]]

INTERFACE
  MODULE SUBROUTINE obj_GetFaceOrientation(obj, ans, nrow, ncol, &
                                           globalElement, islocal)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(INOUT) :: ans(:, :)
    !! face orientation, one column per face
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! nrow - number of rows written
    !! ncol - number of columns written
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
  END SUBROUTINE obj_GetFaceOrientation
END INTERFACE

!----------------------------------------------------------------------------
!                                            GetEdgeOrientation@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-02
! summary: Get the edge orientation of an element
!
! Returns the orientation of each edge of an element.
! An edge has orientation 1 when its first node has the lower global
! node number. Otherwise the orientation is -1.
!
! @note
! Call `InitiateEdgeConnectivity` before this method.
! @endnote
!
! See also: [[obj_GetOrientation]]

INTERFACE
  MODULE SUBROUTINE obj_GetEdgeOrientation(obj, ans, tsize, globalElement, &
                                           islocal)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! edge orientation
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written in ans
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
  END SUBROUTINE obj_GetEdgeOrientation
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetNodeConnectivity@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the vertex connectivity of all elements
!
! Fills `VALUE` with the vertex connectivity of all elements.
! Column `i` holds the global node numbers of local element `i`.
!
! @note
! `VALUE` needs at least `maxNNE` rows and one column per element.
! Rows beyond the node count of an element are not changed.
! @endnote
!
! See also: [[obj_GetConnectivity]]

INTERFACE
  MODULE SUBROUTINE obj_GetNodeConnectivity(obj, VALUE)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(INOUT) :: VALUE(:, :)
    !! connectivity, size `[maxNNE, number of elements]`
  END SUBROUTINE obj_GetNodeConnectivity
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetLocalNodeNumber@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the local numbers of global nodes
!
! Returns the local node numbers of a list of global nodes.
!
! A mesh keeps two numberings of its nodes. The global number is the
! number in the mesh file. The local number is the position of the node
! in the mesh. The same holds for elements.
!
! The methods `GetLocalNodeNumber`, `GetGlobalNodeNumber`,
! `GetLocalElemNumber` and `GetGlobalElemNumber` convert these numbers.
! Each takes one number or a list of numbers.
!
! If `islocal` is true, the input is already a local number. The method
! then returns it unchanged.
!
! @note
! The method does not check that the nodes belong to the mesh.
! @endnote
!
! Returns:
!   ans(:) : INTEGER(I4B) - local node numbers, one per global node
!
! See also: [[obj_GetLocalNodeNumber2]], [[obj_GetLocalNodeNumber1_]],
!   [[obj_GetGlobalNodeNumber1]], [[obj_GetLocalElemNumber1]],
!   [[obj_GetGlobalElemNumber1]]

INTERFACE
  MODULE FUNCTION obj_GetLocalNodeNumber1(obj, globalNode, islocal) &
    RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! global node numbers, or local node numbers if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalNode` holds local node numbers; default is false
    INTEGER(I4B) :: ans(SIZE(globalNode))
    !! local node numbers
  END FUNCTION obj_GetLocalNodeNumber1
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetLocalNoddeNumber_@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Get the local numbers of global nodes without allocation
!
! Writes the local node numbers of a list of global nodes into `ans`.
! It does not allocate memory.
! It returns the same values as [[obj_GetLocalNodeNumber1]].
!
! @note
! `ans` must have at least `SIZE(globalNode)` entries.
! @endnote
!
! See also: [[obj_GetLocalNodeNumber1]]

INTERFACE
  MODULE SUBROUTINE obj_GetLocalNodeNumber1_(obj, globalNode, ans, islocal)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! global node numbers, or local node numbers if `islocal` is true
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! local node numbers, `SIZE(ans) >= SIZE(globalNode)`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalNode` holds local node numbers; default is false
  END SUBROUTINE obj_GetLocalNodeNumber1_
END INTERFACE

!----------------------------------------------------------------------------
!                                         GetLocalNodeNumber@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the local number of a global node
!
! Returns the local node number of one global node.
! If `islocal` is true, it returns `globalNode` unchanged.
!
! @note
! The method does not check that the node belongs to the mesh.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - local node number
!
! See also: [[obj_GetLocalNodeNumber1]]

INTERFACE
  MODULE FUNCTION obj_GetLocalNodeNumber2(obj, globalNode, islocal) &
    RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! global node number, or local node number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalNode` is a local node number; default is false
    INTEGER(I4B) :: ans
    !! local node number
  END FUNCTION obj_GetLocalNodeNumber2
END INTERFACE

!----------------------------------------------------------------------------
!                                          GetGlobalNptrs@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the global numbers of local nodes
!
! Returns the global node numbers of a list of local nodes.
! The nodes must be in the range `1` to the number of nodes of the mesh.
!
! Returns:
!   ans(:) : INTEGER(I4B) - global node numbers, one per local node
!
! See also: [[obj_GetLocalNodeNumber1]]

INTERFACE
  MODULE FUNCTION obj_GetGlobalNodeNumber1(obj, localNode) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: localNode(:)
    !! local node numbers
    INTEGER(I4B) :: ans(SIZE(localNode))
    !! global node numbers
  END FUNCTION obj_GetGlobalNodeNumber1
END INTERFACE

!----------------------------------------------------------------------------
!                                          GetGlobalNptrs@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the global number of a local node
!
! Returns the global node number of one local node.
! The node must be in the range `1` to the number of nodes of the mesh.
! In debug mode, the method raises an error if it is not.
!
! Returns:
!   ans : INTEGER(I4B) - global node number
!
! See also: [[obj_GetLocalNodeNumber1]]

INTERFACE
  MODULE FUNCTION obj_GetGlobalNodeNumber2(obj, localNode) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: localNode
    !! local node number
    INTEGER(I4B) :: ans
    !! global node number
  END FUNCTION obj_GetGlobalNodeNumber2
END INTERFACE

!----------------------------------------------------------------------------
!                                       GetGlobalElemNumber@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the global numbers of local elements
!
! Returns the global element numbers of a list of local elements.
! The elements must be in the range `1` to the number of elements of
! the mesh.
!
! Returns:
!   ans(:) : INTEGER(I4B) - global element numbers, one per local element
!
! See also: [[obj_GetGlobalElemNumber2]], [[obj_GetLocalElemNumber1]]

INTERFACE
  MODULE FUNCTION obj_GetGlobalElemNumber1(obj, LocalElement) &
    RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: LocalElement(:)
    !! local element numbers
    INTEGER(I4B) :: ans(SIZE(LocalElement))
    !! global element numbers
  END FUNCTION obj_GetGlobalElemNumber1
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetGlobalElemNumber@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the global number of a local element
!
! Returns the global element number of one local element.
! The element must be in the range `1` to the number of elements of
! the mesh. In debug mode, the method raises an error if it is not.
!
! Returns:
!   ans : INTEGER(I4B) - global element number
!
! See also: [[obj_GetGlobalElemNumber1]], [[obj_GetLocalElemNumber2]]

INTERFACE
  MODULE FUNCTION obj_GetGlobalElemNumber2(obj, LocalElement) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: LocalElement
    !! local element number
    INTEGER(I4B) :: ans
    !! global element number
  END FUNCTION obj_GetGlobalElemNumber2
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetLocalElemNumber@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the local numbers of global elements
!
! Returns the local element numbers of a list of global elements.
! If `islocal` is true, it returns `globalElement` unchanged.
!
! Returns:
!   ans(:) : INTEGER(I4B) - local element numbers, one per global element
!
! See also: [[obj_GetLocalElemNumber2]], [[obj_GetGlobalElemNumber1]]

INTERFACE
  MODULE FUNCTION obj_GetLocalElemNumber1(obj, globalElement, islocal) &
    RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalElement(:)
    !! global element numbers, or local element numbers if `islocal` is
    !! true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` holds local element numbers; default is
    !! false
    INTEGER(I4B) :: ans(SIZE(globalElement))
    !! local element numbers
  END FUNCTION obj_GetLocalElemNumber1
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetLocalElemNumber@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the local number of a global element
!
! Returns the local element number of one global element.
! If `islocal` is true, it returns `globalElement` unchanged.
! Otherwise, in debug mode, it raises an error if the element is not
! in the mesh.
!
! Returns:
!   ans : INTEGER(I4B) - local element number
!
! See also: [[obj_GetLocalElemNumber1]], [[obj_GetGlobalElemNumber2]]

INTERFACE
  MODULE FUNCTION obj_GetLocalElemNumber2(obj, globalElement, islocal) &
    RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
    INTEGER(I4B) :: ans
    !! local element number
  END FUNCTION obj_GetLocalElemNumber2
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetNodeToElements@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the elements around a node
!
! Returns the global numbers of the elements that contain a node.
!
! If the node-to-elements data does not exist yet, the method builds it
! first. This changes `obj`, so `obj` has `INTENT(INOUT)`.
!
! In debug mode, the method raises an error if the node is not in the
! mesh.
!
! Returns:
!   ans(:) : INTEGER(I4B), allocatable - global element numbers around the
!     node
!
! See also: [[obj_GetNodeToElements2]], [[obj_GetNodeToElements1_]],
!   [[obj_InitiateNodeToElements]]

INTERFACE
  MODULE FUNCTION obj_GetNodeToElements1(obj, globalNode, islocal) &
    RESULT(ans)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! global node number, or local node number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalNode` is a local node number; default is false
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! global element numbers around the node
  END FUNCTION obj_GetNodeToElements1
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetNodeToElements@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the elements around a list of nodes
!
! Returns the global numbers of the elements that contain at least one
! of the given nodes.
!
! The method sorts the result in increasing order. Each element appears
! once.
!
! If the node-to-elements data does not exist yet, the method builds it
! first. This changes `obj`, so `obj` has `INTENT(INOUT)`.
!
! Returns:
!   ans(:) : INTEGER(I4B), allocatable - global element numbers, sorted and
!     without duplicates
!
! See also: [[obj_GetNodeToElements1]], [[obj_GetNodeToElements2_]]

INTERFACE
  MODULE FUNCTION obj_GetNodeToElements2(obj, globalNode, islocal) &
    RESULT(ans)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! global node numbers, or local node numbers if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalNode` holds local node numbers; default is false
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! global element numbers, sorted and without duplicates
  END FUNCTION obj_GetNodeToElements2
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetNodeToElements@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-28
! summary: Get the elements around a node without allocation
!
! Writes the global numbers of the elements that contain a node into
! `ans`. The method does not allocate memory.
!
! The method writes `ans(1:tsize)`. The caller must give an `ans` that
! is large enough.
!
! If the node is not in the mesh, `tsize` is 0 and `ans` keeps its values.
!
! If the node-to-elements data does not exist yet, the method builds it
! first. This changes `obj`, so `obj` has `INTENT(INOUT)`.
!
! See also: [[obj_GetNodeToElements1]], [[obj_GetNodeToElements2_]]

INTERFACE
  MODULE SUBROUTINE obj_GetNodeToElements1_(obj, ans, tsize, &
                                            globalNode, islocal)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! global element numbers; on exit `ans(1:tsize)` holds them
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written in `ans`
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! global node number, or local node number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalNode` is a local node number; default is false
  END SUBROUTINE obj_GetNodeToElements1_
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetNodeToElements@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-28
! summary: Get the elements around nodes without allocation
!
! Writes the global numbers of the elements that contain at least one
! of the given nodes into `ans`. The method does not allocate memory.
!
! The method writes `ans(1:tsize)`. Each element appears once.
! Make `ans` large enough for the elements of all nodes. Count them
! before the method removes duplicates.
!
! If the node-to-elements data does not exist yet, the method builds it
! first. This changes `obj`, so `obj` has `INTENT(INOUT)`.
!
! See also: [[obj_GetNodeToElements2]], [[obj_GetNodeToElements1_]]

INTERFACE
  MODULE SUBROUTINE obj_GetNodeToElements2_(obj, ans, tsize, &
                                            globalNode, islocal)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! global element numbers; on exit `ans(1:tsize)` holds them
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written in `ans`
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! global node numbers, or local node numbers if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalNode` holds local node numbers; default is false
  END SUBROUTINE obj_GetNodeToElements2_
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetNodeToNodes@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the nodes connected to a node
!
! Returns the global numbers of the nodes connected to a node.
! Nodes that share an element count as connected.
!
! If `includeSelf` is true, the node itself is the first entry.
!
! If the extra node-to-nodes data exists, the extra nodes are also
! returned.
!
! If the node-to-nodes data does not exist yet, the method builds it
! first. This changes `obj`, so `obj` has `INTENT(INOUT)`.
!
! In debug mode, the method raises an error if the node is not in the
! mesh.
!
! Changes:
!   - 2026-10-23: The method initiates the node to nodes data if needed
!
! Returns:
!   ans(:) : INTEGER(I4B), allocatable - global node numbers connected to the
!     node
!
! See also: [[obj_GetNodeToNodes2]], [[obj_GetNodeToNodes1_]],
!   [[obj_InitiateNodetoNodes]]

INTERFACE
  MODULE FUNCTION obj_GetNodeToNodes1(obj, globalNode, includeSelf, &
                                      islocal) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! global node number, or local node number if `islocal` is true
    LOGICAL(LGT), INTENT(IN) :: includeSelf
    !! if true, `globalNode` itself is the first entry
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalNode` is a local node number; default is false
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! global node numbers connected to the node
  END FUNCTION obj_GetNodeToNodes1
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetNodeToNodes@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the nodes connected to a list of nodes
!
! Returns the global numbers of the nodes connected to at least one of
! the given nodes. Nodes that share an element count as connected.
!
! The method sorts the result in increasing order. Each node appears
! once.
!
! If `includeSelf` is true, the given nodes are also in the result.
!
! If the extra node-to-nodes data exists, the extra nodes are also
! returned.
!
! If the node-to-nodes data does not exist yet, the method builds it
! first. This changes `obj`, so `obj` has `INTENT(INOUT)`.
!
! Changes:
!   - 2026-10-23: The method initiates the node to nodes data if needed
!
! Returns:
!   ans(:) : INTEGER(I4B), allocatable - global node numbers, sorted and
!     without duplicates
!
! See also: [[obj_GetNodeToNodes1]], [[obj_GetNodeToNodes2_]]

INTERFACE
  MODULE FUNCTION obj_GetNodeToNodes2(obj, globalNode, includeSelf, &
                                      islocal) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! global node numbers, or local node numbers if `islocal` is true
    LOGICAL(LGT), INTENT(IN) :: includeSelf
    !! if true, the nodes in `globalNode` are also in the result
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalNode` holds local node numbers; default is false
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! global node numbers, sorted and without duplicates
  END FUNCTION obj_GetNodeToNodes2
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetNodeToNodes_@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-13
! summary: Get the nodes connected to a node without allocation
!
! Writes the global numbers of the nodes connected to a node into `ans`.
! Nodes that share an element count as connected. The method does not
! allocate memory.
!
! The method writes `ans(1:tsize)`. The caller must give an `ans` that
! is large enough.
!
! If `includeSelf` is true, the node itself is the first entry.
!
! If the extra node-to-nodes data exists, the extra nodes follow the
! other nodes.
!
! If the node-to-nodes data does not exist yet, the method builds it
! first. This changes `obj`, so `obj` has `INTENT(INOUT)`.
!
! Changes:
!   - 2026-10-23: The method initiates the node to nodes data if needed
!
! See also: [[obj_GetNodeToNodes1]], [[obj_GetNodeToNodes2_]]

INTERFACE
  MODULE SUBROUTINE obj_GetNodeToNodes1_(obj, globalNode, includeSelf, &
                                         ans, tsize, islocal)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! global node number, or local node number if `islocal` is true
    LOGICAL(LGT), INTENT(IN) :: includeSelf
    !! if true, `globalNode` itself is the first entry
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! global node numbers; on exit `ans(1:tsize)` holds them
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written in `ans`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalNode` is a local node number; default is false
  END SUBROUTINE obj_GetNodeToNodes1_
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetNodeToNodes@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the nodes connected to nodes without allocation
!
! Writes the global numbers of the nodes connected to at least one of
! the given nodes into `ans`. Nodes that share an element count as
! connected. The method does not allocate memory.
!
! The method writes `ans(1:tsize)`. It sorts the result in increasing
! order and each node appears once. The caller must give an `ans` that
! can hold the connected nodes of every given node. Count them before
! the method removes duplicates.
!
! If `includeSelf` is true, the given nodes are also in the result.
!
! If the extra node-to-nodes data exists, the extra nodes are also
! returned.
!
! If the node-to-nodes data does not exist yet, the method builds it
! first. This changes `obj`, so `obj` has `INTENT(INOUT)`.
!
! Changes:
!   - 2026-10-23: The method initiates the node to nodes data if needed
!
! See also: [[obj_GetNodeToNodes2]], [[obj_GetNodeToNodes1_]]

INTERFACE
  MODULE SUBROUTINE obj_GetNodeToNodes2_(obj, globalNode, includeSelf, &
                                         ans, tsize, islocal)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! global node numbers, or local node numbers if `islocal` is true
    LOGICAL(LGT), INTENT(IN) :: includeSelf
    !! if true, the nodes in `globalNode` are also in the result
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! global node numbers; on exit `ans(1:tsize)` holds them
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written in `ans`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalNode` holds local node numbers; default is false
  END SUBROUTINE obj_GetNodeToNodes2_
END INTERFACE

!----------------------------------------------------------------------------
!                                      GetElementToElements@MeshDataMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the elements around an element
!
! Returns the neighbours of an element. A neighbour is an element that
! shares a facet with it.
!
! Each row of the result describes one neighbour:
!
! 1. column 1 is the global element number of the neighbour;
! 2. column 2 is the local facet number in the element;
! 3. column 3 is the local facet number in the neighbour.
!
! If `onlyElements` is true, the result has one column: the first.
!
! @note
! The method reads the element-to-elements data. It does not build the
! data. Call [[obj_InitiateElementToElements]] first.
! @endnote
!
! Returns:
!   ans(:,:) : INTEGER(I4B), allocatable - neighbours of the element,
!     SHAPE(ans) = [neighbours, 3] (or [neighbours, 1])
!
! See also: [[obj_GetElementToElements1_]], [[obj_GetElementToElements2_]],
!   [[obj_InitiateElementToElements]]

INTERFACE
  MODULE FUNCTION obj_GetElementToElements(obj, globalElement, &
                                           onlyElements, islocal) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: onlyElements
    !! if true, the method returns the neighbour element numbers alone;
    !! default is false
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
    INTEGER(I4B), ALLOCATABLE :: ans(:, :)
    !! neighbours of the element, SHAPE(ans) = [neighbours, 3] (or
    !! [neighbours, 1])
  END FUNCTION obj_GetElementToElements
END INTERFACE

!----------------------------------------------------------------------------
!                                      GetElementToElements@MeshDataMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-22
! summary: Get the neighbour elements without allocation
!
! Writes the global numbers of the neighbours of an element into `ans`.
! A neighbour is an element that shares a facet with it. The method does
! not allocate memory.
!
! The method writes `ans(1:tsize)`. The caller must give an `ans` that
! is large enough.
!
! This is one specific procedure of the generic `GetElementToElements_`.
! The other one returns the facet numbers too.
!
! @note
! The method reads the element-to-elements data. It does not build the
! data. Call [[obj_InitiateElementToElements]] first.
! @endnote
!
! See also: [[obj_GetElementToElements]], [[obj_GetElementToElements2_]]

INTERFACE
  MODULE SUBROUTINE obj_GetElementToElements1_(obj, ans, tsize, &
                                               globalElement, islocal)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! neighbour element numbers; on exit `ans(1:tsize)` holds them
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written in `ans`
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
  END SUBROUTINE obj_GetElementToElements1_
END INTERFACE

!----------------------------------------------------------------------------
!                                      GetElementToElements@MeshDataMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-22
! summary: Get the elements around an element without allocation
!
! Writes the neighbours of an element into `ans`. A neighbour is an
! element that shares a facet with it. The method does not allocate
! memory.
!
! The method writes `ans(1:nrow, 1:ncol)`. Each row describes one
! neighbour:
!
! 1. column 1 is the global element number of the neighbour;
! 2. column 2 is the local facet number in the element;
! 3. column 3 is the local facet number in the neighbour.
!
! This is one specific procedure of the generic `GetElementToElements_`.
! The other one returns the neighbour element numbers alone.
!
! @note
! The method reads the element-to-elements data. It does not build the
! data. Call [[obj_InitiateElementToElements]] first.
! @endnote
!
! See also: [[obj_GetElementToElements]], [[obj_GetElementToElements1_]]

INTERFACE
  MODULE SUBROUTINE obj_GetElementToElements2_(obj, ans, nrow, ncol, &
                                               globalElement, islocal)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(INOUT) :: ans(:, :)
    !! neighbours, one per row; needs at least 3 columns
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written in `ans`
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written in `ans`
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
  END SUBROUTINE obj_GetElementToElements2_
END INTERFACE

!----------------------------------------------------------------------------
!                                          GetBoundaryElementData@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the boundary facets of an element
!
! Returns the local facet numbers of an element that lie on the boundary
! of the mesh.
!
! The result has size zero if the element has no boundary facet.
! Call `InitiateBoundaryData` first to build the data.
!
! Returns:
!   ans(:) : INTEGER(I4B), allocatable - local facet numbers on the boundary
!
! See also: [[obj_InitiateBoundaryData]]

INTERFACE
  MODULE FUNCTION obj_GetBoundaryElementData(obj, globalElement, islocal) &
    RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! local facet numbers on the boundary
  END FUNCTION obj_GetBoundaryElementData
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetOrder@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the order of the mesh
!
! Returns the largest order of the elements in the mesh.
!
! The first call computes the order from the elements and stores it in
! `obj%maxElemOrder`. It also sets `obj%isMaxElemOrderSet` to true.
! Later calls return the saved value.
! `Deallocate` resets both components.
! A mesh with no elements has order 0.
!
! Changes:
!   - 2026-10-23: Implemented; the mesh saves the result
!
! Returns:
!   ans : INTEGER(I4B) - largest order of the elements
!
! See also: [[obj_GetOrder2]], [[obj_GetOrder_]]

INTERFACE
  MODULE FUNCTION obj_GetOrder1(obj) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    INTEGER(I4B) :: ans
    !! largest order of the elements
  END FUNCTION obj_GetOrder1
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetOrder@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-29
! summary: Get the order of an element
!
! Returns the order of one element.
!
! Pass the element by its global number.
! If `islocal` is true, pass its local number instead.
!
! Returns:
!   ans : INTEGER(I4B) - order of the element
!
! See also: [[obj_GetOrder_]], [[obj_GetOrder1]]

INTERFACE
  MODULE FUNCTION obj_GetOrder2(obj, globalElement, islocal) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
    INTEGER(I4B) :: ans
    !! order of the element
  END FUNCTION obj_GetOrder2
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetOrder@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-08-24
! summary: Get the order of all elements
!
! Writes the order of every element into `order`.
! The order of the element with local number `i` goes to `order(i)`.
! The routine does not allocate `order`.
!
! See also: [[obj_GetOrder2]]

INTERFACE
  MODULE SUBROUTINE obj_GetOrder_(obj, order, tsize)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(INOUT) :: order(:)
    !! order of the elements, size must be at least the number of elements
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written in `order`
  END SUBROUTINE obj_GetOrder_
END INTERFACE

!----------------------------------------------------------------------------
!                                                         GetNSD@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the number of spatial dimensions
!
! Returns the number of spatial dimensions of the mesh.
!
! Returns:
!   ans : INTEGER(I4B) - number of spatial dimensions of the mesh
!
! See also: [[obj_Initiate]]

INTERFACE
  MODULE FUNCTION obj_GetNSD(obj) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B) :: ans
    !! number of spatial dimensions of the mesh
  END FUNCTION obj_GetNSD
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetXidimension@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the dimension of the elements
!
! Returns the topological dimension of the elements.
! The value is 0 for points, 1 for curves, 2 for surfaces and 3 for
! volumes.
!
! Returns:
!   ans : INTEGER(I4B) - dimension of the elements, from 0 to 3
!
! See also: [[obj_Initiate]]

INTERFACE
  MODULE FUNCTION obj_GetXidimension(obj) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B) :: ans
    !! xidimension of the elements: 0 point, 1 curve, 2 surface, 3 volume
  END FUNCTION obj_GetXidimension
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetMaterial@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the material id of a medium of an element
!
! Returns the material id that element `globalElement` has in medium
! `medium`.
!
! `medium` must not exceed the number of media of the element.
! See [[obj_GetTotalMaterial1]].
!
! Returns:
!   ans : INTEGER(I4B) - material id of the medium
!
! See also: [[obj_SetMaterial1]]

INTERFACE
  MODULE FUNCTION obj_GetMaterial1(obj, medium, globalElement, islocal) &
    RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: medium
    !! medium number
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
    INTEGER(I4B) :: ans
    !! material id of the medium
  END FUNCTION obj_GetMaterial1
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetMaterial@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the number of media of an element
!
! Returns the number of media of an element.
! The result is zero if the element has no medium.
!
! Returns:
!   ans : INTEGER(I4B) - number of media of the element (zero if none)
!
! See also: [[obj_SetMaterial1]]

INTERFACE
  MODULE FUNCTION obj_GetTotalMaterial1(obj, globalElement, islocal) &
    RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
    INTEGER(I4B) :: ans
    !! number of media of the element (zero if none)
  END FUNCTION obj_GetTotalMaterial1
END INTERFACE

!----------------------------------------------------------------------------
!                                           GetTotalFacetElements@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the number of facet elements
!
! Returns the number of internal and boundary facet elements together.
! `InitiateFacetElements` builds them.
! The result is zero before that call.
!
! Returns:
!   ans : INTEGER(I4B) - number of facet elements
!
! See also: [[obj_InitiateFacetElements]]

INTERFACE
  MODULE FUNCTION obj_GetTotalFacetElements(obj) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B) :: ans
    !! number of facet elements
  END FUNCTION obj_GetTotalFacetElements
END INTERFACE

!----------------------------------------------------------------------------
!                                   GetTotalInternalFacetElements@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the number of internal facet elements
!
! Returns the number of internal facet elements.
! An internal facet lies between two elements of the mesh.
! The result is zero before you call `InitiateFacetElements`.
!
! Returns:
!   ans : INTEGER(I4B) - number of internal facet elements
!
! See also: [[obj_InitiateFacetElements]]

INTERFACE
  MODULE FUNCTION obj_GetTotalInternalFacetElements(obj) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B) :: ans
    !! number of internal facet elements
  END FUNCTION obj_GetTotalInternalFacetElements
END INTERFACE

!----------------------------------------------------------------------------
!                                   GetTotalBoundaryFacetElements@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Get the number of boundary facet elements
!
! Returns the number of boundary facet elements.
! The count includes both boundary and domain boundary facet elements.
! The result is zero before you call `InitiateFacetElements`.
!
! Returns:
!   ans : INTEGER(I4B) - number of boundary and domain boundary facets
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/SetFacetParam_test_1.F90)
!
! See also: [[obj_InitiateFacetElements]],
!   [[obj_GetTotalInternalFacetElements]]

INTERFACE
  MODULE FUNCTION obj_GetTotalBoundaryFacetElements(obj) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B) :: ans
    !! number of boundary and domain boundary facet elements
  END FUNCTION obj_GetTotalBoundaryFacetElements
END INTERFACE

!----------------------------------------------------------------------------
!                                            GetMasterCellNumber@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the master cell of a facet element
!
! Returns the global element number of the master cell of a facet element.
! Every facet element has a master cell.
! An internal facet element also has a slave cell.
!
! Call `InitiateFacetElements` first to build the facet elements.
!
! Changes:
!   - 2026-10-23: Removed the unused `elementType` argument
!
! Returns:
!   ans : INTEGER(I4B) - global element number of the master cell
!
! See also: [[obj_GetCellNumber]], [[obj_GetSlaveCellNumber]]

INTERFACE
  MODULE FUNCTION obj_GetMasterCellNumber(obj, facetElement) &
    RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: facetElement
    !! facet element number
    INTEGER(I4B) :: ans
    !! global element number of the master cell
  END FUNCTION obj_GetMasterCellNumber
END INTERFACE

!----------------------------------------------------------------------------
!                                            GetSlaveCellNumber@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the slave cell of a facet element
!
! Returns the global element number of the slave cell of a facet element.
! Internal facet elements have a slave cell.
! For other facet elements the result is zero.
!
! Call `InitiateFacetElements` first to build the facet elements.
!
! Changes:
!   - 2026-10-23: Removed the unused `elementType` argument
!
! Returns:
!   ans : INTEGER(I4B) - global element number of the slave cell, zero if none
!
! See also: [[obj_GetCellNumber]], [[obj_GetMasterCellNumber]]

INTERFACE
  MODULE FUNCTION obj_GetSlaveCellNumber(obj, facetElement) &
    RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: facetElement
    !! facet element number
    INTEGER(I4B) :: ans
    !! global element number of the slave cell, zero if none
  END FUNCTION obj_GetSlaveCellNumber
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetCellNumber@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the master and slave cells of a facet
!
! Returns the global element numbers of the master and slave cells of a
! facet element, in one array.
! Every facet element has a master cell.
! Internal facet elements have a slave cell.
! For other facet elements the slave entry is zero.
!
! Call `InitiateFacetElements` first to build the facet elements.
!
! Changes:
!   - 2026-10-23: Removed the unused `elementType` argument
!
! Returns:
!   ans(2) : INTEGER(I4B) - `ans(1)` master cell, `ans(2)` slave cell,
!     zero if none
!
! See also: [[obj_GetMasterCellNumber]], [[obj_GetSlaveCellNumber]],
!   [[obj_GetLocalFacetID]], [[AbstractMeshGetFacetConnectivity]],
!   [[obj_GetFacetParam]], [[obj_isDomainFacetElement]]

INTERFACE
  MODULE FUNCTION obj_GetCellNumber(obj, facetElement) &
    RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: facetElement
    !! facet element number
    INTEGER(I4B) :: ans(2)
    !! ans(1) master cell, ans(2) slave cell (zero if none)
  END FUNCTION obj_GetCellNumber
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetLocalFacetID@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the local facet ID of a facet element
!
! Returns the local facet number of a facet element in its master cell or
! in its slave cell.
! If `isMaster` is true, the result refers to the master cell.
! Otherwise it refers to the slave cell.
!
! Call `InitiateFacetElements` first to build the facet elements.
!
! Changes:
!   - 2026-10-23: Removed the unused `elementType` argument
!
! Returns:
!   ans : INTEGER(I4B) - local facet number in the master or slave cell
!
! See also: [[obj_GetCellNumber]]

INTERFACE
  MODULE FUNCTION obj_GetLocalFacetID(obj, facetElement, &
                                      isMaster) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: facetElement
    !! facet element number
    LOGICAL(LGT), INTENT(IN) :: isMaster
    !! if true, use the master cell, else the slave cell
    INTEGER(I4B) :: ans
    !! local facet number in the master (or slave) cell
  END FUNCTION obj_GetLocalFacetID
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetGlobalFaceNumber@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-21
! summary: Get the global face number of a local face
!
! Returns the global face number of a face of an element.
! The argument `localFaceNumber` selects the face in the element.
!
! Call `InitiateFaceConnectivity` first to number the faces.
!
! Returns:
!   ans : INTEGER(I4B) - global face number
!
! See also: [[obj_InitiateFaceConnectivity]], [[obj_GetGlobalEdgeNumber]]

INTERFACE
  MODULE FUNCTION obj_GetGlobalFaceNumber(obj, globalElement, &
                                          localFaceNumber, &
                                          islocal) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! local face number in the element
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
    INTEGER(I4B) :: ans
    !! global face number
  END FUNCTION obj_GetGlobalFaceNumber
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetGlobalEdgeNumber@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Get the global edge number of a local edge
!
! Returns the global edge number of an edge of an element.
! The argument `localEdgeNumber` selects the edge in the element.
!
! Call `InitiateEdgeConnectivity` first to number the edges.
!
! Returns:
!   ans : INTEGER(I4B) - global edge number
!
! See also: [[obj_InitiateEdgeConnectivity]], [[obj_GetGlobalFaceNumber]]

INTERFACE
  MODULE FUNCTION obj_GetGlobalEdgeNumber(obj, globalElement, &
                                          localEdgeNumber, &
                                          islocal) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    INTEGER(I4B), INTENT(IN) :: localEdgeNumber
    !! local edge number in the element
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
    INTEGER(I4B) :: ans
    !! global edge number
  END FUNCTION obj_GetGlobalEdgeNumber
END INTERFACE

!----------------------------------------------------------------------------
!                                                       FindFace@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-20
! summary: Find a face in an element
!
! Checks whether a set of nodes forms a face of an element.
! If it does, the routine returns the local face number of that face.
! The order of the nodes in `faceCon` does not matter.
!
! If `onlyBoundaryElement` is true, the routine first initiates the
! boundary data of the mesh.
! It then skips elements that are not boundary elements.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/FindEdge_test_1.F90)
!   also tests `FindFace`
!
! See also: [[obj_FindEdge]]

INTERFACE
  MODULE SUBROUTINE obj_FindFace(obj, globalElement, faceCon, isFace, &
                                 localFaceNumber, onlyBoundaryElement, &
                                 islocal)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    INTEGER(I4B), INTENT(IN) :: faceCon(:)
    !! global vertex node numbers of the face
    LOGICAL(LGT), INTENT(OUT) :: isFace
    !! true if `faceCon` is a face of the element
    INTEGER(I4B), INTENT(OUT) :: localFaceNumber
    !! local face number, zero if not found
    LOGICAL(LGT), INTENT(IN) :: onlyBoundaryElement
    !! if true, the routine skips an element that is not a boundary element
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
  END SUBROUTINE obj_FindFace
END INTERFACE

!----------------------------------------------------------------------------
!                                                       FindEdge@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-20
! summary: Find an edge in an element
!
! Checks whether a pair of nodes forms an edge of an element.
! If it does, the routine returns the local edge number of that edge.
! The order of the nodes in `edgeCon` does not matter.
!
! If `onlyBoundaryElement` is true, the routine first initiates the
! boundary data of the mesh.
! It then skips elements that are not boundary elements.
!
! Use it with volume meshes.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/FindEdge_test_1.F90)
!
! See also: [[obj_FindFace]]

INTERFACE
  MODULE SUBROUTINE obj_FindEdge(obj, globalElement, edgeCon, isEdge, &
                                 localEdgeNumber, onlyBoundaryElement, &
                                 islocal)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    INTEGER(I4B), INTENT(IN) :: edgeCon(:)
    !! global node numbers of the edge
    LOGICAL(LGT), INTENT(OUT) :: isEdge
    !! true if `edgeCon` is an edge of the element
    INTEGER(I4B), INTENT(OUT) :: localEdgeNumber
    !! local edge number, zero if not found
    LOGICAL(LGT), INTENT(IN) :: onlyBoundaryElement
    !! if true, the routine skips an element that is not a boundary element
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
  END SUBROUTINE obj_FindEdge
END INTERFACE

!----------------------------------------------------------------------------
!                                           GetFacetConnectivity@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the connectivity of a facet element
!
! Returns the global node numbers of a facet element, as seen from its
! master cell or its slave cell.
! If `isMaster` is true, it uses the master cell.
! Otherwise it uses the slave cell.
! The array has size zero if that cell does not exist.
!
! Call `InitiateFacetElements` first to build the facet elements.
!
! Changes:
!   - 2026-10-23: Removed the unused `elementType` argument
!
! Returns:
!   ans(:) : INTEGER(I4B), allocatable - global node numbers of the facet
!
! See also: [[obj_GetCellNumber]]

INTERFACE
  MODULE FUNCTION AbstractMeshGetFacetConnectivity(obj, facetElement, &
                                                   isMaster) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: facetElement
    !! facet element number
    LOGICAL(LGT), INTENT(IN) :: isMaster
    !! if true, use the master cell, else the slave cell
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! global node numbers of the facet
  END FUNCTION AbstractMeshGetFacetConnectivity
END INTERFACE

!----------------------------------------------------------------------------
!                                           GetFacetConnectivity@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the connectivity of a facet of an element
!
! Returns the global node numbers of one local facet of an element.
! A facet is a point in 1D, an edge in 2D and a face in 3D.
! The function allocates `ans` with the size of the facet.
!
! The number of nodes depends on the dimension of the elements.
!
! 1. In 1D, the facet is one node of the element.
! 2. In 2D, the facet has `order + 1` nodes, where `order` is the
!    order of the element.
! 3. In 3D, the facet has the number of nodes of local face `iface`.
!
! Returns:
!   ans(:) : INTEGER(I4B), allocatable - global node numbers of the facet
!
! See also: [[obj_GetFacetConnectivity_]], [[obj_GetTotalFacetConnectivity]]

INTERFACE
  MODULE FUNCTION obj_GetFacetConnectivity(obj, globalElement, &
                                           iface, islocal) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if islocal is true
    INTEGER(I4B), INTENT(IN) :: iface
    !! local facet number in the element
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default false
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! global node numbers of the facet
  END FUNCTION obj_GetFacetConnectivity
END INTERFACE

!----------------------------------------------------------------------------
!                                           GetFacetConnectivity_@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the connectivity of a facet without allocation
!
! Writes the global node numbers of one local facet of an element
! into `ans`, and returns the number of entries in `tsize`.
! It does not allocate memory.
!
! The caller must give an `ans` that is large enough for the facet.
! Use `GetTotalFacetConnectivity` to get the number of nodes.
!
! See also: [[obj_GetFacetConnectivity]], [[obj_GetTotalFacetConnectivity]]

INTERFACE
  MODULE SUBROUTINE obj_GetFacetConnectivity_(obj, globalElement, &
                                              iface, ans, tsize, islocal)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if islocal is true
    INTEGER(I4B), INTENT(IN) :: iface
    !! local facet number in the element
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default false
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! global node numbers of the facet, size must be at least `tsize`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written in ans
  END SUBROUTINE obj_GetFacetConnectivity_
END INTERFACE

!----------------------------------------------------------------------------
!                                           GetFacetConnectivity_@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the number of nodes of a facet
!
! Returns the number of nodes of one local facet of an element.
! This is the size of the array that `GetFacetConnectivity` returns.
!
! Returns:
!   ans : INTEGER(I4B) - number of nodes of the facet
!
! See also: [[obj_GetFacetConnectivity]], [[obj_GetFacetConnectivity_]]

INTERFACE
  MODULE FUNCTION obj_GetTotalFacetConnectivity(obj, globalElement, &
                                                iface, islocal) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if islocal is true
    INTEGER(I4B), INTENT(IN) :: iface
    !! local facet number in the element
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default false
    INTEGER(I4B) :: ans
    !! number of nodes of the facet
  END FUNCTION obj_GetTotalFacetConnectivity
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetQuery@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Get the parameters of the mesh
!
! Returns the mesh parameters that the caller asks for.
! Each present argument receives the component of `obj` with the same
! name. The routine ignores absent arguments.
!
! Use [[obj_GetElemType]] for the type of an element.
!
! Changes:
!   - 2026-12-20: The routine returns `xidim`, `x`, `y` and `z`. Before,
!     it did not set them. The argument `elemType` is removed, because a
!     mesh can have several element types.
!
! Examples
!
! - [test 1](|classes|FEMesh/examples/GetParam_test_1.F90)
!
! See also: [[obj_SetParam]], [[obj_SetBoundingBox1]], [[obj_SetBoundingBox2]]

INTERFACE AbstractMeshGetParam
  MODULE SUBROUTINE obj_GetParam(obj, isInitiated, &
                                 isNodeToElementsInitiated, &
                                 isNodeToNodesInitiated, &
                                 isExtraNodeToNodesInitiated, &
                                 isElementToElementsInitiated, &
                                 isBoundaryDataInitiated, &
                                 isFacetDataInitiated, uid, xidim, &
                                 nsd, maxNptrs, minNptrs, maxElemNum, &
                                 minElemNum, tNodes, tElements, minX, minY, &
                                 minZ, maxX, maxY, maxZ, x, y, z, &
                                 tElements_topology_wise, tElemTopologies, &
                                 elemTopologies)

    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    LOGICAL(LGT), INTENT(OUT), OPTIONAL :: isInitiated, &
                                           isNodeToElementsInitiated, &
                                           isNodeToNodesInitiated, &
                                           isExtraNodeToNodesInitiated, &
                                           isElementToElementsInitiated, &
                                           isBoundaryDataInitiated, &
                                           isFacetDataInitiated
    !! status flags of the mesh
    INTEGER(I4B), INTENT(OUT), OPTIONAL :: uid, xidim, nsd, &
                                           maxNptrs, minNptrs, maxElemNum, &
                                           minElemNum, tNodes, tElements, &
                                           tElements_topology_wise(8), &
                                           tElemTopologies, elemTopologies(8)
    !! scalar parameters of the mesh
    REAL(DFP), INTENT(OUT), OPTIONAL :: minX, minY, minZ, maxX, maxY, maxZ, &
                                        x, y, z
    !! bounding box and centroid of the mesh
  END SUBROUTINE obj_GetParam
END INTERFACE AbstractMeshGetParam

!----------------------------------------------------------------------------
!                                                GetMinElemNumber@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Get the minimum element number
!
! Returns the smallest global element number of the mesh.
! Initiate the mesh before you call this function.
!
! Returns:
!   ans : INTEGER(I4B) - smallest global element number
!
! See also: [[obj_Initiate]]

INTERFACE
  MODULE FUNCTION obj_GetMinElemNumber(obj) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B) :: ans
    !! smallest global element number
  END FUNCTION obj_GetMinElemNumber
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetMaxElemNumber@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Get the maximum element number
!
! Returns the largest global element number of the mesh.
! Initiate the mesh before you call this function.
!
! Returns:
!   ans : INTEGER(I4B) - largest global element number
!
! See also: [[obj_Initiate]]

INTERFACE
  MODULE FUNCTION obj_GetMaxElemNumber(obj) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B) :: ans
    !! largest global element number
  END FUNCTION obj_GetMaxElemNumber
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetMinNodeNumber@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Get the minimum node number
!
! Returns the smallest global node number of the mesh.
! Initiate the mesh before you call this function.
!
! Returns:
!   ans : INTEGER(I4B) - smallest global node number
!
! See also: [[obj_Initiate]]

INTERFACE
  MODULE FUNCTION obj_GetMinNodeNumber(obj) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B) :: ans
    !! smallest global node number
  END FUNCTION obj_GetMinNodeNumber
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetMaxNodeNumber@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Get the maximum node number
!
! Returns the largest global node number of the mesh.
! Initiate the mesh before you call this function.
!
! Returns:
!   ans : INTEGER(I4B) - largest global node number
!
! See also: [[obj_Initiate]]

INTERFACE
  MODULE FUNCTION obj_GetMaxNodeNumber(obj) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B) :: ans
    !! largest global node number
  END FUNCTION obj_GetMaxNodeNumber
END INTERFACE

!----------------------------------------------------------------------------
!                                                         isInit@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Returns true if the mesh is initiated
!
! Returns `.TRUE.` once the mesh is ready for use.
! Otherwise it returns `.FALSE.`.
!
! Returns:
!   ans : LOGICAL(LGT) - status flag
!
! See also: [[obj_Initiate]]

INTERFACE
  MODULE FUNCTION obj_isInit(obj) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    LOGICAL(LGT) :: ans
    !! status flag
  END FUNCTION obj_isInit
END INTERFACE

!----------------------------------------------------------------------------
!                                                         isInit@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Returns true if node to elements data is initiated
!
! Returns `.TRUE.` after the node to elements data exists.
! This data lists the elements around each node.
! Otherwise the function returns `.FALSE.`.
!
! Returns:
!   ans : LOGICAL(LGT) - status flag
!
! See also: [[obj_InitiateNodeToElements]]

INTERFACE
  MODULE FUNCTION obj_isNodeToElements(obj) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    LOGICAL(LGT) :: ans
    !! status flag
  END FUNCTION obj_isNodeToElements
END INTERFACE

!----------------------------------------------------------------------------
!                                                         isInit@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Returns true if node to nodes data is initiated
!
! Returns `.TRUE.` after the node to nodes data exists.
! This data lists the nodes connected to each node.
! Otherwise the function returns `.FALSE.`.
!
! Returns:
!   ans : LOGICAL(LGT) - status flag
!
! See also: [[obj_InitiateNodetoNodes]]

INTERFACE
  MODULE FUNCTION obj_isNodeToNodes(obj) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    LOGICAL(LGT) :: ans
    !! status flag
  END FUNCTION obj_isNodeToNodes
END INTERFACE

!----------------------------------------------------------------------------
!                                              isExtraNodeToNodes@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Returns true if extra node to nodes data is initiated
!
! Returns `.TRUE.` after the extra node to nodes data exists.
! Otherwise the function returns `.FALSE.`.
!
! Returns:
!   ans : LOGICAL(LGT) - status flag
!
! See also: [[obj_InitiateExtraNodetoNodes]]

INTERFACE
  MODULE FUNCTION obj_isExtraNodeToNodes(obj) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    LOGICAL(LGT) :: ans
    !! status flag
  END FUNCTION obj_isExtraNodeToNodes
END INTERFACE

!----------------------------------------------------------------------------
!                                                         isInit@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Returns true if element to elements data is initiated
!
! Returns `.TRUE.` after the element to elements data exists.
! This data lists the neighbours of each element.
! Otherwise the function returns `.FALSE.`.
!
! Returns:
!   ans : LOGICAL(LGT) - status flag
!
! See also: [[obj_InitiateElementToElements]]

INTERFACE
  MODULE FUNCTION obj_isElementToElements(obj) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    LOGICAL(LGT) :: ans
    !! status flag
  END FUNCTION obj_isElementToElements
END INTERFACE

!----------------------------------------------------------------------------
!                                                         isInit@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Returns true if the edge connectivity is initiated
!
! Returns `.TRUE.` after the edge connectivity exists.
! Otherwise it returns `.FALSE.`.
!
! Returns:
!   ans : LOGICAL(LGT) - status flag
!
! See also: [[obj_InitiateEdgeConnectivity]]

INTERFACE
  MODULE FUNCTION obj_isEdgeConnectivity(obj) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    LOGICAL(LGT) :: ans
    !! status flag
  END FUNCTION obj_isEdgeConnectivity
END INTERFACE

!----------------------------------------------------------------------------
!                                                         isInit@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Returns true if the face connectivity is initiated
!
! Returns `.TRUE.` after the face connectivity exists.
! Otherwise it returns `.FALSE.`.
!
! Returns:
!   ans : LOGICAL(LGT) - status flag
!
! See also: [[obj_InitiateFaceConnectivity]]

INTERFACE
  MODULE FUNCTION obj_isFaceConnectivity(obj) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    LOGICAL(LGT) :: ans
    !! status flag
  END FUNCTION obj_isFaceConnectivity
END INTERFACE

!----------------------------------------------------------------------------
!                                                         isInit@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Returns true if the boundary data is initiated
!
! Returns `.TRUE.` after the boundary data exists.
! Otherwise it returns `.FALSE.`.
!
! Returns:
!   ans : LOGICAL(LGT) - status flag
!
! See also: [[obj_InitiateBoundaryData]]

INTERFACE
  MODULE FUNCTION obj_isBoundaryData(obj) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    LOGICAL(LGT) :: ans
    !! status flag
  END FUNCTION obj_isBoundaryData
END INTERFACE

!----------------------------------------------------------------------------
!                                                         isInit@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Returns true if the facet data is initiated
!
! Returns `.TRUE.` after the facet data exists.
! Otherwise it returns `.FALSE.`.
!
! Returns:
!   ans : LOGICAL(LGT) - status flag
!
! See also: [[obj_InitiateFacetElements]]

INTERFACE
  MODULE FUNCTION obj_isFacetData(obj) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    LOGICAL(LGT) :: ans
    !! status flag
  END FUNCTION obj_isFacetData
END INTERFACE

!----------------------------------------------------------------------------
!                                                 isElementActive@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Returns true if an element is active
!
! Returns `.TRUE.` if the element is active.
! Otherwise it returns `.FALSE.`.
!
! The element number must belong to the mesh.
!
! Returns:
!   ans : LOGICAL(LGT) - true if the element is active
!
! See also: [[obj_isElementPresent]]

INTERFACE
  MODULE FUNCTION obj_isElementActive(obj, globalElement, islocal) &
    RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
    LOGICAL(LGT) :: ans
    !! true if the element is active
  END FUNCTION obj_isElementActive
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetFacetParam@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-14
! summary: Get the parameters of a facet element
!
! Returns the type of a facet element.
! The type is `INTERNAL_ELEMENT`, `BOUNDARY_ELEMENT` or
! `DOMAIN_BOUNDARY_ELEMENT`.
!
! Build the facet data before you call this routine.
!
! See also: [[obj_SetFacetParam]], [[obj_GetCellNumber]]

INTERFACE
  MODULE SUBROUTINE obj_GetFacetParam(obj, facetElement, elementType)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: facetElement
    !! facet element number
    INTEGER(I4B), INTENT(OUT), OPTIONAL :: elementType
    !! facet element type
  END SUBROUTINE obj_GetFacetParam
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetTotalEntities@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-15
! summary: Get the number of entities of an element
!
! Returns the number of nodes, edges and faces of one element.
! The fourth entry is always 1, the element itself.
!
! The counts of edges and faces are the sizes of the edge and face
! lists stored for the element. They are zero until the edge and face
! connectivity of the mesh exists.
!
! Returns:
!   ans(4) : INTEGER(I4B) - nodes, edges, faces, 1
!
! See also: [[obj_GetTotalEntities2]], [[obj_InitiateEdgeConnectivity]]

INTERFACE
  MODULE FUNCTION obj_GetTotalEntities1(obj, globalElement, islocal) &
    RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
    INTEGER(I4B) :: ans(4)
    !! nodes, edges, faces, 1
  END FUNCTION obj_GetTotalEntities1
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetTotalEntities@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-15
! summary: Get the number of entities of the mesh
!
! Returns the total number of nodes, edges, faces and elements of the
! mesh.
! The edge and face counts are zero until you initiate the edge and face
! connectivity.
!
! Returns:
!   ans(4) : INTEGER(I4B) - nodes, edges, faces, cells
!
! See also: [[obj_GetTotalEntities1]]

INTERFACE
  MODULE FUNCTION obj_GetTotalEntities2(obj) &
    RESULT(ans)
    CLASS(AbstractMesh_), INTENT(IN) :: obj
    !! mesh object
    INTEGER(I4B) :: ans(4)
    !! nodes, edges, faces, cells
  END FUNCTION obj_GetTotalEntities2
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetMaxNodeToElements@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-17
! summary: Get the maximum number of elements around a node
!
! The method initiates the node to elements data if needed.
!
! Returns:
!   ans : INTEGER(I4B) - largest number of elements around a node
!
! See also: [[obj_InitiateNodeToElements]]

INTERFACE
  MODULE FUNCTION obj_GetMaxNodeToElements(obj) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    INTEGER(I4B) :: ans
    !! largest number of elements around a node
  END FUNCTION obj_GetMaxNodeToElements
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetMaxNodeToNodes@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-17
! summary: Get the maximum number of nodes around a node
!
! The method initiates the node to nodes data if needed.
! The node itself is not counted.
!
! Returns:
!   ans : INTEGER(I4B) - largest number of nodes connected to a node
!
! See also: [[obj_InitiateNodetoNodes]]

INTERFACE
  MODULE FUNCTION obj_GetMaxNodeToNodes(obj) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    INTEGER(I4B) :: ans
    !! largest number of nodes connected to a node
  END FUNCTION obj_GetMaxNodeToNodes
END INTERFACE

!----------------------------------------------------------------------------
!                                         GetMaxElementToElements@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-17
! summary: Get the maximum number of elements around an element
!
! The method initiates the element to elements data if needed.
!
! Returns:
!   ans : INTEGER(I4B) - largest number of neighbours of an element
!
! See also: [[obj_InitiateElementToElements]]

INTERFACE
  MODULE FUNCTION obj_GetMaxElementToElements(obj) RESULT(ans)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    INTEGER(I4B) :: ans
    !! largest number of neighbours of an element
  END FUNCTION obj_GetMaxElementToElements
END INTERFACE

!----------------------------------------------------------------------------
!                                           InitiateKdtree@NodeDataMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-10
! summary: Initiate the kdtree of the mesh
!
! Builds a kdtree of the node coordinates.
! It uses the first `nsd` coordinates of each node.
! The tree is not sorted.
!
! `GetNearestNode` and `GetNptrsInBox` call this method when needed.
! The method deallocates a tree built earlier first.
!
! See also: [[obj_DeallocateKdtree]], [[obj_GetNearestNode1]],
!   [[obj_GetNptrsInBox]]

INTERFACE
  MODULE SUBROUTINE obj_InitiateKdtree(obj)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
  END SUBROUTINE obj_InitiateKdtree
END INTERFACE

!----------------------------------------------------------------------------
!                                     InitiateNodeToElements@NodeDataMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Initiate the node to elements data
!
! For every node, stores the global element numbers around it.
! Use `GetNodeToElements` to read the data.
! The method does nothing if the data already exists.
!
! See also: [[obj_GetNodeToElements1]], [[obj_isNodeToElements]],
!   [[obj_GetMaxNodeToElements]]

INTERFACE
  MODULE SUBROUTINE obj_InitiateNodeToElements(obj)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
  END SUBROUTINE obj_InitiateNodeToElements
END INTERFACE

!----------------------------------------------------------------------------
!                                         InitiateNodeToNode@NodeDataMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Initiate the node to nodes data
!
! For every node, stores the nodes of the elements around it.
! The node itself is not stored.
! Use `GetNodeToNodes` to read the data.
!
! The method first initiates the node to elements data, if needed.
! The method does nothing if the data already exists.
!
! See also: [[obj_GetNodeToNodes1]], [[obj_isNodeToNodes]],
!   [[obj_GetMaxNodeToNodes]]

INTERFACE
  MODULE SUBROUTINE obj_InitiateNodetoNodes(obj)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
  END SUBROUTINE obj_InitiateNodetoNodes
END INTERFACE

!----------------------------------------------------------------------------
!                                   InitiateExtraNodeToNode@NodeDataMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Initiate the extra node to nodes data
!
! For every node, stores the extra nodes used by edge based stabilization
! methods.
!
! The method first initiates the node to nodes, node to elements and
! element to elements data, if needed.
! The method does nothing if the extra data already exists.
!
! See also: [[obj_InitiateNodetoNodes]], [[obj_isExtraNodeToNodes]]

INTERFACE
  MODULE SUBROUTINE obj_InitiateExtraNodetoNodes(obj)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
  END SUBROUTINE obj_InitiateExtraNodetoNodes
END INTERFACE

!----------------------------------------------------------------------------
!                               InitiateElementToElements@ElementDataMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Initiate the element to elements data
!
! For every element, stores the neighbour elements and the shared facets.
! Then it marks the boundary elements and the boundary nodes.
! In surface and volume meshes, it numbers the faces too.
!
! The HDF5 import calls this method.
! The method does nothing if the data already exists.
!
! See also: [[obj_GetElementToElements]], [[obj_isElementToElements]],
!   [[obj_GetMaxElementToElements]]

INTERFACE
  MODULE SUBROUTINE obj_InitiateElementToElements(obj)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
  END SUBROUTINE obj_InitiateElementToElements
END INTERFACE

!----------------------------------------------------------------------------
!                                  InitiateBoundaryData@BoundaryDataMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Initiate the boundary data
!
! For every boundary element, stores the local facets on the boundary
! of the mesh.
!
! The method first initiates the element to elements data.
! That step fills the boundary data.
! The method does nothing if the boundary data already exists.
!
! See also: [[obj_GetBoundaryElementData]], [[obj_isBoundaryData]],
!   [[obj_InitiateElementToElements]]

INTERFACE
  MODULE SUBROUTINE obj_InitiateBoundaryData(obj)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
  END SUBROUTINE obj_InitiateBoundaryData
END INTERFACE

!----------------------------------------------------------------------------
!                                   InitiateEdgeConnectivity@EdgeDataMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-07
! summary: Initiate the edge connectivity
!
! Numbers the edges of the mesh.
! An edge shared by several elements gets the same global edge number in
! each of them.
!
! The method does nothing if the edge connectivity already exists.
! Call `GetTotalEdges` to get the number of edges.
!
! Changes:
!   - 2026-12-20: The routine finds the edges with buckets. Before, it used
!     a binary tree, which was slow for large meshes and leaked one object
!     for each edge of each element. The edge numbers are the same.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/InitiateFaceConnectivity_test_1.F90)
!
! See also: [[obj_GetGlobalEdgeNumber]], [[obj_GetTotalEdges]],
!   [[obj_isEdgeConnectivity]]

INTERFACE
  MODULE SUBROUTINE obj_InitiateEdgeConnectivity(obj)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
  END SUBROUTINE obj_InitiateEdgeConnectivity
END INTERFACE

!----------------------------------------------------------------------------
!                                   InitiateFaceConnectivity@FaceDataMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-07
! summary: Initiate the face connectivity
!
! Numbers the faces of a surface mesh (`xidim = 2`) or a volume mesh
! (`xidim = 3`).
! A face shared by two elements gets the same global face number in both.
!
! The method does nothing for other meshes.
!
! Changes:
!   - 2026-12-19: Elements with triangle and quadrangle faces share their
!     triangle faces. Before, such a face could get two numbers.
!   - 2026-12-20: The routine finds the faces of a volume mesh with
!     buckets. Before, it used a binary tree, which was slow for large
!     meshes and leaked one object for each face of each element. The face
!     numbers are the same.
!   - 2026-12-20: The third entry of the orientation of a triangle face is
!     zero. Before, it was not set.
!   - 2026-12-20: The routine works for volume elements of higher order.
!     Before, it wrote past its arrays.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/InitiateFaceConnectivity_test_1.F90)
! - [test 2](|classes|AbstractMesh/examples/InitiateFaceConnectivity_test_2.F90)
!
! See also: [[obj_GetGlobalFaceNumber]], [[obj_GetTotalFaces]],
!   [[obj_isFaceConnectivity]]

INTERFACE
  MODULE SUBROUTINE obj_InitiateFaceConnectivity(obj)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
  END SUBROUTINE obj_InitiateFaceConnectivity
END INTERFACE

!----------------------------------------------------------------------------
!                                     InitiateFacetElements@FacetDataMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Initiate the facet elements
!
! Makes one facet element for every internal facet and every boundary
! facet.
! A facet is a face in a volume mesh and an edge in a surface mesh.
!
! The method first initiates the element to elements data and the boundary
! data, if needed.
! It marks every boundary facet as `DOMAIN_BOUNDARY_ELEMENT`.
! A domain can change this mark when it knows the neighbouring meshes.
!
! The method does nothing if the facet data already exists.
! It also does nothing for point and curve meshes (`xidim <= 1`), because
! they have no facet elements.
!
! See also: [[obj_GetTotalFacetElements]], [[obj_GetCellNumber]],
!   [[obj_isFacetData]]

INTERFACE
  MODULE SUBROUTINE obj_InitiateFacetElements(obj)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
  END SUBROUTINE obj_InitiateFacetElements
END INTERFACE

!----------------------------------------------------------------------------
!                                                   SetShowTime@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-31
! summary: Set the showTime option
!
! Sets the `showTime` option of the mesh to `VALUE`.
! If `showTime` is true, the mesh prints the time taken by its operations
! on the standard output.

INTERFACE
  MODULE SUBROUTINE obj_SetShowTime(obj, VALUE)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    LOGICAL(LGT), INTENT(IN) :: VALUE
    !! value of `showTime`
  END SUBROUTINE obj_SetShowTime
END INTERFACE

!----------------------------------------------------------------------------
!                                                    SetNodeCoord@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Set the coordinates of all nodes
!
! Sets the coordinates of all nodes of the mesh from `nodeCoord`. Column `i`
! belongs to the local node `i`, like in [[obj_GetNodeCoord2]].
!
! If `addContribution` is true, the routine adds `scale * nodeCoord` to the
! current coordinates instead.
!
! The routine uses only the first `nsd` rows of `nodeCoord`. It also frees
! the kdtree of the mesh and sets the bounding box parameters again.
!
! `SetNodeCoord` is a generic method with two use cases:
!
! - `nodeCoord`: all nodes, this routine.
! - `nodeCoord` and `globalNode(:)`: a list of nodes, see
!   [[obj_SetNodeCoord2]].
!
! @note
! In debug builds the routine raises an error if `nodeCoord` has fewer rows
! than `nsd`, or if the number of columns is not the number of nodes.
! @endnote
!
! @note
! Other meshes of the same domain do not change. To change them all, use
! the method `SetNodeCoord` of the domain.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/SetNodeCoord_test_1.F90)
!
! See also: [[obj_SetNodeCoord2]], [[obj_GetNodeCoord2]],
!   [[AbstractDomain_:SetNodeCoord]]

INTERFACE
  MODULE SUBROUTINE obj_SetNodeCoord1(obj, nodeCoord, scale, &
                                      addContribution)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    REAL(DFP), INTENT(IN) :: nodeCoord(:, :)
    !! node coordinates in `xiJ` format, one column for each node
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! factor of `nodeCoord` when `addContribution` is true; default is 1
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! if true, adds `scale * nodeCoord` to the current values;
    !! default is false
  END SUBROUTINE obj_SetNodeCoord1
END INTERFACE

!----------------------------------------------------------------------------
!                                                    SetNodeCoord@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Set the coordinates of a list of nodes
!
! Sets the coordinates of the nodes `globalNode`. Column `i` of `nodeCoord`
! belongs to the node `globalNode(i)`.
! If `islocal` is true, `globalNode` holds local node numbers.
!
! The rest is like in [[obj_SetNodeCoord1]].
!
! @note
! In debug builds the routine raises an error if `nodeCoord` is too small or
! if a node is not in the mesh.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/SetNodeCoord_test_1.F90)
!
! See also: [[obj_SetNodeCoord1]], [[obj_GetNodeCoord4]]

INTERFACE
  MODULE SUBROUTINE obj_SetNodeCoord2(obj, nodeCoord, globalNode, islocal, &
                                      scale, addContribution)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    REAL(DFP), INTENT(IN) :: nodeCoord(:, :)
    !! node coordinates in `xiJ` format, one column for each entry of
    !! `globalNode`
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! global node numbers, or local if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalNode` holds local node numbers; default is false
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! factor of `nodeCoord` when `addContribution` is true; default is 1
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! if true, adds `scale * nodeCoord` to the current values;
    !! default is false
  END SUBROUTINE obj_SetNodeCoord2
END INTERFACE

!----------------------------------------------------------------------------
!                                                  SetBoundingBox@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Set the bounding box of the mesh
!
! Stores the limits of `box` in the mesh.
! The mesh keeps them as `minX`, `maxX`, `minY`, `maxY`, `minZ` and `maxZ`.
!
! See also: [[obj_SetBoundingBox2]], [[obj_GetParam]], [[obj_GetBoundingBox1]]

INTERFACE
  MODULE SUBROUTINE obj_SetBoundingBox1(obj, box)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    TYPE(BoundingBox_), INTENT(IN) :: box
    !! bounding box
  END SUBROUTINE obj_SetBoundingBox1
END INTERFACE

!----------------------------------------------------------------------------
!                                                  SetBoundingBox@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Set the bounding box from node coordinates
!
! Finds the bounding box of the node coordinates `nodes`.
! Then it stores the box in the mesh, as [[obj_SetBoundingBox1]] does.
!
! See also: [[obj_SetBoundingBox1]]

INTERFACE
  MODULE SUBROUTINE obj_SetBoundingBox2(obj, nodes, local_nptrs)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    REAL(DFP), INTENT(IN) :: nodes(:, :)
    !! node coordinates in `xiJ` format, column `i` is global node `i`,
    !! or the node `local_nptrs(i)`
    INTEGER(I4B), INTENT(IN), OPTIONAL :: local_nptrs(:)
    !! map from a global node number to a column of nodes
  END SUBROUTINE obj_SetBoundingBox2
END INTERFACE

!----------------------------------------------------------------------------
!                                                      SetSparsity@SetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Set the sparsity pattern of a matrix
!
! Adds the sparsity pattern of the mesh to `mat`.
! For every node `i` of the mesh, it adds an entry in row `i` for each
! node connected to `i` and for `i` itself.
!
! The method initiates the node to nodes data if needed.
! Row and column numbers are `localNodeNumber(global node)`.
! The method skips a node when its `localNodeNumber` is zero.
!
! After all calls, call `SetSparsity(mat)` of the matrix to finish the
! pattern.
!
! See also: [[obj_SetSparsity2]]

INTERFACE
  MODULE SUBROUTINE obj_SetSparsity1(obj, mat, localNodeNumber, lbound, &
                                     ubound)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    TYPE(CSRMatrix_), INTENT(INOUT) :: mat
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: lbound
    !! lower bound of `localNodeNumber`
    INTEGER(I4B), INTENT(IN) :: ubound
    !! upper bound of `localNodeNumber`
    INTEGER(I4B), INTENT(IN) :: localNodeNumber(lbound:ubound)
    !! map from global node number to row number
  END SUBROUTINE obj_SetSparsity1
END INTERFACE

!----------------------------------------------------------------------------
!                                                SetSparsity@MeshDataMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Set the sparsity pattern of a matrix
!
! Adds the sparsity pattern of the mesh to `mat`.
! For every node `i` of the mesh, it adds an entry in row `i` for each
! node connected to `i` and for `i` itself.
! Row and column numbers are global node numbers.
!
! The method initiates the node to nodes data if needed.
! After all calls, call `SetSparsity(mat)` of the matrix to finish the
! pattern.
!
! See also: [[obj_SetSparsity1]]

INTERFACE
  MODULE SUBROUTINE obj_SetSparsity2(obj, mat)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    TYPE(CSRMatrix_), INTENT(INOUT) :: mat
    !! sparse matrix
  END SUBROUTINE obj_SetSparsity2
END INTERFACE

!----------------------------------------------------------------------------
!                                                      SetSparsity@SetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Set the sparsity pattern between two meshes
!
! Adds the coupling between `obj` and `colMesh` to the block
! (`ivar`, `jvar`) of `mat`.
! The rows are the nodes of `obj`.
! The columns are the nodes of `colMesh`.
!
! For every node `i` of `obj`, the method takes each node `j` connected to
! `i`, including `i` itself.
! It maps `j` to the node `nodeToNode(j)` of `colMesh`.
! If this node exists in `colMesh`, it adds the node to row `i`.
!
! The method initiates the node to nodes data of `obj` if needed.
!
! See also: [[obj_SetSparsity4]]

INTERFACE
  MODULE SUBROUTINE obj_SetSparsity3(obj, colMesh, nodeToNode, mat, &
                                     ivar, jvar)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    CLASS(AbstractMesh_), INTENT(INOUT) :: colMesh
    !! mesh of the columns
    INTEGER(I4B), INTENT(IN) :: nodeToNode(:)
    !! map from a node of `obj` to a node of `colMesh`.
    !! Its size is `GetMaxNodeNumber()`.
    TYPE(CSRMatrix_), INTENT(INOUT) :: mat
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the columns
  END SUBROUTINE obj_SetSparsity3
END INTERFACE

!----------------------------------------------------------------------------
!                                                      SetSparsity@SetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Set the sparsity pattern between two meshes with number maps
!
! Works like [[obj_SetSparsity3]], but it renumbers the rows and the
! columns.
! It maps each row with `rowGlobalToLocalNodeNum`.
! It maps each column with `colGlobalToLocalNodeNum`.
!
! See also: [[obj_SetSparsity3]]

INTERFACE
  MODULE SUBROUTINE obj_SetSparsity4(obj, colMesh, nodeToNode, mat, &
                                     rowGlobalToLocalNodeNum, rowLBOUND, &
                                     rowUBOUND, colGlobalToLocalNodeNum, &
                                     colLBOUND, colUBOUND, ivar, jvar)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    CLASS(AbstractMesh_), INTENT(INOUT) :: colMesh
    !! mesh of the columns
    INTEGER(I4B), INTENT(IN) :: nodeToNode(:)
    !! map from a node of `obj` to a node of `colMesh`
    TYPE(CSRMatrix_), INTENT(INOUT) :: mat
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: rowLBOUND
    !! lower bound of `rowGlobalToLocalNodeNum`
    INTEGER(I4B), INTENT(IN) :: rowUBOUND
    !! upper bound of `rowGlobalToLocalNodeNum`
    INTEGER(I4B), INTENT(IN) :: rowGlobalToLocalNodeNum( &
                                rowLBOUND:rowUBOUND)
    !! map from global node to row number
    INTEGER(I4B), INTENT(IN) :: colLBOUND
    !! lower bound of `colGlobalToLocalNodeNum`
    INTEGER(I4B), INTENT(IN) :: colUBOUND
    !! upper bound of `colGlobalToLocalNodeNum`
    INTEGER(I4B), INTENT(IN) :: colGlobalToLocalNodeNum( &
                                colLBOUND:colUBOUND)
    !! map from global node to column number
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the columns
  END SUBROUTINE obj_SetSparsity4
END INTERFACE

!----------------------------------------------------------------------------
!                                                     SetMaterial@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Set the number of media of an element
!
! Sets the number of media to `n` in one element.
!
! The element keeps the material ids of its first `MIN(n, old number)`
! media. New media get the material id 0. If `n` is smaller than the old
! number, the routine drops the last media.
!
! Changes:
!   - 2026-10-23: Sets the number of media to n. Before, it added n media.
!
! See also: [[obj_SetTotalMedium2]], [[obj_SetMaterial3]]

INTERFACE
  MODULE SUBROUTINE obj_SetTotalMedium1(obj, n, globalElement, islocal)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: n
    !! number of media
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
  END SUBROUTINE obj_SetTotalMedium1
END INTERFACE

!----------------------------------------------------------------------------
!                                                     SetMaterial@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Set the number of media of all elements
!
! Sets the number of media to `n` in every active element of the mesh.
!
! Each element keeps the material ids of its first `MIN(n, old number)`
! media. New media get the material id 0. If `n` is smaller than the old
! number, the routine drops the last media.
!
! Changes:
!   - 2026-10-23: Sets the number of media to n. Before, it added n media.
!
! See also: [[obj_SetTotalMedium1]], [[obj_SetMaterial2]]

INTERFACE
  MODULE SUBROUTINE obj_SetTotalMedium2(obj, n)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: n
    !! number of media
  END SUBROUTINE obj_SetTotalMedium2
END INTERFACE

!----------------------------------------------------------------------------
!                                                     SetMaterial@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-09
! summary: Set the material of a medium in an entity
!
! Sets the material id of the medium `medium` to `material`.
! It changes the active elements whose mesh id equals `entityNum`.
! It leaves all other elements unchanged.
!
! @note
! The medium must exist in these elements. Call [[obj_SetTotalMedium2]]
! first if needed.
! @endnote
!
! See also: [[obj_SetMaterial2]], [[obj_SetMaterial3]],
!   [[obj_SetTotalMedium2]], [[obj_GetMaterial1]],
!   [[obj_GetTotalMaterial1]]

INTERFACE
  MODULE SUBROUTINE obj_SetMaterial1(obj, entityNum, medium, material)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: entityNum
    !! entity number (mesh id) of the elements
    INTEGER(I4B), INTENT(IN) :: medium
    !! medium number, for example soil or water
    INTEGER(I4B), INTENT(IN) :: material
    !! material id of the medium
  END SUBROUTINE obj_SetMaterial1
END INTERFACE

!----------------------------------------------------------------------------
!                                                     SetMaterial@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Set the material of a medium in all elements
!
! Sets the material id of the medium `medium` to `material` in every
! active element of the mesh.
!
! @note
! The medium must exist in the elements. Call [[obj_SetTotalMedium2]]
! first if needed.
! @endnote
!
! See also: [[obj_SetMaterial1]], [[obj_SetMaterial3]]

INTERFACE
  MODULE SUBROUTINE obj_SetMaterial2(obj, medium, material)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: medium
    !! medium number
    INTEGER(I4B), INTENT(IN) :: material
    !! material id
  END SUBROUTINE obj_SetMaterial2
END INTERFACE

!----------------------------------------------------------------------------
!                                                     SetMaterial@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-09
! summary: Set the material of a medium in an element
!
! Sets the material id of the medium `medium` in the element
! `globalElement` to `material`.
!
! @note
! The medium must exist in the element. Call [[obj_SetTotalMedium1]]
! first if needed.
! @endnote
!
! See also: [[obj_SetMaterial1]], [[obj_SetMaterial2]]

INTERFACE
  MODULE SUBROUTINE obj_SetMaterial3(obj, medium, material, globalElement, &
                                     islocal)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: medium
    !! medium number
    INTEGER(I4B), INTENT(IN) :: material
    !! material id
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! if true, `globalElement` is a local element number
  END SUBROUTINE obj_SetMaterial3
END INTERFACE

!----------------------------------------------------------------------------
!                                            SetFacetElementType@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Set the element type of an element
!
! Sets the type of the element `globalElement` to `facetElementType`.
! The type is `INTERNAL_ELEMENT`, `BOUNDARY_ELEMENT` or
! `DOMAIN_BOUNDARY_ELEMENT`.
!
! After `Initiate`, every boundary element has the type
! `DOMAIN_BOUNDARY_ELEMENT`.
! Use [[obj_isBoundaryElement]] and [[obj_isDomainBoundaryElement]] to
! read the type.
!
! @note
! The method does not use `iface`. It stays for compatibility.
! @endnote
!
! See also: [[obj_isBoundaryElement]], [[obj_isDomainBoundaryElement]]

INTERFACE
  MODULE SUBROUTINE obj_SetFacetElementType(obj, globalElement, &
                                            iface, facetElementType, islocal)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    INTEGER(I4B), INTENT(IN) :: iface
    !! local facet number; not used
    INTEGER(I4B), INTENT(IN) :: facetElementType
    !! element type: `INTERNAL_ELEMENT`, `BOUNDARY_ELEMENT` or
    !! `DOMAIN_BOUNDARY_ELEMENT`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
  END SUBROUTINE obj_SetFacetElementType
END INTERFACE

!----------------------------------------------------------------------------
!                                                   SetQuality@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Compute quality measures of the elements
!
! Computes quality measures of the elements, such as angles, edge ratio
! and aspect ratio. Each measure is a member of `QualityMeasure` in
! `BaseType`. The values come from `ElementQuality` in easifemBase, which
! uses only the vertices of an element.
!
! The routine stores the values in the mesh. It returns the largest and the
! smallest value of each measure over the active elements. If the mesh has
! no active elements, both are 0.
!
! @note
! A measure that `ElementQuality` does not support for an element shape is
! 0, for example `RadiusRatio` of a quadrangle. A line of positive length
! has the value 1 for all measures.
! @endnote
!
! @warning
! `ScaledJacobian` is not available for triangles. In debug mode the
! routine raises an error. It also raises an error if `max_measures` or
! `min_measures` is smaller than `measures`.
! @endwarning
!
! Changes:
!   - 2026-12-23: The routine is implemented. The arguments `nodeCoord` and
!     `local_nptrs` are removed, because the mesh has the coordinates.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/SetQuality_test_1.F90)
!   quadrangles
! - [test 2](|classes|AbstractMesh/examples/SetQuality_test_2.F90)
!   triangles, tetrahedra and prisms
!
! See also: [[AbstractDomain_:SetQuality]]

INTERFACE
  MODULE SUBROUTINE obj_SetQuality(obj, measures, max_measures, &
                                   min_measures)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: measures(:)
    !! quality measures to compute, members of `QualityMeasure`
    REAL(DFP), INTENT(OUT) :: max_measures(:)
    !! largest value of each measure
    REAL(DFP), INTENT(OUT) :: min_measures(:)
    !! smallest value of each measure
  END SUBROUTINE obj_SetQuality
END INTERFACE

!----------------------------------------------------------------------------
!                                                       SetParam@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-21
! summary: Set the parameters of the mesh
!
! Sets the components of the mesh that you pass.
! Each present argument sets the component of the same name.
! Absent arguments leave their components unchanged.
!
! @warning
! The method writes the values without any check.
! Wrong values leave the mesh in an inconsistent state.
! @endwarning
!
! Changes:
!   - 2026-12-20: The routine sets `xidim`, `x`, `y` and `z`. Before, it
!     ignored them. The argument `elemType` is removed, because a mesh can
!     have several element types.
!
! Examples
!
! - [test 1](|classes|FEMesh/examples/GetParam_test_1.F90)
!
! See also: [[obj_GetParam]]

INTERFACE
  MODULE SUBROUTINE obj_SetParam(obj, isInitiated, &
                                 isNodeToElementsInitiated, &
                                 isNodeToNodesInitiated, &
                                 isExtraNodeToNodesInitiated, &
                                 isElementToElementsInitiated, &
                                 isBoundaryDataInitiated, &
                                 isFacetDataInitiated, uid, xidim, &
                                 nsd, maxNptrs, minNptrs, maxElemNum, &
                                 minElemNum, tNodes, tElements, minX, minY, &
                                 minZ, maxX, maxY, maxZ, x, y, z, &
                                 tElements_topology_wise, tElemTopologies, &
                                 elemTopologies)

    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isInitiated, &
                                          isNodeToElementsInitiated, &
                                          isNodeToNodesInitiated, &
                                          isExtraNodeToNodesInitiated, &
                                          isElementToElementsInitiated, &
                                          isBoundaryDataInitiated, &
                                          isFacetDataInitiated
    !! status flags of the mesh
    INTEGER(I4B), INTENT(IN), OPTIONAL :: uid, xidim, nsd, &
                                          maxNptrs, minNptrs, maxElemNum, &
                                          minElemNum, tNodes, tElements, &
                                          tElements_topology_wise(8), &
                                          tElemTopologies, elemTopologies(8)
    !! integer parameters of the mesh
    REAL(DFP), INTENT(IN), OPTIONAL :: minX, minY, minZ, maxX, maxY, maxZ, &
                                       x, y, z
    !! bounding box and centroid of the mesh
  END SUBROUTINE obj_SetParam
END INTERFACE

!----------------------------------------------------------------------------
!                                          SetBoundaryFacetParam@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-14
! summary: Set the parameters of a facet element
!
! Sets the element type of the facet element `facetElement`.
! If `elementType` is absent, nothing changes.
!
! Initiate the facet data of the mesh before you call this method.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/SetFacetParam_test_1.F90)
!
! See also: [[obj_GetFacetParam]]

INTERFACE
  MODULE SUBROUTINE obj_SetFacetParam(obj, facetElement, elementType)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    INTEGER(I4B), INTENT(IN) :: facetElement
    !! facet element number, between 1 and the number of facet elements
    INTEGER(I4B), INTENT(IN), OPTIONAL :: elementType
    !! facet element type, for example `BOUNDARY_ELEMENT`
  END SUBROUTINE obj_SetFacetParam
END INTERFACE

!----------------------------------------------------------------------------
!                                      GetVtkUnstructuredGridData@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-26
! summary: VTK unstructured grid data from the nodes and elements of a
!   mesh
!
! Returns the data of a VTK unstructured grid of the mesh.
! [[VtkHDF5File_:WriteUnstructuredGrid]] can write this data.
!
! - The points are all the nodes of the mesh in local node order.
! - `points` has three rows. The missing components are zero: z in 2D,
!   and y and z in 1D.
! - The cells are the active elements in local element order.
!   The routine ignores inactive elements.
! - The mesh may hold several element types.
! - Each cell gets its VTK cell type and VTK node order from
!   `GetVTKElementType_` of `easifemBase`.
! - The point ids in `connectivity` are zero based local node numbers.
!
! The method reallocates all four arguments to their exact sizes.
!
! @note
! In debug builds, an element type without a VTK cell type raises an
! error.
! @endnote
!
! Formula:
!
! The point ids of cell \(i\) are
!
! $$ \text{connectivity}(\text{offsets}(i)+1:\text{offsets}(i+1)) $$
!
! See also: [[obj_GetNodeCoord2]], [[obj_GetConnectivity1_]]

INTERFACE
  MODULE SUBROUTINE obj_GetVtkUnstructuredGridData(obj, points, &
                                                   connectivity, offsets, &
                                                   types)
    CLASS(AbstractMesh_), INTENT(INOUT) :: obj
    !! mesh object
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: points(:, :)
    !! coordinates of the points, shape `(3, nPoints)`.
    !! `nPoints` is the total number of nodes of the mesh.
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: connectivity(:)
    !! zero based point ids of the cells.
    !! Its size is `offsets(nCells + 1)`.
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: offsets(:)
    !! offsets of the cells in `connectivity`.
    !! Its size is `nCells + 1` and `offsets(1)` is 0.
    INTEGER(INT8), ALLOCATABLE, INTENT(INOUT) :: types(:)
    !! VTK cell types.
    !! Its size is `nCells`, the number of active elements.
  END SUBROUTINE obj_GetVtkUnstructuredGridData
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE AbstractMesh_Class

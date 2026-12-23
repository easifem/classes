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

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-18
! summary: Abstract domain class
!
! This module defines `AbstractDomain_`, the abstract class for domains,
! and `AbstractDomainPointer_`.

MODULE AbstractDomain_Class
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: CSRSparsity_
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: BoundingBox_
USE ElemData_Class, ONLY: ElemData_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP, I4B, LGT
USE HDF5File_Class, ONLY: HDF5File_
USE String_Class, ONLY: String
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

PRIVATE

PUBLIC :: AbstractDomain_
PUBLIC :: AbstractDomainPointer_
PUBLIC :: AbstractDomainDeallocate
PUBLIC :: AbstractDomainSetSparsity
PUBLIC :: AbstractDomainInitiate
PUBLIC :: AbstractDomainImport
PUBLIC :: AbstractDomainDisplay
PUBLIC :: AbstractDomainDisplayDomainInfo

!----------------------------------------------------------------------------
!                                                            AbstractDomain_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-31
! summary: Abstract class for domains
!
! A domain is a collection of meshes. `AbstractDomain_` holds the meta data
! of the domain. It reads them from a HDF5 mesh file.
!
! The child class `FEDomain_` holds the meshes of the domain. It has
! one mesh for each dimension up to `nsd`: points, curves, surfaces and
! volumes.
!
! - The domain does not store node coordinates. Each mesh has the
!   coordinates and the numbers of its own nodes, and its own search tree.
! - `tEntities(0:3)` is the number of entities of each dimension.
! - The number of elements is not stored. Read it from the meshes with
!   `GetTotalElements` or `GetParam(tElements=...)`.
! - Most methods take `dim` to select a mesh. The default is `nsd`.
! - A local node number is a number of the selected mesh. A node has the
!   same global number in all meshes.
! - Some nodes of the file can be in no element of dimension `nsd`. You get
!   them only from the mesh that has them, with `dim`.
!
! Changes:
!   - 2026-12-20: The domain has no `nodeCoord` and no kdtree anymore. The
!     methods `GetNodeCoordPointer`, `InitiateKdtree` and `DeallocateKdtree`
!     do not exist anymore. The other node methods call the meshes.
!
! See also: [[obj_Initiate]], [[obj_Import]]

TYPE, ABSTRACT :: AbstractDomain_
  PRIVATE
  LOGICAL(LGT) :: showTime = .FALSE.
  !! set to true if you want to show time taken by various routines.
  LOGICAL(LGT) :: isInit = .FALSE.
  !! true after `Initiate` has run on the domain
  TYPE(String) :: engine
  !! Engine used for generating the meshes
  INTEGER(I4B) :: majorVersion = 0
  !! Major version
  INTEGER(I4B) :: minorVersion = 0
  !! Minor version
  REAL(DFP) :: version = 0.0_DFP
  !! Version  MajorVersion.MinorVersion
  INTEGER(I4B) :: nsd = 0_I4B
  !! number of spatial dimension
  INTEGER(I4B) :: maxNptrs = 0
  !! Largest node number in the domain
  INTEGER(I4B) :: minNptrs = 0
  !! Smallest node number in the domain
  INTEGER(I4B) :: tNodes = 0
  !! Total number of nodes in the mesh file
  LOGICAL(LGT) :: isNodeNumberSparse = .FALSE.
  !! True if node numbers are not continuous
  INTEGER(I4B) :: maxElemNum = 0
  !! Largest element number in the domain
  INTEGER(I4B) :: minElemNum = 0
  !! Smallest element number in the domain
  LOGICAL(LGT) :: isElemNumberSparse = .FALSE.
  !! True if element numbers are sparse
  INTEGER(I4B) :: tEntitiesForNodes = 0
  !! Total number of entities required for reading nodes
  INTEGER(I4B) :: tEntitiesForElements = 0
  !! Total number of entities required for reading elements
  INTEGER(I4B) :: tEntities(0:3) = [0, 0, 0, 0]
  !! Total number of entities inside the domain.
  !! `tEntities(0)` is the number of point entities.
  !! `tEntities(1)` is the number of line entities.
  !! `tEntities(2)` is the number of surface entities.
  !! `tEntities(3)` is the number of volume entities.

CONTAINS
  ! @ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Initiate the domain from a HDF5 mesh file
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Deallocate the data of the domain

  ! @IOMethods
  PROCEDURE, PUBLIC, PASS(obj) :: IMPORT => obj_Import
  !! Import the meta data of the domain
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: ImportFromToml1 => &
    obj_ImportFromToml1
  !! Import the domain from a toml table
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: ImportFromToml2 => &
    obj_ImportFromToml2
  !! Import the domain from a toml file
  GENERIC, PUBLIC :: ImportFromToml => ImportFromToml1, &
    ImportFromToml2
  !! Import the domain from a toml file or table
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the content of the domain
  PROCEDURE, PUBLIC, PASS(obj) :: DisplayDomainInfo => &
    obj_DisplayDomainInfo
  !! Display the meta data of the domain

  ! @GetMethods
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: IsInitiated => &
    obj_IsInitiated
  !! Returns true if `Initiate` has run on the domain
  PROCEDURE(obj_GetMeshPointer), DEFERRED, PUBLIC, PASS(obj) :: GetMeshPointer
  !! Get a pointer to a mesh of the domain
  PROCEDURE, PUBLIC, PASS(obj) :: IsNodePresent => obj_IsNodePresent
  !! Returns true if a node is present in the domain
  PROCEDURE, PUBLIC, PASS(obj) :: IsElementPresent => obj_IsElementPresent
  !! Returns true if an element is present
  PROCEDURE, PUBLIC, PASS(obj) :: GetConnectivity => obj_GetConnectivity
  !! Get the vertex connectivity of an element
  PROCEDURE, PUBLIC, PASS(obj) :: GetNNE => obj_GetNNE
  !! Get the number of nodes in an element
  PROCEDURE, PRIVATE, PASS(obj) :: &
    GetNodeToElements1 => obj_GetNodeToElements1
  !! Get the elements around a node
  PROCEDURE, PRIVATE, PASS(obj) :: &
    GetNodeToElements2 => obj_GetNodeToElements2
  !! Get the elements around a list of nodes
  GENERIC, PUBLIC :: GetNodeToElements => &
    GetNodeToElements1, GetNodeToElements2
  !! Get the elements around nodes

  PROCEDURE, PRIVATE, PASS(obj) :: &
    GetNodeToElements1_ => obj_GetNodeToElements1_
  !! Get the elements around a node without allocation
  PROCEDURE, PRIVATE, PASS(obj) :: &
    GetNodeToElements2_ => obj_GetNodeToElements2_
  !! Get the elements around nodes without allocation
  GENERIC, PUBLIC :: GetNodeToElements_ => &
    GetNodeToElements1_, &
    GetNodeToElements2_
  !! Get the elements around nodes without allocation
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalNodes => obj_GetTotalNodes
  !! Get the total number of nodes
  PROCEDURE, PRIVATE, PASS(obj) :: obj_tNodes1
  !! Number of nodes of a mesh
  PROCEDURE, PRIVATE, PASS(obj) :: obj_tNodes2
  !! Number of nodes of the domain
  GENERIC, PUBLIC :: OPERATOR(.tNodes.) => &
    obj_tNodes1, obj_tNodes2
  !! Get the number of nodes
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalElements => obj_GetTotalElements
  !! Get the total number of elements
  PROCEDURE, PRIVATE, PASS(obj) :: obj_tElements1
  !! Number of elements of the nsd mesh
  PROCEDURE, PRIVATE, PASS(obj) :: obj_tElements2
  !! Number of elements of a mesh
  PROCEDURE, PRIVATE, PASS(obj) :: obj_tElements3
  !! Number of elements of an entity
  GENERIC, PUBLIC :: OPERATOR(.tElements.) => obj_tElements1, &
    obj_tElements2, obj_tElements3
  !! Get the number of elements
  PROCEDURE, PRIVATE, PASS(obj) :: &
    GetLocalNodeNumber1 => obj_GetLocalNodeNumber1
  !! Get the local number of a global node
  PROCEDURE, PRIVATE, PASS(obj) :: &
    GetLocalNodeNumber2 => obj_GetLocalNodeNumber2
  !! Get the local numbers of global nodes
  GENERIC, PUBLIC :: GetLocalNodeNumber => GetLocalNodeNumber1, &
    GetLocalNodeNumber2
  !! Get local node numbers
  PROCEDURE, PRIVATE, PASS(obj) :: &
    GetLocalElemNumber1 => obj_GetLocalElemNumber1
  !! Get the local numbers of global elements
  PROCEDURE, PRIVATE, PASS(obj) :: &
    GetLocalElemNumber2 => obj_GetLocalElemNumber2
  !! Get the local number of a global element
  GENERIC, PUBLIC :: GetLocalElemNumber => GetLocalElemNumber1, &
    GetLocalElemNumber2
  !! Get local element numbers
  PROCEDURE, PUBLIC, PASS(obj) :: GetElemDataPointer => &
    obj_GetElemDataPointer
  !! Get a pointer to the element data
  PROCEDURE, PUBLIC, PASS(obj) :: GetElemData => obj_GetElemData
  !! Get a copy of the element data
  PROCEDURE, PRIVATE, PASS(obj) :: &
    GetGlobalNodeNumber1 => obj_GetGlobalNodeNumber1
  !! Get the global number of a local node
  PROCEDURE, PRIVATE, PASS(obj) :: &
    GetGlobalNodeNumber2 => obj_GetGlobalNodeNumber2
  !! Get the global numbers of local nodes
  GENERIC, PUBLIC :: GetGlobalNodeNumber => &
    GetGlobalNodeNumber1, &
    GetGlobalNodeNumber2
  !! Get global node numbers
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalEntities => obj_GetTotalEntities
  !! Get the number of entities of a dimension
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalEntitiesList => &
    obj_GetTotalEntitiesList
  !! Get the number of entities of an element
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalMesh => obj_GetTotalEntities
  !! Same as GetTotalEntities; a later version will remove it
  PROCEDURE, PUBLIC, PASS(obj) :: GetDimEntityNum => obj_GetDimEntityNum
  !! Get the dimension and entity of an element
  PROCEDURE, PRIVATE, PASS(obj) :: GetNodeCoord1 => obj_GetNodeCoord1
  !! Get node coordinates
  PROCEDURE, PRIVATE, PASS(obj) :: GetNodeCoord2 => obj_GetNodeCoord2
  !! Get the coordinates of a list of nodes
  PROCEDURE, PRIVATE, PASS(obj) :: GetNodeCoord3 => obj_GetNodeCoord3
  !! Get the coordinates of a node
  PROCEDURE, PRIVATE, PASS(obj) :: GetNodeCoord4 => obj_GetNodeCoord4
  !! Get the coordinates of nodes without allocation
  GENERIC, PUBLIC :: GetNodeCoord => GetNodeCoord1, GetNodeCoord2, &
    GetNodeCoord3, GetNodeCoord4
  !! Get node coordinates
  PROCEDURE, PUBLIC, PASS(obj) :: GetNearestNode1 => obj_GetNearestNode1
  !! Get the node nearest to a point
  PROCEDURE, PUBLIC, PASS(obj) :: GetNearestNode2 => obj_GetNearestNode2
  !! Get the nn nodes nearest to a point
  GENERIC, PUBLIC :: GetNearestNode => GetNearestNode1, GetNearestNode2
  !! Get the nearest nodes to a point
  PROCEDURE, PUBLIC, PASS(obj) :: GetNptrs => obj_GetNptrs
  !! Get the global node numbers of a mesh
  PROCEDURE, PUBLIC, PASS(obj) :: GetNptrs_ => obj_GetNptrs_
  !! Get the global node numbers of a mesh
  PROCEDURE, PUBLIC, PASS(obj) :: GetInternalNptrs => &
    obj_GetInternalNptrs
  !! Get the internal nodes of a mesh
  PROCEDURE, PUBLIC, PASS(obj) :: GetNptrsInBox => obj_GetNptrsInBox
  !! Get the nodes of the domain in a box
  PROCEDURE, PUBLIC, PASS(obj) :: GetNptrsInBox_ => obj_GetNptrsInBox_
  !! Get the nodes in a box without allocation
  PROCEDURE, PUBLIC, PASS(obj) :: GetBoundingBox => obj_GetBoundingBox
  !! Get the bounding box
  PROCEDURE, PUBLIC, PASS(obj) :: GetNSD => obj_GetNSD
  !! Get the number of spatial dimensions
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalMaterial => obj_GetTotalMaterial
  !! Get the number of media of an element
  PROCEDURE, PUBLIC, PASS(obj) :: GetMaxNodeNumber => obj_GetMaxNodeNumber
  !! Get the maximum node number
  PROCEDURE, PUBLIC, PASS(obj) :: GetMinNodeNumber => obj_GetMinNodeNumber
  !! Get the minimum node number
  PROCEDURE, PUBLIC, PASS(obj) :: GetMaxElemNumber => obj_GetMaxElemNumber
  !! Get the maximum element number
  PROCEDURE, PUBLIC, PASS(obj) :: GetMinElemNumber => obj_GetMinElemNumber
  !! Get the minimum element number
  PROCEDURE, PUBLIC, PASS(obj) :: GetParam => obj_GetParam
  !! Get the parameters of the domain
  PROCEDURE, PUBLIC, PASS(obj) :: GetGlobalEdgeNumber => &
    obj_GetGlobalEdgeNumber
  !! Get the global edge number of a local edge
  PROCEDURE, PUBLIC, PASS(obj) :: GetGlobalFaceNumber => &
    obj_GetGlobalFaceNumber
  !! Get the global face number of a local face
  PROCEDURE, PRIVATE, PASS(obj) :: GetConnectivity1_ => obj_GetConnectivity1_
  !! Get the connectivity of an element
  PROCEDURE, PRIVATE, PASS(obj) :: GetConnectivity2_ => obj_GetConnectivity2_
  !! Get all connectivities of an element
  GENERIC, PUBLIC :: GetConnectivity_ => GetConnectivity1_, &
    GetConnectivity2_
  !! Get the connectivity without allocation
  PROCEDURE, PRIVATE, PASS(obj) :: &
    GetTotalVertexNodes1 => obj_GetTotalVertexNodes1
  !! Get the number of vertex nodes
  PROCEDURE, PRIVATE, PASS(obj) :: &
    GetTotalVertexNodes2 => obj_GetTotalVertexNodes2
  !! Get the number of vertex nodes of a list of elements
  GENERIC, PUBLIC :: GetTotalVertexNodes => GetTotalVertexNodes1, &
    GetTotalVertexNodes2
  !! Get the number of vertex nodes
  PROCEDURE, PUBLIC, PASS(obj) :: GetOrientation => obj_GetOrientation
  !! Get the orientation flags of an element
  PROCEDURE, PUBLIC, PASS(obj) :: GetElemTopologyIndx => &
    obj_GetElemTopologyIndx
  !! Get the topology index of an element
  PROCEDURE, PUBLIC, PASS(obj) :: IsElementActive => &
    obj_isElementActive
  !! Returns true if an element is active

  ! @SetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: SetShowTime => obj_SetShowTime
  !! Set the `showTime` option
  PROCEDURE, PRIVATE, PASS(obj) :: SetSparsity1 => obj_SetSparsity1
  !! Set the sparsity pattern of a matrix
  PROCEDURE, PRIVATE, NOPASS :: SetSparsity2 => obj_SetSparsity2
  !! Set the sparsity pattern for several domains
  GENERIC, PUBLIC :: SetSparsity => SetSparsity1, SetSparsity2
  !! Set the sparsity pattern of a matrix
  PROCEDURE, PUBLIC, PASS(obj) :: SetTotalMedium => obj_SetTotalMedium
  !! Set the number of media in the elements of a mesh
  PROCEDURE, PUBLIC, PASS(obj) :: SetMaterial => obj_SetMaterial
  !! Set the material of a medium in an entity
  PROCEDURE, PUBLIC, PASS(obj) :: SetNodeCoord => obj_SetNodeCoord
  !! Set the node coordinates of the domain
  PROCEDURE, PUBLIC, PASS(obj) :: SetQuality => obj_SetQuality
  !! Compute quality measures of the elements of a mesh

  ! @MeshDataMethods
  PROCEDURE, PUBLIC, PASS(obj) :: InitiateNodeToElements => &
    obj_InitiateNodeToElements
  !! Initiate the node to elements data of the meshes
  PROCEDURE, PUBLIC, PASS(obj) :: InitiateNodeToNodes => &
    obj_InitiateNodeToNodes
  !! Initiate the node to nodes data of the meshes
  PROCEDURE, PUBLIC, PASS(obj) :: InitiateElementToElements => &
    obj_InitiateElementToElements
  !! Initiate the element to elements data of the meshes
  PROCEDURE, PUBLIC, PASS(obj) :: InitiateFacetElements => &
    obj_InitiateFacetElements
  !! Initiate the facet elements of the meshes
  PROCEDURE, PUBLIC, PASS(obj) :: InitiateExtraNodeToNodes => &
    obj_InitiateExtraNodeToNodes
  !! Initiate the extra node to nodes data of the meshes

END TYPE AbstractDomain_

!----------------------------------------------------------------------------
!                                                      AbstractDomainPointer
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-31
! summary: Pointer to a domain
!
! `AbstractDomainPointer_` wraps a pointer to an `AbstractDomain_`.
! Use it to build arrays of domain pointers.
!
! See also: [[obj_SetSparsity2]]

TYPE :: AbstractDomainPointer_
  CLASS(AbstractDomain_), POINTER :: ptr => NULL()
  !! pointer to the domain
END TYPE AbstractDomainPointer_

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-28
! summary: Initiate the domain from a HDF5 mesh file
!
! Initiates the domain from a HDF5 mesh file.
!
! 1. It deallocates `obj`.
! 2. It imports the domain from the file.
!
! Step 2 calls `Import`. In `FEDomain_` it reads the meta data and makes one
! mesh for each dimension up to `nsd`. The mesh of a dimension holds the
! elements of all entities of that dimension.
!
! @note
! Open `hdf5` with read access before the call.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/Initiate_test_1.F90)
! - [test 2](|classes|AbstractDomain/examples/Initiate_test_2.F90)
!
! See also: [[obj_Import]], [[obj_Deallocate]]

INTERFACE AbstractDomainInitiate
  MODULE SUBROUTINE obj_Initiate(obj, hdf5, group)
    CLASS(AbstractDomain_), INTENT(INOUT) :: obj
    !! domain object
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! mesh file, open with read access
    CHARACTER(*), INTENT(IN) :: group
    !! group in the mesh file
  END SUBROUTINE obj_Initiate
END INTERFACE AbstractDomainInitiate

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-28
! summary: Deallocate the data of the domain
!
! Resets the domain to the empty state.
!
! It sets the meta data to zero.
! It keeps the value of `showTime`.
!
! After the call, `IsInitiated` returns false.
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/Deallocate_test_1.F90)
!
! See also: [[obj_Initiate]]

INTERFACE AbstractDomainDeallocate
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(AbstractDomain_), INTENT(INOUT) :: obj
    !! domain object
  END SUBROUTINE obj_Deallocate
END INTERFACE AbstractDomainDeallocate

!----------------------------------------------------------------------------
!                                                           Import@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-28
! summary: Import the meta data of the domain
!
! Reads the meta data of the domain from the mesh file.
!
! The meta data are the engine, the version and `nsd`.
! They also include the range of node and element numbers.
! The last item is the number of entities of each dimension.
! After the call, the domain counts as initiated.
!
! `FEDomain_` also reads the meshes.
!
! @note
! `obj` must not be in the initiated state. The file `hdf5` must be open
! with read access. Debug builds check both conditions.
! @endnote
!
! The routine does not read the node coordinates. The meshes read them.
!
! Changes:
!   - 2026-12-20: The routine does not read the node coordinates anymore.
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/Import_test_1.F90)
!
! See also: [[obj_Initiate]], [[FEDomain_:Import]]

INTERFACE AbstractDomainImport
  MODULE SUBROUTINE obj_Import(obj, hdf5, group)
    CLASS(AbstractDomain_), INTENT(INOUT) :: obj
    !! domain object
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! mesh file, open with read access
    CHARACTER(*), INTENT(IN) :: group
    !! group in the mesh file
  END SUBROUTINE obj_Import
END INTERFACE AbstractDomainImport

!----------------------------------------------------------------------------
!                                                   ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-28
! summary: Import the domain from a toml table
!
! Imports the domain from a toml table.
!
! The table has these keys:
!
! - `filename` is the HDF5 mesh file. It must have the extension `h5`.
!   The default is `mesh.h5`.
! - `group` is the group in the mesh file. The default is the root group.
! - `totalMedium` is the number of media of the elements. The default
!   is 1.
!
! The routine does these steps:
!
! 1. It opens the mesh file with read access.
! 2. It deallocates the domain and imports it with `Import`.
! 3. It closes the mesh file.
! 4. It calls `SetTotalMedium` with `totalMedium` for each dimension from
!    1 to `nsd`.
!
! @note
! The check of the file extension runs only in debug builds.
! @endnote
!
! Changes:
!   - 2026-12-20: The routine can run again on an initiated domain.
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/ImportFromToml_test_1.F90)
!
! See also: [[obj_ImportFromToml2]], [[obj_Import]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table)
    CLASS(AbstractDomain_), INTENT(INOUT) :: obj
    !! domain object
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table of the domain
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                   ImportFromToml1@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-20
! summary: Import the domain from a toml file
!
! Imports the domain from a table of a toml file.
!
! Give the toml file with `afile` or with `filename`. The table is the one
! named `tomlName`. The routine reads its keys as described in
! [[obj_ImportFromToml1]].
!
! @note
! The check that the table exists runs only in debug builds.
! @endnote
!
! Changes:
!   - 2026-12-20: The routine uses `printToml`.
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/ImportFromToml_test_1.F90)
!
! See also: [[obj_ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2(obj, tomlName, afile, filename, &
                                        printToml)
    CLASS(AbstractDomain_), INTENT(INOUT) :: obj
    !! domain object
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the table in the toml file
    TYPE(TxtFile_), INTENT(INOUT), OPTIONAL :: afile
    !! toml file; use it or `filename`
    CHARACTER(*), INTENT(IN), OPTIONAL :: filename
    !! name of the toml file; use it or `afile`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: printToml
    !! if true, prints the table; default is false
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-20
! summary: Display the content of the domain
!
! Displays the content of the domain.
!
! It prints `msg` and then reports whether `Initiate` has run on the
! domain. If not, it prints nothing else.
!
! Otherwise it prints the meta data and the number of elements of each
! dimension.
!
! `FEDomain_` also displays the information of each mesh.
!
! Changes:
!   - 2026-12-20: The routine prints `msg`.
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/Display_test_1.F90)
!
! See also: [[obj_DisplayDomainInfo]]

INTERFACE AbstractDomainDisplay
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(AbstractDomain_), INTENT(INOUT) :: obj
    !! domain object
    CHARACTER(*), INTENT(IN) :: msg
    !! message to print first
    INTEGER(I4B), INTENT(IN), OPTIONAL :: unitno
    !! unit number of the output; default is stdout
  END SUBROUTINE obj_Display
END INTERFACE AbstractDomainDisplay

!----------------------------------------------------------------------------
!                                               DisplayDomainInfo@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-15
! summary: Display the meta data of the domain
!
! Displays the meta data of the domain.
!
! It prints `msg` and then reports whether `Initiate` has run on the
! domain. If not, it prints nothing else.
!
! Otherwise it prints the engine, version, `nsd`, and the node and element
! number ranges. It also prints the number of elements and the number of
! entities of each dimension.
!
! Changes:
!   - 2026-12-20: The routine prints `msg`.
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/Display_test_1.F90)
!
! See also: [[obj_Display]]

INTERFACE AbstractDomainDisplayDomainInfo
  MODULE SUBROUTINE obj_DisplayDomainInfo(obj, msg, unitno)
    CLASS(AbstractDomain_), INTENT(INOUT) :: obj
    !! domain object
    CHARACTER(*), INTENT(IN) :: msg
    !! message to print first
    INTEGER(I4B), INTENT(IN), OPTIONAL :: unitno
    !! unit number of the output; default is stdout
  END SUBROUTINE obj_DisplayDomainInfo
END INTERFACE AbstractDomainDisplayDomainInfo

!----------------------------------------------------------------------------
!                                                    IsInitiated@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-21
! summary: Returns true if the domain has been initiated
!
! Returns true after `Initiate` has read the domain from a mesh file.
! Returns false for a new domain and after `DEALLOCATE`.
!
! Returns:
!   ans : LOGICAL(LGT) - true if `Initiate` has run on the domain
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/Initiate_test_1.F90)
! - [test 2](|classes|AbstractDomain/examples/Deallocate_test_1.F90)
!   after `DEALLOCATE`
!
! See also: [[obj_Initiate]]

INTERFACE
  MODULE FUNCTION obj_IsInitiated(obj) RESULT(ans)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    LOGICAL(LGT) :: ans
    !! true if `Initiate` has run on the domain
  END FUNCTION obj_IsInitiated
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetMeshPointer@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-23
! summary: Get a pointer to a mesh of the domain
!
! Returns a pointer to the mesh of dimension `dim`.
! Without `dim`, it returns the mesh of dimension `nsd`.
!
! The pointer is not associated if the domain has no mesh of that
! dimension. Each child class defines this deferred method.
! In `FEDomain_`, the mesh of a dimension holds all entities of that
! dimension. The mesh id of an element is the number of its entity.
!
! Changes:
!   - 2026-10-23: Removed the unused `entityNum`, `globalElement` and
!     `islocal` arguments
!
! Returns:
!   ans : pointer to `AbstractMesh_` - the mesh
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/GetMeshPointer_test_1.F90)
!
! See also: [[obj_IsElementPresent]]

ABSTRACT INTERFACE
  FUNCTION obj_GetMeshPointer(obj, dim) RESULT(ans)
    IMPORT :: AbstractDomain_, I4B, LGT, AbstractMesh_
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dim
    !! dimension of the mesh: 0 points, 1 curves, 2 surfaces, 3 volumes;
    !! default is `nsd`
    CLASS(AbstractMesh_), POINTER :: ans
    !! pointer to the mesh
  END FUNCTION obj_GetMeshPointer
END INTERFACE

!----------------------------------------------------------------------------
!                                                   IsNodePresent@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Returns true if a node is present in the domain
!
! Checks a node of the mesh of dimension `nsd`.
! The node number is a global number, unless `islocal` is true.
! A local number is present if it lies between 1 and the number of nodes.
! The result is false if the domain is not initiated.
!
! Returns:
!   ans : LOGICAL(LGT) - true if the node is present
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/IsNodePresent_test_1.F90)
! - [test 2](|classes|AbstractDomain/examples/GetNodeCoord_test_2.F90)
!   node numbers with gaps
!
! See also: [[obj_IsElementPresent]]

INTERFACE
  MODULE FUNCTION obj_IsNodePresent(obj, globalNode, islocal) RESULT(ans)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! global node number, or local node number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalNode` is a local node number; default is false
    LOGICAL(LGT) :: ans
    !! true if the node is present
  END FUNCTION obj_IsNodePresent
END INTERFACE

!----------------------------------------------------------------------------
!                                               IsElementPresent@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-12
! summary: Returns true if an element is present
!
! Checks an element of the mesh of dimension `dim`.
! Without `dim`, it checks the mesh of dimension `nsd`.
! The element number is a global number, unless `islocal` is true.
!
! Changes:
!   - 2026-10-23: Removed the unused `entityNum` argument
!
! Returns:
!   ans : LOGICAL(LGT) - true if the element is present in the mesh
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/IsNodePresent_test_1.F90)
!
! See also: [[obj_IsNodePresent]], [[obj_GetMeshPointer]]

INTERFACE
  MODULE FUNCTION obj_IsElementPresent(obj, globalElement, dim, &
                                       islocal) RESULT(ans)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dim
    !! dimension of the mesh: 0 points, 1 curves, 2 surfaces, 3 volumes;
    !! default is `nsd`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
    LOGICAL(LGT) :: ans
    !! true if the element is present in the mesh
  END FUNCTION obj_IsElementPresent
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetConnectivity@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-12
! summary: Get the vertex connectivity of an element
!
! Returns the global numbers of the nodes of an element.
! The element belongs to the mesh of dimension `dim`.
! Without `dim`, it belongs to the mesh of dimension `nsd`.
! The element number is a global number, unless `islocal` is true.
!
! The result has one entry per node of the element.
! [[obj_GetNNE]] returns that number.
!
! Changes:
!   - 2026-10-23: Removed the unused `entityNum` argument
!
! Returns:
!   ans(:) : INTEGER(I4B), allocatable - global node numbers of the element
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/GetConnectivity_test_1.F90)
!
! See also: [[obj_GetNNE]], [[obj_GetConnectivity1_]]

INTERFACE
  MODULE FUNCTION obj_GetConnectivity(obj, globalElement, dim, &
                                      islocal) RESULT(ans)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dim
    !! dimension of the mesh: 0 points, 1 curves, 2 surfaces, 3 volumes;
    !! default is `nsd`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! global node numbers of the element
  END FUNCTION obj_GetConnectivity
END INTERFACE

!----------------------------------------------------------------------------
!                                                         GetNNE@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-12
! summary: Get the number of nodes in an element
!
! Returns the number of nodes of an element.
! The element belongs to the mesh of dimension `dim`.
! Without `dim`, it belongs to the mesh of dimension `nsd`.
! The element number is a global number, unless `islocal` is true.
!
! Changes:
!   - 2026-10-23: Removed the unused `entityNum` argument
!
! Returns:
!   ans : INTEGER(I4B) - number of nodes of the element
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/GetConnectivity_test_1.F90)
!
! See also: [[obj_GetConnectivity]]

INTERFACE
  MODULE FUNCTION obj_GetNNE(obj, globalElement, dim, islocal) &
    RESULT(ans)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dim
    !! dimension of the mesh: 0 points, 1 curves, 2 surfaces, 3 volumes;
    !! default is `nsd`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
    INTEGER(I4B) :: ans
    !! number of nodes of the element
  END FUNCTION obj_GetNNE
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetNodeToElements@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-28
! summary: Get the elements around a node
!
! Returns the global numbers of the elements that contain a node.
! The elements belong to the mesh of dimension `nsd`.
! The node number is a global number, unless `islocal` is true.
!
! If the mesh has no node to elements data yet, the method builds it
! first.
!
! Returns:
!   ans(:) : INTEGER(I4B), allocatable - global element numbers
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/GetNodeToElements_test_1.F90)
!
! See also: [[obj_GetNodeToElements2]], [[obj_GetNodeToElements1_]]

INTERFACE
  MODULE FUNCTION obj_GetNodeToElements1(obj, globalNode, islocal) &
    RESULT(ans)
    CLASS(AbstractDomain_), INTENT(INOUT) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! global node number, or local node number if islocal is true
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! global element numbers
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalNode` is a local node number; default is false
  END FUNCTION obj_GetNodeToElements1
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetNodeToElements@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-28
! summary: Get the elements around a list of nodes
!
! Returns the global numbers of the elements that contain at least one
! of the nodes.
! The elements belong to the mesh of dimension `nsd`.
! The result holds no duplicates and is in ascending order.
! The node numbers are global numbers, unless `islocal` is true.
!
! Returns:
!   ans(:) : INTEGER(I4B), allocatable - global element numbers, sorted
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/GetNodeToElements_test_1.F90)
!
! See also: [[obj_GetNodeToElements1]], [[obj_GetNodeToElements2_]]

INTERFACE
  MODULE FUNCTION obj_GetNodeToElements2(obj, globalNode, islocal) &
    RESULT(ans)
    CLASS(AbstractDomain_), INTENT(INOUT) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! global node numbers, or local node numbers if `islocal` is true
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! global element numbers, sorted
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalNode` holds local node numbers; default is false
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
! `ans`.
! The elements belong to the mesh of dimension `nsd`.
! The method writes the first `tsize` entries of `ans`.
! The node number is a global number, unless `islocal` is true.
!
! @note
! `ans` must be large enough for all the elements around the node.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/GetNodeToElements_test_1.F90)
!
! See also: [[obj_GetNodeToElements1]]

INTERFACE
  MODULE SUBROUTINE obj_GetNodeToElements1_(obj, ans, tsize, &
                                            globalNode, islocal)
    CLASS(AbstractDomain_), INTENT(INOUT) :: obj
    !! domain object
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! global element numbers, in the first `tsize` entries
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written to `ans`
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
! of the nodes into `ans`.
! The elements belong to the mesh of dimension `nsd`.
! The method writes the first `tsize` entries of `ans`.
! The node numbers are global numbers, unless `islocal` is true.
!
! @note
! `ans` must be large enough for all the elements around the nodes.
! @endnote
!
! Examples
!
! - [test 4](|classes|AbstractDomain/examples/GetNodeToElements_test_1.F90)
!
! See also: [[obj_GetNodeToElements2]], [[obj_GetNodeToElements1_]]

INTERFACE
  MODULE SUBROUTINE obj_GetNodeToElements2_(obj, ans, tsize, &
                                            globalNode, islocal)
    CLASS(AbstractDomain_), INTENT(INOUT) :: obj
    !! domain object
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! global element numbers, in the first `tsize` entries
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written to `ans`
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! global node numbers, or local node numbers if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalNode` holds local node numbers; default is false
  END SUBROUTINE obj_GetNodeToElements2_
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetTotalNodes@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-28
! summary: Get the total number of nodes
!
! Returns the number of nodes of the mesh of dimension `dim`.
! Without `dim`, it uses the mesh of dimension `nsd`. This is the number of
! columns that [[obj_GetNodeCoord1]] returns.
! It returns 0 if the domain has no mesh of dimension `dim`.
!
! The operators `.tNodes.` call this method.
!
! Changes:
!   - 2026-10-23: Removed the unused `entityNum` argument
!   - 2026-12-20: Without `dim`, nodes that are in no element of dimension
!     `nsd` do not count. Before, the routine counted all nodes of the file.
!
! Returns:
!   ans : INTEGER(I4B) - number of nodes
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/GetTotalNodes_test_1.F90)
! - [test 2](|classes|AbstractDomain/examples/GetNodeCoord_test_2.F90)
!   node numbers with gaps
!
! See also: [[obj_tNodes1]], [[obj_tNodes2]]

INTERFACE
  MODULE FUNCTION obj_GetTotalNodes(obj, dim) RESULT(ans)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dim
    !! dimension of the mesh: 0 points, 1 curves, 2 surfaces, 3 volumes;
    !! default is `nsd`
    INTEGER(I4B) :: ans
    !! number of nodes
  END FUNCTION obj_GetTotalNodes
END INTERFACE

!----------------------------------------------------------------------------
!                                                         tNodes@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-28
! summary: Get the number of nodes of a mesh (operator)
!
! Returns the number of nodes of the mesh of dimension `dim`.
! The expression `obj .tNodes. dim` is the same as
! `obj%GetTotalNodes(dim=dim)`.
!
! Returns:
!   ans : INTEGER(I4B) - number of nodes of the mesh
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/GetTotalNodes_test_1.F90)
!
! See also: [[obj_GetTotalNodes]]

INTERFACE
  MODULE FUNCTION obj_tNodes1(obj, dim) RESULT(ans)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN) :: dim
    !! dimension of the mesh: 0 points, 1 curves, 2 surfaces, 3 volumes
    INTEGER(I4B) :: ans
    !! number of nodes of the mesh
  END FUNCTION obj_tNodes1
END INTERFACE

!----------------------------------------------------------------------------
!                                                          tNodes@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-28
! summary: Get the number of nodes of the domain (operator)
!
! Returns the number of nodes of the mesh of dimension `nsd`.
! The expression `.tNodes. obj` is the same as `obj%GetTotalNodes()`.
!
! Returns:
!   ans : INTEGER(I4B) - number of nodes
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/GetTotalNodes_test_1.F90)
!
! See also: [[obj_GetTotalNodes]]

INTERFACE
  MODULE FUNCTION obj_tNodes2(obj) RESULT(ans)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B) :: ans
    !! number of nodes
  END FUNCTION obj_tNodes2
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetTotalElements@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-28
! summary: Get the total number of elements
!
! Returns the number of elements of the mesh of dimension `dim`.
! Without `dim`, it uses the mesh of dimension `nsd`.
! With `entityNum`, it counts only the elements of that entity.
!
! The operators `.tElements.` call this method.
!
! @note
! The domain must have a mesh of dimension `dim`.
! The method does not check this.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - number of elements
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/GetTotalElements_test_1.F90)
!
! See also: [[obj_tElements1]], [[obj_tElements2]], [[obj_tElements3]]

INTERFACE
  MODULE FUNCTION obj_GetTotalElements(obj, dim, entitynum) RESULT(ans)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dim
    !! dimension of the mesh: 0 points, 1 curves, 2 surfaces, 3 volumes;
    !! default is `nsd`
    INTEGER(I4B), INTENT(IN), OPTIONAL :: entitynum
    !! entity number in the mesh of dimension `dim`; default is all
    !! entities
    INTEGER(I4B) :: ans
    !! number of elements
  END FUNCTION obj_GetTotalElements
END INTERFACE

!----------------------------------------------------------------------------
!                                                      tElements@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-13
! summary: Get the number of elements (operator)
!
! Returns the number of elements of the mesh of dimension `nsd`.
! The expression `.tElements. obj` is the same as
! `obj%GetTotalElements()`.
!
! Returns:
!   ans : INTEGER(I4B) - number of elements of the mesh of dimension `nsd`
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/GetTotalElements_test_1.F90)
!
! See also: [[obj_GetTotalElements]]

INTERFACE
  MODULE FUNCTION obj_tElements1(obj) RESULT(ans)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B) :: ans
    !! number of elements of the mesh of dimension `nsd`
  END FUNCTION obj_tElements1
END INTERFACE

!----------------------------------------------------------------------------
!                                                      tElements@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-13
! summary: Get the number of elements of a mesh (operator)
!
! Returns the number of elements of the mesh of dimension `dim`.
! The expression `obj .tElements. dim` is the same as
! `obj%GetTotalElements(dim=dim)`.
!
! Returns:
!   ans : INTEGER(I4B) - number of elements of the mesh
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/GetTotalElements_test_1.F90)
!
! See also: [[obj_GetTotalElements]]

INTERFACE
  MODULE FUNCTION obj_tElements2(obj, dim) RESULT(ans)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN) :: dim
    !! dimension of the mesh: 0 points, 1 curves, 2 surfaces, 3 volumes
    INTEGER(I4B) :: ans
    !! number of elements of the mesh
  END FUNCTION obj_tElements2
END INTERFACE

!----------------------------------------------------------------------------
!                                                      tElements@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-13
! summary: Get the number of elements of an entity (operator)
!
! Returns the number of elements of one entity of a mesh.
! The expression `obj .tElements. [dim, entityNum]` is the same as
! `obj%GetTotalElements(dim=dim, entityNum=entityNum)`.
!
! Returns:
!   ans : INTEGER(I4B) - number of elements of the entity
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/GetTotalElements_test_1.F90)
!
! See also: [[obj_GetTotalElements]]

INTERFACE
  MODULE FUNCTION obj_tElements3(obj, opt) RESULT(ans)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN) :: opt(2)
    !! `opt(1)` is the mesh dimension, `opt(2)` is the entity number
    INTEGER(I4B) :: ans
    !! number of elements of the entity
  END FUNCTION obj_tElements3
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetLocalNodeNumber@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Get the local number of a global node
!
! Returns the local number of the node `globalNode`.
! The local number belongs to the mesh of dimension `dim`.
!
! Returns:
!   ans : INTEGER(I4B) - local node number
!
! Changes:
!   - 2026-12-20: `AbstractDomain_` implements the method with its meshes.
!   - 2026-12-20: New optional argument `dim`.
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/GetLocalNodeNumber_test_1.F90)
! - [test 2](|classes|AbstractDomain/examples/GetNodeCoord_test_2.F90)
!   node numbers with gaps
! - [test 3](|classes|AbstractDomain/examples/GetNodeCoord_test_3.F90)
!   nodes of another mesh with `dim`
!
! See also: [[obj_GetLocalNodeNumber2]], [[obj_GetGlobalNodeNumber1]],
!   [[obj_GetLocalElemNumber1]]

INTERFACE
  MODULE FUNCTION obj_GetLocalNodeNumber1(obj, globalNode, islocal, &
                                          dim) RESULT(ans)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! global node number, or local node number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalNode` is a local node number; default is false
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dim
    !! dimension of the mesh: 0 points, 1 curves, 2 surfaces, 3 volumes;
    !! default is `nsd`
    INTEGER(I4B) :: ans
    !! local node number
  END FUNCTION obj_GetLocalNodeNumber1
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetLocalNodeNumber@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Get the local numbers of global nodes
!
! Returns the local numbers of the nodes `globalNode`.
! The local numbers belong to the mesh of dimension `dim`.
!
! Returns:
!   ans : INTEGER(I4B) - local node numbers, one for each `globalNode`
!
! Changes:
!   - 2026-12-20: `AbstractDomain_` implements the method with its meshes.
!   - 2026-12-20: New optional argument `dim`.
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/GetLocalNodeNumber_test_1.F90)
! - [test 2](|classes|AbstractDomain/examples/GetNodeCoord_test_2.F90)
!   node numbers with gaps
! - [test 3](|classes|AbstractDomain/examples/GetNodeCoord_test_3.F90)
!   nodes of another mesh with `dim`
!
! See also: [[obj_GetLocalNodeNumber1]]

INTERFACE
  MODULE FUNCTION obj_GetLocalNodeNumber2(obj, globalNode, islocal, &
                                          dim) RESULT(ans)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! global node numbers, or local node numbers if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalNode` holds local node numbers; default is false
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dim
    !! dimension of the mesh: 0 points, 1 curves, 2 surfaces, 3 volumes;
    !! default is `nsd`
    INTEGER(I4B) :: ans(SIZE(globalNode))
    !! local node numbers
  END FUNCTION obj_GetLocalNodeNumber2
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetLocalElemNumber@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Get the local numbers of global elements
!
! Returns the local numbers of the elements `globalElement`.
! The child class implements this method.
! `FEDomain_` takes the numbers from its mesh.
!
! @note
! The `AbstractDomain_` version only raises an error in debug builds.
! It does not set `ans`.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - local element numbers, one for each
!   `globalElement`
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/GetLocalNodeNumber_test_1.F90)
!
! See also: [[obj_GetLocalElemNumber2]], [[obj_GetLocalNodeNumber1]]

INTERFACE
  MODULE FUNCTION obj_GetLocalElemNumber1(obj, globalElement, islocal) &
    RESULT(ans)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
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
! Returns the local number of the element `globalElement`.
! The child class implements this method.
! `FEDomain_` takes the number from its mesh of dimension `nsd`.
!
! @note
! The `AbstractDomain_` version only raises an error in debug builds.
! It does not set `ans`.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - local element number
!
! See also: [[obj_GetLocalElemNumber1]], [[obj_GetLocalNodeNumber1]]

INTERFACE
  MODULE FUNCTION obj_GetLocalElemNumber2(obj, globalElement, islocal) &
    RESULT(ans)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is
    !! true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is
    !! false
    INTEGER(I4B) :: ans
    !! local element number
  END FUNCTION obj_GetLocalElemNumber2
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetElemDataPointer@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-18
! summary: Get a copy of the element data
!
! Copies the data of the element `globalElement` into `elemdata`.
! The child class implements this method.
! `FEDomain_` takes the data from its mesh of dimension `nsd`.
!
! @note
! The `AbstractDomain_` version only raises an error in debug builds.
! It does not set `elemdata`.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/GetElemData_test_1.F90)
!
! See also: [[obj_GetElemDataPointer]]

INTERFACE
  MODULE SUBROUTINE obj_GetElemData(obj, elemdata, globalElement, islocal)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    TYPE(ElemData_), INTENT(INOUT) :: elemdata
    !! copy of the element data
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is
    !! true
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
! Returns a pointer to the data of the element `globalElement`.
! The child class implements this method.
! `FEDomain_` takes the data from its mesh of dimension `nsd`.
!
! @note
! The `AbstractDomain_` version only raises an error in debug builds.
! It does not set `ans`.
! @endnote
!
! Returns:
!   ans : pointer to an `ElemData_` object, the element data
!
! See also: [[obj_GetElemData]]

INTERFACE
  MODULE FUNCTION obj_GetElemDataPointer(obj, globalElement, islocal) &
    RESULT(ans)
    CLASS(AbstractDomain_), TARGET, INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is
    !! true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is
    !! false
    TYPE(ElemData_), POINTER :: ans
    !! pointer to the element data
  END FUNCTION obj_GetElemDataPointer
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetGlobalNodeNumber@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Get the global number of a local node
!
! Returns the global number of the node `localNode`.
! The local number belongs to the mesh of dimension `dim`.
!
! Returns:
!   ans : INTEGER(I4B) - global node number
!
! Changes:
!   - 2026-12-20: The routine returns the global number from the mesh. Before,
!     it returned `localNode`. It is not pure anymore.
!   - 2026-12-20: New optional argument `dim`.
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/GetLocalNodeNumber_test_1.F90)
! - [test 2](|classes|AbstractDomain/examples/GetNodeCoord_test_2.F90)
!   node numbers with gaps
! - [test 3](|classes|AbstractDomain/examples/GetNodeCoord_test_3.F90)
!   nodes of another mesh with `dim`
!
! See also: [[obj_GetGlobalNodeNumber2]], [[obj_GetLocalNodeNumber1]]

INTERFACE
  MODULE FUNCTION obj_GetGlobalNodeNumber1(obj, localNode, dim) &
    RESULT(ans)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN) :: localNode
    !! local node number
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dim
    !! dimension of the mesh: 0 points, 1 curves, 2 surfaces, 3 volumes;
    !! default is `nsd`
    INTEGER(I4B) :: ans
    !! global node number
  END FUNCTION obj_GetGlobalNodeNumber1
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetGlobalNodeNumber@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Get the global numbers of local nodes
!
! Returns the global numbers of the nodes `localNode`.
! The local numbers belong to the mesh of dimension `dim`.
!
! Returns:
!   ans : INTEGER(I4B) - global node numbers, one for each `localNode`
!
! Changes:
!   - 2026-12-20: The routine returns the global number from the mesh. Before,
!     it returned `localNode`. It is not pure anymore.
!   - 2026-12-20: New optional argument `dim`.
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/GetLocalNodeNumber_test_1.F90)
! - [test 2](|classes|AbstractDomain/examples/GetNodeCoord_test_2.F90)
!   node numbers with gaps
! - [test 3](|classes|AbstractDomain/examples/GetNodeCoord_test_3.F90)
!   nodes of another mesh with `dim`
!
! See also: [[obj_GetGlobalNodeNumber1]], [[obj_GetLocalNodeNumber2]]

INTERFACE
  MODULE FUNCTION obj_GetGlobalNodeNumber2(obj, localNode, dim) &
    RESULT(ans)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN) :: localNode(:)
    !! local node numbers
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dim
    !! dimension of the mesh: 0 points, 1 curves, 2 surfaces, 3 volumes;
    !! default is `nsd`
    INTEGER(I4B) :: ans(SIZE(localNode))
    !! global node numbers
  END FUNCTION obj_GetGlobalNodeNumber2
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetTotalEntities@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Get the number of entities of a dimension
!
! Returns the number of entities of dimension `dim`.
! An entity is a point, curve, surface or volume of the geometry.
! The routine reads the value from the stored array `obj%tEntities`.
!
! Changes:
!   - 2026-12-20: `dim` can be absent. Before, the call without `dim` was
!     invalid.
!
! Returns:
!   ans : INTEGER(I4B) - number of entities of dimension `dim`
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/Initiate_test_1.F90)
!
! See also: [[obj_GetParam]]

INTERFACE
  MODULE FUNCTION obj_GetTotalEntities(obj, dim) RESULT(ans)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dim
    !! dimension: 0 points, 1 curves, 2 surfaces, 3 volumes;
    !! default is `nsd`
    INTEGER(I4B) :: ans
    !! number of entities of dimension `dim`
  END FUNCTION obj_GetTotalEntities
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetTotalEntitiesList@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-23
! summary: Get the number of entities of an element
!
! Returns the number of nodes, edges, faces and cells of the element
! `globalElement`. The number of cells is always 1.
! The child class implements this method.
! `FEDomain_` takes the element from its mesh of dimension `nsd`.
!
! @note
! The `AbstractDomain_` version only raises an error in debug builds.
! It does not set `ans`.
! @endnote
!
! Returns:
!   ans(4) : INTEGER(I4B) - number of nodes, edges, faces and cells
!
! See also: [[obj_GetTotalVertexNodes1]]

INTERFACE
  MODULE FUNCTION obj_GetTotalEntitiesList(obj, globalElement, islocal) &
    RESULT(ans)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is
    !! true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is
    !! false
    INTEGER(I4B) :: ans(4)
    !! nodes, edges, faces, 1
  END FUNCTION obj_GetTotalEntitiesList
END INTERFACE

!----------------------------------------------------------------------------
!                                                 getDimEntityNum@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-12
! summary: Get the dimension and entity of an element
!
! Returns the dimension and the entity number of the element
! `globalElement`.
!
! 1. The routine searches the meshes of dimension 0 to `nsd`.
! 2. It stops at the first mesh that contains the element.
! 3. It returns the dimension of that mesh and the mesh id of the element.
!    The mesh id is the entity number.
!
! If no mesh contains the element, the routine returns `[0, 0]`.
!
! Changes:
!   - 2026-10-23: `entityNum` is the mesh id of the element
!
! Returns:
!   ans(2) : INTEGER(I4B) - dimension and entity number
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/GetDimEntityNum_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetDimEntityNum(obj, globalElement, islocal) &
    RESULT(ans)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is
    !! true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is
    !! false
    INTEGER(I4B) :: ans(2)
    !! dimension and entity number
  END FUNCTION obj_GetDimEntityNum
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetNodeCoord@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-23
! summary: Get node coordinates
!
! Returns the node coordinates in the allocatable array `nodeCoord`.
! The routine reallocates `nodeCoord` to `nsd` rows and one column for
! each node. Here `nsd` is the number of spatial dimensions of the domain.
!
! It returns the nodes of the mesh of dimension `dim`. The columns follow
! the local node order of that mesh.
!
! `GetNodeCoord` is a generic method with these use cases:
!
! - `nodeCoord` and optional `dim`: this routine.
! - `nodeCoord`, `nrow`, `ncol` and optional `dim`: the same data
!   without allocation, see [[obj_GetNodeCoord4]].
! - `globalNode(:)`: the coordinates of a list of nodes, see
!   [[obj_GetNodeCoord2]].
! - `globalNode` and `tsize`: the coordinates of one node, see
!   [[obj_GetNodeCoord3]].
!
! @note
! In debug builds the routine raises an error if the domain has no mesh
! of dimension `dim`.
! @endnote
!
! Changes:
!   - 2026-10-23: Removed the unused `entityNum` argument
!   - 2026-10-24: With `dim`, `nodeCoord` has `nsd` rows, not three.
!     The routine now copies the data with `obj_GetNodeCoord4`.
!   - 2026-12-20: Without `dim`, the routine returns the nodes of the mesh
!     of dimension `nsd`, not all nodes of the file.
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/GetNodeCoord_test_1.F90)
! - [test 2](|classes|AbstractDomain/examples/GetNodeCoord_test_2.F90)
!   node numbers with gaps
!
! See also: [[obj_GetNodeCoord2]], [[obj_GetNodeCoord3]],
!   [[obj_GetNodeCoord4]]

INTERFACE
  MODULE SUBROUTINE obj_GetNodeCoord1(obj, nodeCoord, dim)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: nodeCoord(:, :)
    !! node coordinates in `xiJ` format, reallocated to `nsd` rows and one
    !! column for each node
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dim
    !! dimension of the mesh; default is `nsd`
  END SUBROUTINE obj_GetNodeCoord1
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetNodeCoord@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-23
! summary: Get the coordinates of a list of nodes
!
! Writes the coordinates of the nodes `globalNode` into `nodeCoord`.
! Column `ii` holds the coordinates of node `globalNode(ii)`.
! The routine does not allocate `nodeCoord`.
! It sets `nrow` to `nsd` and `ncol` to `SIZE(globalNode)`.
!
! @note
! In debug builds the routine raises an error if the mesh does not have the
! node.
! @endnote
!
! Changes:
!   - 2026-12-20: The coordinates come from the mesh. Before, they could
!     belong to another node if a node of the file was in no element.
!   - 2026-12-20: New optional argument `dim`.
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/GetNodeCoord_test_1.F90)
! - [test 2](|classes|AbstractDomain/examples/GetNodeCoord_test_2.F90)
!   node numbers with gaps
! - [test 3](|classes|AbstractDomain/examples/GetNodeCoord_test_3.F90)
!   nodes of another mesh with `dim`
!
! See also: [[obj_GetNodeCoord1]]

INTERFACE
  MODULE SUBROUTINE obj_GetNodeCoord2(obj, nodeCoord, nrow, ncol, &
                                      globalNode, islocal, dim)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    REAL(DFP), INTENT(INOUT) :: nodeCoord(:, :)
    !! node coordinates, `SIZE(nodeCoord, 1) >= nsd` and
    !! `SIZE(nodeCoord, 2) >= SIZE(globalNode)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! nrow - number of rows written, equal to `nsd`
    !! ncol - number of columns written, equal to `SIZE(globalNode)`
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! global node numbers, or local node numbers if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalNode` holds local node numbers; default is false
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dim
    !! dimension of the mesh: 0 points, 1 curves, 2 surfaces, 3 volumes;
    !! default is `nsd`
  END SUBROUTINE obj_GetNodeCoord2
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetNodeCoord@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-11
! summary: Get the coordinates of a node
!
! Writes the coordinates of the node `globalNode` into `nodeCoord`.
! The routine does not allocate `nodeCoord`.
! It sets `tsize` to `nsd`, the number of spatial dimensions of the domain,
! and writes the entries `nodeCoord(1:tsize)`.
!
! @note
! In debug builds the routine raises an error if the mesh does not have the
! node.
! @endnote
!
! Changes:
!   - 2026-12-20: The coordinates come from the mesh. Before, they could
!     belong to another node if a node of the file was in no element.
!   - 2026-12-20: New optional argument `dim`.
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/GetNodeCoord_test_1.F90)
! - [test 2](|classes|AbstractDomain/examples/GetNodeCoord_test_2.F90)
!   node numbers with gaps
! - [test 3](|classes|AbstractDomain/examples/GetNodeCoord_test_3.F90)
!   nodes of another mesh with `dim`
!
! See also: [[obj_GetNodeCoord1]]

INTERFACE
  MODULE SUBROUTINE obj_GetNodeCoord3(obj, nodeCoord, tsize, globalNode, &
                                      islocal, dim)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    REAL(DFP), INTENT(INOUT) :: nodeCoord(:)
    !! coordinates of the node, `SIZE(nodeCoord) >= nsd`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written, equal to `nsd`
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! global node number, or local node number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalNode` is a local node number; default is false
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dim
    !! dimension of the mesh: 0 points, 1 curves, 2 surfaces, 3 volumes;
    !! default is `nsd`
  END SUBROUTINE obj_GetNodeCoord3
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetNodeCoord@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-24
! summary: Get the coordinates of nodes without allocation
!
! Writes node coordinates into `nodeCoord(1:nrow, 1:ncol)`.
! The routine does not allocate `nodeCoord`.
!
! It writes the nodes of the mesh of dimension `dim`. Column `ii` holds the
! local node `ii` of that mesh.
!
! The routine sets `nrow` to `nsd`, the number of spatial dimensions of
! the domain. It sets `ncol` to the number of nodes written.
!
! @note
! `nodeCoord` needs at least `nsd` rows and `ncol` columns.
! In debug builds the routine raises an error if it is too small.
! @endnote
!
! Changes:
!   - 2026-12-20: Without `dim`, the routine writes the nodes of the mesh of
!     dimension `nsd`, not all nodes of the file.
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/GetNodeCoord_test_1.F90)
!
! See also: [[obj_GetNodeCoord1]], [[obj_GetParam]]

INTERFACE
  MODULE SUBROUTINE obj_GetNodeCoord4(obj, nodeCoord, nrow, ncol, dim)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    REAL(DFP), INTENT(INOUT) :: nodeCoord(:, :)
    !! node coordinates, `SIZE(nodeCoord, 1) >= nsd` and `SIZE(nodeCoord, 2)`
    !! at least the number of nodes of the mesh `dim`
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written, equal to `nsd`
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written, equal to the number of nodes
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dim
    !! dimension of the mesh; default is `nsd`
  END SUBROUTINE obj_GetNodeCoord4
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetNearestNode@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-11
! summary: Get the node nearest to a point
!
! Finds the node nearest to the point `qv` in the mesh of dimension `dim`.
! It returns the coordinates and the global number of that node.
!
! The search uses the kdtree of the mesh. The mesh makes it when needed.
!
! `GetNearestNode` is a generic method with two use cases:
!
! - `qv`, `x(:)` and `globalNode`: the nearest node, this routine.
! - `qv`, `x(:,:)`, `globalNode(:)` and `nn`: the `nn` nearest nodes,
!   see [[obj_GetNearestNode2]].
!
! Changes:
!   - 2026-12-20: The routine returns the global number from the mesh. Before,
!     it was wrong if the node numbers had gaps.
!   - 2026-12-20: New optional argument `dim`.
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/GetNearestNode_test_1.F90)
! - [test 2](|classes|AbstractDomain/examples/GetNodeCoord_test_2.F90)
!   node numbers with gaps
! - [test 3](|classes|AbstractDomain/examples/GetNodeCoord_test_3.F90)
!   nodes of another mesh with `dim`
!
! See also: [[obj_GetNearestNode2]]

INTERFACE
  MODULE SUBROUTINE obj_GetNearestNode1(obj, qv, x, globalNode, dim)
    CLASS(AbstractDomain_), INTENT(INOUT) :: obj
    !! domain object
    REAL(DFP), INTENT(IN) :: qv(:)
    !! coordinates of the query point, `SIZE(qv) >= nsd`
    REAL(DFP), INTENT(INOUT) :: x(:)
    !! coordinates of the nearest node, `SIZE(x) >= nsd`
    INTEGER(I4B), INTENT(OUT) :: globalNode
    !! global node number of the nearest node
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dim
    !! dimension of the mesh: 0 points, 1 curves, 2 surfaces, 3 volumes;
    !! default is `nsd`
  END SUBROUTINE obj_GetNearestNode1
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetNearestNode@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-11
! summary: Get the nn nodes nearest to a point
!
! Finds the `nn` nodes nearest to the point `qv` in the mesh of dimension
! `dim`.
! It returns their coordinates and global numbers.
! Column `ii` of `x` belongs to the node `globalNode(ii)`.
!
! The search uses the kdtree of the mesh. The mesh makes it when needed.
!
! @note
! `nn` must not exceed the number of nodes of the mesh.
! @endnote
!
! Changes:
!   - 2026-12-20: The routine returns the global number from the mesh. Before,
!     it was wrong if the node numbers had gaps.
!   - 2026-12-20: New optional argument `dim`.
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/GetNearestNode_test_1.F90)
! - [test 2](|classes|AbstractDomain/examples/GetNodeCoord_test_2.F90)
!   node numbers with gaps
! - [test 3](|classes|AbstractDomain/examples/GetNodeCoord_test_3.F90)
!   nodes of another mesh with `dim`
!
! See also: [[obj_GetNearestNode1]]

INTERFACE
  MODULE SUBROUTINE obj_GetNearestNode2(obj, qv, x, globalNode, nn, dim)
    CLASS(AbstractDomain_), INTENT(INOUT) :: obj
    !! domain object
    REAL(DFP), INTENT(IN) :: qv(:)
    !! coordinates of the query point, `SIZE(qv) >= nsd`
    REAL(DFP), INTENT(INOUT) :: x(:, :)
    !! coordinates of the nearest nodes, `SIZE(x, 1) >= nsd` and
    !! `SIZE(x, 2) >= nn`
    INTEGER(I4B), INTENT(INOUT) :: globalNode(:)
    !! global node numbers, `SIZE(globalNode) >= nn`
    INTEGER(I4B), INTENT(IN) :: nn
    !! number of nearest nodes
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dim
    !! dimension of the mesh: 0 points, 1 curves, 2 surfaces, 3 volumes;
    !! default is `nsd`
  END SUBROUTINE obj_GetNearestNode2
END INTERFACE

!----------------------------------------------------------------------------
!                                                         getNptrs@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-02
! summary: Get the global node numbers of a mesh
!
! Returns the global node numbers of the mesh of dimension `dim`.
! The function allocates the result.
!
! For the nodes of one entity, get the mesh with `GetMeshPointer(dim)`.
! Then call the `GetNptrs` method of the mesh with `meshid=entityNum`.
!
! @note
! The domain needs a mesh of dimension `dim`.
! @endnote
!
! Changes:
!   - 2026-10-23: Removed the unused `entityNum` argument
!
! Returns:
!   ans(:) : INTEGER(I4B), allocatable - global node numbers
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/GetNptrs_test_1.F90)
!
! See also: [[obj_GetNptrs_]], [[obj_GetInternalNptrs]]

INTERFACE
  MODULE FUNCTION obj_GetNptrs(obj, dim) RESULT(ans)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN) :: dim
    !! dimension of the mesh
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! global node numbers of the mesh
  END FUNCTION obj_GetNptrs
END INTERFACE

!----------------------------------------------------------------------------
!                                                         GetNptrs@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-17
! summary: Get the global node numbers of a mesh
!
! Writes the global node numbers of the mesh of dimension `dim` into
! `nptrs`. The routine does not allocate `nptrs`.
! If `tsize` is present, it returns the number of entries written.
!
! @note
! `nptrs` must have at least as many entries as the mesh has nodes.
! @endnote
!
! Changes:
!   - 2026-10-23: Removed the unused `entityNum` argument
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/GetNptrs_test_1.F90)
!
! See also: [[obj_GetNptrs]]

INTERFACE
  MODULE SUBROUTINE obj_GetNptrs_(obj, nptrs, dim, tsize)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(INOUT) :: nptrs(:)
    !! global node numbers, the routine fills `nptrs(1:tsize)`
    INTEGER(I4B), INTENT(IN) :: dim
    !! dimension of the mesh
    INTEGER(I4B), INTENT(OUT), OPTIONAL :: tsize
    !! number of entries written in `nptrs`
  END SUBROUTINE obj_GetNptrs_
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetInternalNptrs@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-02
! summary: Get the internal nodes of a mesh
!
! Returns the global numbers of the internal nodes of the mesh of
! dimension `dim`. The function allocates the result.
!
! Changes:
!   - 2026-10-23: Removed the unused `entityNum` argument
!
! Returns:
!   ans(:) : INTEGER(I4B), allocatable - global numbers of the internal nodes
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/GetNptrs_test_1.F90)
!
! See also: [[obj_GetNptrs]]

INTERFACE
  MODULE FUNCTION obj_GetInternalNptrs(obj, dim) RESULT(ans)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN) :: dim
    !! dimension of the mesh
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! global numbers of the internal nodes
  END FUNCTION obj_GetInternalNptrs
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetNptrs@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-02
! summary: Get the nodes of the domain in a box
!
! Finds the nodes of the mesh of dimension `dim` that lie in the bounding
! box `box`.
! The routine reallocates `nptrs` to the number of nodes found.
!
! 1. The mesh makes its kdtree if it does not exist.
! 2. It collects the nodes inside the sphere around the box.
!    The sphere has the center of the box and passes through its corners.
! 3. If `isStrict` is true, it keeps only the nodes inside or on the box.
!
! @note
! The routine returns global node numbers.
! @endnote
!
! Changes:
!   - 2026-12-20: The routine returns global node numbers. Before, it returned
!     local numbers.
!   - 2026-12-20: New optional argument `dim`.
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/GetNptrsInBox_test_1.F90)
! - [test 2](|classes|AbstractDomain/examples/GetNodeCoord_test_2.F90)
!   node numbers with gaps
! - [test 3](|classes|AbstractDomain/examples/GetNodeCoord_test_3.F90)
!   nodes of another mesh with `dim`
!
! See also: [[obj_GetNptrsInBox_]]

INTERFACE
  MODULE SUBROUTINE obj_GetNptrsInBox(obj, box, nptrs, isStrict, dim)
    CLASS(AbstractDomain_), INTENT(INOUT) :: obj
    !! domain object
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: nptrs(:)
    !! global node numbers in the box, reallocated to the number of nodes
    !! found
    TYPE(BoundingBox_), INTENT(IN) :: box
    !! bounding box
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isStrict
    !! if true, the routine keeps the nodes inside or on the box.
    !! If false, it keeps all nodes in the sphere around the box.
    !! Default is true.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dim
    !! dimension of the mesh: 0 points, 1 curves, 2 surfaces, 3 volumes;
    !! default is `nsd`
  END SUBROUTINE obj_GetNptrsInBox
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetNptrs@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-02
! summary: Get the nodes in a box without allocation
!
! Writes the global numbers of the nodes that lie in the bounding box `box`
! into `nptrs`.
! The routine does not allocate `nptrs`.
! It sets `tnodes` to the number of nodes found.
! The search is the same as in [[obj_GetNptrsInBox]].
!
! @note
! `nptrs` must have at least as many entries as the number of nodes found.
! If `isStrict` is false, these are the nodes in the sphere around the box.
! @endnote
!
! Changes:
!   - 2026-12-20: The routine returns global node numbers. Before, it returned
!     local numbers.
!   - 2026-12-20: New optional argument `dim`.
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/GetNptrsInBox_test_1.F90)
! - [test 3](|classes|AbstractDomain/examples/GetNodeCoord_test_3.F90)
!   nodes of another mesh with `dim`
!
! See also: [[obj_GetNptrsInBox]]

INTERFACE
  MODULE SUBROUTINE obj_GetNptrsInBox_(obj, box, nptrs, tnodes, isStrict, &
                                       dim)
    CLASS(AbstractDomain_), INTENT(INOUT) :: obj
    !! domain object
    TYPE(BoundingBox_), INTENT(IN) :: box
    !! bounding box
    INTEGER(I4B), INTENT(INOUT) :: nptrs(:)
    !! global node numbers in the box, the routine fills
    !! `nptrs(1:tnodes)`
    INTEGER(I4B), INTENT(INOUT) :: tnodes
    !! number of nodes found
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isStrict
    !! if true, the routine keeps the nodes inside or on the box.
    !! If false, it keeps all nodes in the sphere around the box.
    !! Default is true.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dim
    !! dimension of the mesh: 0 points, 1 curves, 2 surfaces, 3 volumes;
    !! default is `nsd`
  END SUBROUTINE obj_GetNptrsInBox_
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetBoundingBox@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-17
! summary: Get the bounding box
!
! Returns the bounding box of the nodes of the mesh of dimension `dim`.
!
! Changes:
!   - 2026-10-23: Removed the unused `entityNum` argument
!   - 2026-12-20: Without `dim`, the box covers the nodes of the mesh of
!     dimension `nsd`, not all nodes of the file.
!
! Returns:
!   ans : `BoundingBox_` - bounding box
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/GetBoundingBox_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetBoundingBox(obj, dim) RESULT(ans)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dim
    !! dimension of the mesh: 0 points, 1 curves, 2 surfaces, 3 volumes;
    !! default is `nsd`
    TYPE(BoundingBox_) :: ans
    !! bounding box
  END FUNCTION obj_GetBoundingBox
END INTERFACE

!----------------------------------------------------------------------------
!                                                         GetNSD@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Get the number of spatial dimensions
!
! Returns the number of spatial dimensions.
!
! Returns:
!   ans : INTEGER(I4B) - number of spatial dimensions
!
! See also: [[obj_Initiate]]

INTERFACE
  MODULE FUNCTION obj_GetNSD(obj) RESULT(ans)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B) :: ans
    !! number of spatial dimensions
  END FUNCTION obj_GetNSD
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetTotalMaterial@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-09
! summary: Get the number of media of an element
!
! Returns the number of media of the element `globalElement`.
! The element belongs to the mesh of dimension `dim`.
!
! Changes:
!   - 2026-10-23: Removed the unused `entityNum` argument
!
! Returns:
!   ans : INTEGER(I4B) - number of media of the element
!
! See also: [[obj_SetTotalMedium]]

INTERFACE
  MODULE FUNCTION obj_GetTotalMaterial(obj, dim, globalElement, &
                                       islocal) RESULT(ans)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN) :: dim
    !! dimension of the mesh
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is
    !! false
    INTEGER(I4B) :: ans
    !! number of media of the element
  END FUNCTION obj_GetTotalMaterial
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetMaxNodeNumber@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-15
! summary: Get the maximum node number
!
! Returns the largest global node number of the domain.
!
! Returns:
!   ans : INTEGER(I4B) - largest global node number of the domain
!
! See also: [[obj_Initiate]]

INTERFACE
  MODULE FUNCTION obj_GetMaxNodeNumber(obj) RESULT(ans)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B) :: ans
    !! largest global node number of the domain
  END FUNCTION obj_GetMaxNodeNumber
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetMinNodeNumber@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-15
! summary: Get the minimum node number
!
! Returns the smallest global node number of the domain.
!
! Returns:
!   ans : INTEGER(I4B) - smallest global node number of the domain
!
! See also: [[obj_Initiate]]

INTERFACE
  MODULE FUNCTION obj_GetMinNodeNumber(obj) RESULT(ans)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B) :: ans
    !! smallest global node number of the domain
  END FUNCTION obj_GetMinNodeNumber
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetMaxElemNumber@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-15
! summary: Get the maximum element number
!
! Returns the largest global element number of the domain.
!
! Returns:
!   ans : INTEGER(I4B) - largest global element number of the domain
!
! See also: [[obj_Initiate]]

INTERFACE
  MODULE FUNCTION obj_GetMaxElemNumber(obj) RESULT(ans)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B) :: ans
    !! largest global element number of the domain
  END FUNCTION obj_GetMaxElemNumber
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetMinElemNumber@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-15
! summary: Get the minimum element number
!
! Returns the smallest global element number of the domain.
!
! Returns:
!   ans : INTEGER(I4B) - smallest global element number of the domain
!
! See also: [[obj_Initiate]]

INTERFACE
  MODULE FUNCTION obj_GetMinElemNumber(obj) RESULT(ans)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B) :: ans
    !! smallest global element number of the domain
  END FUNCTION obj_GetMinElemNumber
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetParam@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-08
! summary: Get the parameters of the domain
!
! Returns the parameters of the domain.
! Each argument that is present receives the value of the domain
! component of the same name.
!
! Two arguments need more detail.
!
! - `tElements(0:3)` holds the number of elements of each dimension.
!   The routine counts them in the meshes of dimension 0 to `nsd`.
!   Entries for dimensions above `nsd`, or without a mesh, are zero.
! - `tEntities(0:3)` holds the number of entities of each dimension.
!
! @note
! `nodeCoord` receives the coordinates of the nodes of the mesh of dimension
! `nsd`, see [[obj_GetNodeCoord4]]. `tNodes` is the number of nodes in the
! mesh file.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/GetParam_test_1.F90)
!
! See also: [[obj_GetTotalElements]]

INTERFACE
  MODULE SUBROUTINE obj_GetParam(obj, isInitiated, engine, majorVersion, &
                                 minorVersion, version, nsd, maxNptrs, &
                                 minNptrs, tNodes, isNodeNumberSparse, &
                                 maxElemNum, minElemNum, isElemNumberSparse, &
                                 tEntitiesForNodes, tEntitiesForElements, &
                                 tElements, tEntities, nodeCoord)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    LOGICAL(LGT), INTENT(OUT), OPTIONAL :: isInitiated
    !! true if the domain is initiated
    CHARACTER(*), INTENT(INOUT), OPTIONAL :: engine
    !! engine of the mesh file
    INTEGER(I4B), INTENT(OUT), OPTIONAL :: majorVersion
    !! major version of the mesh file
    INTEGER(I4B), INTENT(OUT), OPTIONAL :: minorVersion
    !! minor version of the mesh file
    REAL(DFP), INTENT(OUT), OPTIONAL :: version
    !! version of the mesh file
    INTEGER(I4B), INTENT(OUT), OPTIONAL :: nsd
    !! number of spatial dimensions
    INTEGER(I4B), INTENT(OUT), OPTIONAL :: maxNptrs
    !! largest node number
    INTEGER(I4B), INTENT(OUT), OPTIONAL :: minNptrs
    !! smallest node number
    INTEGER(I4B), INTENT(OUT), OPTIONAL :: tNodes
    !! number of nodes
    LOGICAL(LGT), INTENT(OUT), OPTIONAL :: isNodeNumberSparse
    !! true if node numbers are not contiguous
    INTEGER(I4B), INTENT(OUT), OPTIONAL :: maxElemNum
    !! largest element number
    INTEGER(I4B), INTENT(OUT), OPTIONAL :: minElemNum
    !! smallest element number
    LOGICAL(LGT), INTENT(OUT), OPTIONAL :: isElemNumberSparse
    !! true if element numbers are not contiguous
    INTEGER(I4B), INTENT(OUT), OPTIONAL :: tEntitiesForNodes
    !! number of entities used for nodes
    INTEGER(I4B), INTENT(OUT), OPTIONAL :: tEntitiesForElements
    !! number of entities used for elements
    INTEGER(I4B), INTENT(INOUT), OPTIONAL :: tElements(0:3)
    !! number of elements of each dimension
    INTEGER(I4B), INTENT(INOUT), OPTIONAL :: tEntities(0:3)
    !! number of entities of each dimension
    REAL(DFP), INTENT(INOUT), OPTIONAL :: nodeCoord(:, :)
    !! node coordinates, in `xiJ` format
  END SUBROUTINE obj_GetParam
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetGlobalEdgeNumber@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Get the global edge number of a local edge
!
! Returns the global number of an edge of an element.
! This class has no implementation. The child class provides it.
! `FEDomain_` uses the mesh of dimension `nsd`.
! The mesh numbers its edges in `InitiateEdgeConnectivity`.
! Call that method on the mesh before this function.
!
! @note
! In debug builds, calling this routine on `AbstractDomain_` raises an
! error.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - global edge number
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/GetGlobalEdgeNumber_test_1.F90)
!
! See also: [[obj_GetGlobalFaceNumber]]

INTERFACE
  MODULE FUNCTION obj_GetGlobalEdgeNumber(obj, globalElement, &
                                          localEdgeNumber, &
                                          islocal) RESULT(ans)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    INTEGER(I4B), INTENT(IN) :: localEdgeNumber
    !! local edge number in the element
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is
    !! false
    INTEGER(I4B) :: ans
    !! global edge number
  END FUNCTION obj_GetGlobalEdgeNumber
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetGlobalFaceNumber@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-21
! summary: Get the global face number of a local face
!
! Returns the global number of a face of an element.
! This class has no implementation. The child class provides it.
! `FEDomain_` uses the mesh of dimension `nsd`.
!
! @note
! In debug builds, calling this routine on `AbstractDomain_` raises an
! error.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - global face number
!
! See also: [[obj_GetGlobalEdgeNumber]]

INTERFACE
  MODULE FUNCTION obj_GetGlobalFaceNumber(obj, globalElement, &
                                          localFaceNumber, &
                                          islocal) RESULT(ans)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! local face number in the element
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is
    !! false
    INTEGER(I4B) :: ans
    !! global face number
  END FUNCTION obj_GetGlobalFaceNumber
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetConnectivity@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-12
! summary: Get the connectivity of an element
!
! Writes the connectivity of an element into `ans` without allocating.
! This class has no implementation. The child class provides it.
! `FEDomain_` uses the mesh of dimension `dim`, or the mesh of dimension
! `nsd` if `dim` is absent.
!
! The argument `opt` selects the entities to return.
!
! @note
! In debug builds, calling this routine on `AbstractDomain_` raises an
! error.
! @endnote
!
! Changes:
!   - 2026-10-23: Removed the unused `entityNum` argument
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/GetConnectivity_test_1.F90)
!
! See also: [[obj_GetConnectivity]], [[obj_GetConnectivity2_]]

INTERFACE
  MODULE SUBROUTINE obj_GetConnectivity1_(obj, globalElement, ans, tsize, &
                                          opt, dim, islocal)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! connectivity, size must be at least `tsize`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written in `ans`
    CHARACTER(*), INTENT(IN), OPTIONAL :: opt
    !! `"V"` vertex nodes (default), `"E"` edges, `"F"` faces, `"C"` cell,
    !! `"A"` all
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dim
    !! dimension of the mesh: 0 points, 1 curves, 2 surfaces, 3 volumes;
    !! default is `nsd`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, the given element or node number is a local number; default is
    !! false
  END SUBROUTINE obj_GetConnectivity1_
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetConnectivity@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-14
! summary: Get all connectivities of an element
!
! Returns the cell, face, edge and node connectivity of an element.
! This class has no implementation. The child class provides it.
! `FEDomain_` uses the mesh of dimension `dim`, or the mesh of dimension
! `nsd` if `dim` is absent.
!
! @note
! In debug builds, calling this routine on `AbstractDomain_` raises an
! error.
! @endnote
!
! Changes:
!   - 2026-10-23: Removed the unused `entityNum` argument
!
! See also: [[obj_GetConnectivity1_]]

INTERFACE
  MODULE SUBROUTINE obj_GetConnectivity2_(obj, cellCon, faceCon, edgeCon, &
                                          nodeCon, tCellCon, tFaceCon, &
                                          tEdgeCon, tnodeCon, globalElement, &
                                          dim, islocal)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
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
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dim
    !! dimension of the mesh: 0 points, 1 curves, 2 surfaces, 3 volumes;
    !! default is `nsd`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, the given element or node number is a local number; default is
    !! false
  END SUBROUTINE obj_GetConnectivity2_
END INTERFACE

!----------------------------------------------------------------------------
!                                         GetTotalVertexNodes@MeshDataMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-05
! summary: Get the number of vertex nodes
!
! Returns the number of vertex nodes.
! This class has no implementation. The child class provides it.
!
! `FEDomain_` works on the mesh of dimension `dim` and counts as follows.
!
! 1. If `globalElement` is present, it counts the vertex nodes of that
!    element.
! 2. Otherwise, if `entityNum` is present, it counts the vertex nodes of
!    that entity.
! 3. Otherwise, it counts the vertex nodes of the whole mesh.
!
! @note
! In debug builds, calling this routine on `AbstractDomain_` raises an
! error.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - number of vertex nodes
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/GetTotalVertexNodes_test_1.F90)
!
! See also: [[obj_GetTotalVertexNodes2]], [[obj_GetTotalEntitiesList]],
!   [[obj_GetElemTopologyIndx]]

INTERFACE
  MODULE FUNCTION obj_GetTotalVertexNodes1(obj, globalElement, dim, &
                                           entityNum, islocal) RESULT(ans)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN), OPTIONAL :: globalElement
    !! global element number, or local element number if `islocal` is true
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dim
    !! dimension of the mesh: 0 points, 1 curves, 2 surfaces, 3 volumes;
    !! default is `nsd`
    INTEGER(I4B), INTENT(IN), OPTIONAL :: entityNum
    !! entity number of the mesh of dimension `dim`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, the given element or node number is a local number; default is
    !! false
    INTEGER(I4B) :: ans
    !! number of vertex nodes
  END FUNCTION obj_GetTotalVertexNodes1
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetTotalVertexNodes@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-05
! summary: Get the number of vertex nodes of a list of elements
!
! Returns the number of vertex nodes of a list of elements.
! This class has no implementation. The child class provides it.
! `FEDomain_` uses the mesh of dimension `dim`.
!
! @note
! In debug builds, calling this routine on `AbstractDomain_` raises an
! error.
! @endnote
!
! Changes:
!   - 2026-10-23: Removed the unused `entityNum` argument
!
! Returns:
!   ans : INTEGER(I4B) - number of vertex nodes of the elements
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/GetTotalVertexNodes_test_1.F90)
!
! See also: [[obj_GetTotalVertexNodes1]]

INTERFACE
  MODULE FUNCTION obj_GetTotalVertexNodes2(obj, globalElement, dim, &
                                           islocal) RESULT(ans)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN) :: globalElement(:)
    !! global element numbers, or local numbers if `islocal` is true
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dim
    !! dimension of the mesh: 0 points, 1 curves, 2 surfaces, 3 volumes;
    !! default is `nsd`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, the given element or node number is a local number; default is
    !! false
    INTEGER(I4B) :: ans
    !! number of vertex nodes of the elements
  END FUNCTION obj_GetTotalVertexNodes2
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetOrientation@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-14
! summary: Get the orientation flags of an element
!
! Returns the cell, face and edge orientation flags of an element.
! The method reads them from the mesh of dimension `dim`.
! The default for `dim` is `nsd`.
!
! Changes:
!   - 2026-10-23: Removed the unused `entityNum` argument
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/GetOrientation_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_GetOrientation(obj, cellOrient, faceOrient, &
                                       edgeOrient, tCellOrient, tFaceOrient, &
                                       tEdgeOrient, globalElement, dim, &
                                       islocal)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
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
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dim
    !! dimension of the mesh: 0 points, 1 curves, 2 surfaces, 3 volumes;
    !! default is `nsd`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, the given element or node number is a local number; default is
    !! false
  END SUBROUTINE obj_GetOrientation
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetElemTopoIndx@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-23
! summary: Get the topology index of an element
!
! Returns the topology index of an element.
! The method looks up the element in the mesh of dimension `dim`.
! The default for `dim` is `nsd`.
!
! The index is the position of the topology in this list: Point, Line,
! Triangle, Quadrangle, Tetrahedron, Hexahedron, Prism, Pyramid.
! A quadrangle has index 4.
!
! Changes:
!   - 2026-10-23: Removed the unused `entityNum` argument
!
! Returns:
!   ans : INTEGER(I4B) - topology index
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/GetTotalVertexNodes_test_1.F90)
!   shows `GetElemTopologyIndx` in test 4
!
! See also: [[obj_GetTotalVertexNodes1]]

INTERFACE
  MODULE FUNCTION obj_GetElemTopologyIndx(obj, globalElement, dim, &
                                          islocal) &
    RESULT(ans)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dim
    !! dimension of the mesh: 0 points, 1 curves, 2 surfaces, 3 volumes;
    !! default is `nsd`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, the given element or node number is a local number; default is
    !! false
    INTEGER(I4B) :: ans
    !! topology index
  END FUNCTION obj_GetElemTopologyIndx
END INTERFACE

!----------------------------------------------------------------------------
!                                                 isElementActive@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Returns true if an element is active
!
! Returns true if the element is active.
! The method looks up the element in the mesh of dimension `dim`.
! The default for `dim` is `nsd`.
!
! Changes:
!   - 2026-10-23: Removed the unused `entityNum` argument
!
! Returns:
!   ans : LOGICAL(LGT) - true if the element is active
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/IsNodePresent_test_1.F90)
!   shows `IsElementActive` in test 4
!
! See also: [[obj_IsElementPresent]]

INTERFACE
  MODULE FUNCTION obj_isElementActive(obj, globalElement, dim, &
                                      islocal) RESULT(ans)
    CLASS(AbstractDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dim
    !! dimension of the mesh: 0 points, 1 curves, 2 surfaces, 3 volumes;
    !! default is `nsd`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, the given element or node number is a local number; default is
    !! false
    LOGICAL(LGT) :: ans
    !! true if the element is active
  END FUNCTION obj_isElementActive
END INTERFACE

!----------------------------------------------------------------------------
!                                                   SetShowTime@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-10
! summary: Set the showTime option
!
! Sets the `showTime` option of the domain.
! The option is for child classes. No routine of `AbstractDomain_` uses it.
!
! Changes:
!   - 2026-12-20: No routine uses the option anymore. Before, the kdtree of
!     the domain used it.
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/SetShowTime_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetShowTime(obj, VALUE)
    CLASS(AbstractDomain_), INTENT(INOUT) :: obj
    !! domain object
    LOGICAL(LGT), INTENT(IN) :: VALUE
    !! new value of `showTime`
  END SUBROUTINE obj_SetShowTime
END INTERFACE

!----------------------------------------------------------------------------
!                                                     SetSparsity@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-31
! summary: Set the sparsity pattern of a matrix
!
! Sets the sparsity pattern of `mat` from the mesh of dimension `nsd`.
! The method then finishes the pattern, so `mat` is ready for use.
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/SetSparsity_test_1.F90)
!
! See also: [[obj_SetSparsity2]]

INTERFACE
  MODULE SUBROUTINE obj_SetSparsity1(obj, mat)
    CLASS(AbstractDomain_), INTENT(INOUT) :: obj
    !! domain object
    TYPE(CSRMatrix_), INTENT(INOUT) :: mat
    !! sparse matrix; receives the sparsity pattern
  END SUBROUTINE obj_SetSparsity1
END INTERFACE

!----------------------------------------------------------------------------
!                                                     SetSparsity@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-12
! summary: Set the sparsity pattern for several domains
!
! Sets the sparsity pattern of `mat` for a set of domains.
! Each domain is one physical variable.
! Block `(ivar, jvar)` of `mat` gets the node connections between
! `domains(ivar)` and `domains(jvar)`.
!
! For a `RECTANGLE` matrix, two domains give the rows and the columns.
!
! @note
! All domains must have the same `nsd`. A `RECTANGLE` matrix needs exactly
! two domains. Debug builds check this.
! @endnote
!
! Changes:
!   - 2026-10-24: Fixed the empty node to node map for one domain
!   - 2026-12-20: Debug builds check that a `RECTANGLE` matrix has two
!     domains.
!
! Examples
!
! - [test 2](|classes|AbstractDomain/examples/SetSparsity_test_2.F90)
!
! See also: [[obj_SetSparsity1]]

INTERFACE AbstractDomainSetSparsity
  MODULE SUBROUTINE obj_SetSparsity2(domains, mat)
    CLASS(AbstractDomainPointer_), INTENT(INOUT) :: domains(:)
    !! domains, one per physical variable
    TYPE(CSRMatrix_), INTENT(INOUT) :: mat
    !! sparse matrix; receives the sparsity pattern
  END SUBROUTINE obj_SetSparsity2
END INTERFACE AbstractDomainSetSparsity

!----------------------------------------------------------------------------
!                                               SetTotalMedium@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-17
! summary: Set the number of media in the elements of a mesh
!
! Sets the number of media of every element of the mesh of dimension
! `dim` to `n`.
!
! Changes:
!   - 2026-10-23: Removed the unused `entityNum` argument
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/SetTotalMedium_test_1.F90)
!
! See also: [[obj_SetMaterial]], [[obj_GetTotalMaterial]]

INTERFACE
  MODULE SUBROUTINE obj_SetTotalMedium(obj, dim, n)
    CLASS(AbstractDomain_), INTENT(INOUT) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN) :: dim
    !! dimension of the mesh: 0 points, 1 curves, 2 surfaces, 3 volumes
    INTEGER(I4B), INTENT(IN) :: n
    !! number of media of each element
  END SUBROUTINE obj_SetTotalMedium
END INTERFACE

!----------------------------------------------------------------------------
!                                                     SetMaterial@setMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-09
! summary: Set the material of a medium in an entity
!
! Sets the material of one medium for the elements of one entity.
! The entity `entityNum` belongs to the mesh of dimension `dim`.
! Call [[obj_SetTotalMedium]] first to set the number of media.
!
! See also: [[obj_SetTotalMedium]], [[obj_GetTotalMaterial]]

INTERFACE
  MODULE SUBROUTINE obj_SetMaterial(obj, dim, entityNum, &
                                    medium, material)
    CLASS(AbstractDomain_), INTENT(INOUT) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN) :: dim
    !! dimension of the mesh
    INTEGER(I4B), INTENT(IN) :: entityNum
    !! entity number in the mesh of dimension `dim`
    INTEGER(I4B), INTENT(IN) :: medium
    !! medium number, for example soil or water
    INTEGER(I4B), INTENT(IN) :: material
    !! material number of the medium
  END SUBROUTINE obj_SetMaterial
END INTERFACE

!----------------------------------------------------------------------------
!                                                     SetQuality@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Compute quality measures of the elements of a mesh
!
! Computes quality measures of the elements in the mesh of dimension `dim`,
! such as angles, edge ratio and aspect ratio. Each measure is a member of
! `QualityMeasure` in `BaseType`.
!
! The routine stores the values in the mesh. It returns the largest and the
! smallest value of each measure over the active elements.
!
! See [[AbstractMesh_:SetQuality]] for the measures that are not available
! for some element shapes.
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/SetQuality_test_1.F90)
!
! See also: [[AbstractMesh_:SetQuality]], [[obj_SetNodeCoord]]

INTERFACE
  MODULE SUBROUTINE obj_SetQuality(obj, measures, max_measures, &
                                   min_measures, dim)
    CLASS(AbstractDomain_), INTENT(INOUT) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN) :: measures(:)
    !! quality measures to compute, members of `QualityMeasure`
    REAL(DFP), INTENT(OUT) :: max_measures(:)
    !! largest value of each measure
    REAL(DFP), INTENT(OUT) :: min_measures(:)
    !! smallest value of each measure
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: dim
    !! dimension of the mesh: 0 points, 1 curves, 2 surfaces, 3 volumes;
    !! default is `nsd`
  END SUBROUTINE obj_SetQuality
END INTERFACE

!----------------------------------------------------------------------------
!                                                   SetNodeCoord@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-02-24
! summary: Set the node coordinates of the domain
!
! Sets the node coordinates of the domain from `nodeCoord`.
! By default, the new coordinates replace the current ones.
!
! If `addContribution` is true, it adds `scale * nodeCoord` to the current
! coordinates instead.
!
! Only the first `nsd` rows of each column are used.
!
! `nodeCoord` has one column for each node of the mesh of dimension `nsd`,
! in the order of [[obj_GetNodeCoord1]].
!
! The routine also sets the coordinates of the same nodes in the meshes of
! lower dimension. A node that is not in the mesh of dimension `nsd` keeps
! its coordinates.
!
! @note
! In debug builds the routine raises an error if `nodeCoord` has fewer rows
! than `nsd`, or if the number of columns is wrong.
! @endnote
!
! Changes:
!   - 2026-12-20: The routine sets the coordinates of all meshes. Before, it
!     set only a copy in the domain.
!   - 2026-12-20: `nodeCoord` can be the array from `GetNodeCoord`, with `nsd`
!     rows.
!
! Examples
!
! - [test 1](|classes|AbstractDomain/examples/SetNodeCoord_test_1.F90)
!
! See also: [[obj_GetNodeCoord1]], [[AbstractMesh_:SetNodeCoord]]

INTERFACE
  MODULE SUBROUTINE obj_SetNodeCoord(obj, nodeCoord, scale, &
                                     addContribution)
    CLASS(AbstractDomain_), INTENT(INOUT) :: obj
    !! domain object
    REAL(DFP), INTENT(IN) :: nodeCoord(:, :)
    !! node coordinates in `xiJ` format, one column per node
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! factor of `nodeCoord` when `addContribution` is true; default is 1
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! if true, adds `scale * nodeCoord` to the current values;
    !! default is false
  END SUBROUTINE obj_SetNodeCoord
END INTERFACE

!----------------------------------------------------------------------------
!                                     InitiateNodeToElements@MeshDataMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-11-04
! summary: Initiate the node to elements data of the meshes
!
! Builds the node to elements data of the meshes of the domain.
! This class has no implementation. The child class provides it.
!
! @note
! In debug builds, calling this routine on `AbstractDomain_` raises an
! error.
! @endnote
!
! See also: [[FEDomain_:InitiateNodeToElements]]

INTERFACE
  MODULE SUBROUTINE obj_InitiateNodeToElements(obj)
    CLASS(AbstractDomain_), INTENT(INOUT) :: obj
    !! domain object
  END SUBROUTINE obj_InitiateNodeToElements
END INTERFACE

!----------------------------------------------------------------------------
!                                       InitiateNodeToNodes@MeshDataMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-11-04
! summary: Initiate the node to nodes data of the meshes
!
! Builds the node to nodes data of the meshes of the domain.
! This class has no implementation. The child class provides it.
!
! @note
! In debug builds, calling this routine on `AbstractDomain_` raises an
! error.
! @endnote
!
! See also: [[FEDomain_:InitiateNodeToNodes]]

INTERFACE
  MODULE SUBROUTINE obj_InitiateNodeToNodes(obj)
    CLASS(AbstractDomain_), INTENT(INOUT) :: obj
    !! domain object
  END SUBROUTINE obj_InitiateNodeToNodes
END INTERFACE

!----------------------------------------------------------------------------
!                                  InitiateElementToElements@MeshDataMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-11-04
! summary: Initiate the element to elements data of the meshes
!
! Builds the element to elements data of the meshes of the domain.
! This class has no implementation. The child class provides it.
!
! @note
! In debug builds, calling this routine on `AbstractDomain_` raises an
! error.
! @endnote
!
! See also: [[FEDomain_:InitiateElementToElements]]

INTERFACE
  MODULE SUBROUTINE obj_InitiateElementToElements(obj)
    CLASS(AbstractDomain_), INTENT(INOUT) :: obj
    !! domain object
  END SUBROUTINE obj_InitiateElementToElements
END INTERFACE

!----------------------------------------------------------------------------
!                                      InitiateFacetElements@MeshDataMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-11-04
! summary: Initiate the facet elements of the meshes
!
! Builds the facet elements of the meshes of the domain.
! This class has no implementation. The child class provides it.
!
! @note
! In debug builds, calling this routine on `AbstractDomain_` raises an
! error.
! @endnote
!
! See also: [[FEDomain_:InitiateFacetElements]]

INTERFACE
  MODULE SUBROUTINE obj_InitiateFacetElements(obj)
    CLASS(AbstractDomain_), INTENT(INOUT) :: obj
    !! domain object
  END SUBROUTINE obj_InitiateFacetElements
END INTERFACE

!----------------------------------------------------------------------------
!                                  InitiateExtraNodeToNodes@MeshDataMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-11-04
! summary: Initiate the extra node to nodes data of the meshes
!
! Builds the extra node to nodes data of the meshes of the domain.
! This class has no implementation. The child class provides it.
!
! @note
! In debug builds, calling this routine on `AbstractDomain_` raises an
! error.
! @endnote
!
! See also: [[FEDomain_:InitiateExtraNodeToNodes]]

INTERFACE
  MODULE SUBROUTINE obj_InitiateExtraNodeToNodes(obj)
    CLASS(AbstractDomain_), INTENT(INOUT) :: obj
    !! domain object
  END SUBROUTINE obj_InitiateExtraNodeToNodes
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE AbstractDomain_Class

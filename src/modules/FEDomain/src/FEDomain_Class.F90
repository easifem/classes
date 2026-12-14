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
! summary: Finite element domain class
!
! This module defines `FEDomain_`, the finite element domain, and
! `FEDomainPointer_`, a pointer wrapper for it.

MODULE FEDomain_Class
USE AbstractDomain_Class, ONLY: AbstractDomain_
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: BoundingBox_
USE ElemData_Class, ONLY: ElemData_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP, I4B, LGT
USE HDF5File_Class, ONLY: HDF5File_
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_

IMPLICIT NONE
PRIVATE

PUBLIC :: FEDomain_
PUBLIC :: FEDomainPointer_
PUBLIC :: FEDomain_Pointer

CHARACTER(*), PARAMETER :: modName = "FEDomain_Class"

!----------------------------------------------------------------------------
!                                                                   FEDomain_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-15
! summary: Finite element domain
!
! `FEDomain_` extends `AbstractDomain_`.
! It holds one mesh for each dimension up to `nsd`, the spatial dimension.
! The mesh of a dimension contains the elements of all entities of that
! dimension.
!
! - `meshVolume`, `meshSurface`, `meshCurve` and `meshPoint` are the meshes
!   of dimension 3, 2, 1 and 0.
! - A mesh is not associated if its dimension is larger than `nsd`.
! - `mesh` points to the mesh of dimension `nsd`.
!
! See also: [[obj_Import]]

TYPE, EXTENDS(AbstractDomain_) :: FEDomain_
  PRIVATE
  CLASS(AbstractMesh_), POINTER :: meshVolume => NULL()
  !! mesh of all volume entities
  CLASS(AbstractMesh_), POINTER :: meshSurface => NULL()
  !! mesh of all surface entities
  CLASS(AbstractMesh_), POINTER :: meshCurve => NULL()
  !! mesh of all curve entities
  CLASS(AbstractMesh_), POINTER :: meshPoint => NULL()
  !! mesh of all point entities
  CLASS(AbstractMesh_), POINTER :: mesh => NULL()
  !! mesh of dimension `nsd`: `meshVolume` for `nsd = 3`,
  !! `meshSurface` for 2, `meshCurve` for 1 and `meshPoint` for 0
CONTAINS

  ! CONSTRUCTOR:
  !@ConstructorMethods

  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Deallocate the data of the domain
  FINAL :: obj_Final
  !! Finalizer, calls Deallocate

  ! IO:
  ! @IOMethods

  PROCEDURE, PUBLIC, PASS(obj) :: IMPORT => obj_Import
  !! Import the domain from a HDF5 mesh file

  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the content of the domain

  PROCEDURE, PUBLIC, PASS(obj) :: DisplayDomainInfo => &
    obj_DisplayDomainInfo
  !! Display the meta data of the domain

  ! GET:
  ! @GetMethods

  PROCEDURE, PUBLIC, PASS(obj) :: GetMeshPointer => obj_GetMeshPointer1
  !! Get a pointer to a mesh of the domain
  PROCEDURE, PASS(obj) :: GetLocalNodeNumber1 => obj_GetLocalNodeNumber1
  !! Get the local number of a global node
  PROCEDURE, PASS(obj) :: GetLocalNodeNumber2 => obj_GetLocalNodeNumber2
  !! Get the local numbers of global nodes
  PROCEDURE, PASS(obj) :: GetLocalElemNumber1 => obj_GetLocalElemNumber1
  !! Get the local numbers of global elements
  PROCEDURE, PASS(obj) :: GetLocalElemNumber2 => obj_GetLocalElemNumber2
  !! Get the local number of a global element
  PROCEDURE, PUBLIC, PASS(obj) :: GetGlobalEdgeNumber => &
    obj_GetGlobalEdgeNumber
  !! Get the global edge number of a local edge
  PROCEDURE, PUBLIC, PASS(obj) :: GetGlobalFaceNumber => &
    obj_GetGlobalFaceNumber
  !! Get the global face number of a local face
  PROCEDURE, PUBLIC, PASS(obj) :: GetElemData => obj_GetElemData
  !! Get a copy of the element data
  PROCEDURE, PUBLIC, PASS(obj) :: GetElemDataPointer => obj_GetElemDataPointer
  !! Get a pointer to the element data
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalEntitiesList => &
    obj_GetTotalEntitiesList
  !! Get the number of entities of an element

  PROCEDURE, PASS(obj) :: GetConnectivity1_ => obj_GetConnectivity1_
  !! Get the connectivity of an element

  PROCEDURE, PASS(obj) :: GetConnectivity2_ => obj_GetConnectivity2_
  !! Get all connectivities of an element

  PROCEDURE, PASS(obj) :: GetTotalVertexNodes1 => obj_GetTotalVertexNodes1
  !! Get the number of vertex nodes
  PROCEDURE, PASS(obj) :: GetTotalVertexNodes2 => obj_GetTotalVertexNodes2
  !! Get the number of vertex nodes of a list of elements

  ! SET:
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

END TYPE FEDomain_

!----------------------------------------------------------------------------
!                                                             FEDomainPointer
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-15
! summary: Pointer to a `FEDomain_`
!
! The component `ptr` points to a `FEDomain_` object.

TYPE :: FEDomainPointer_
  CLASS(FEDomain_), POINTER :: ptr => NULL()
END TYPE FEDomainPointer_

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-28
! summary: Deallocate the data of the domain
!
! Releases the data of the domain.
! It clears the data that `AbstractDomain_` holds. Then it deallocates
! each mesh and frees the mesh object.
!
! @warning
! The domain owns its meshes. Pointers from `GetMeshPointer` are invalid
! after this call.
! @endwarning
!
! Changes:
!   - 2026-10-23: Frees the mesh objects, which leaked before
!
! Examples
!
! - [test 1](|classes|FEDomain/examples/Deallocate_test_1.F90)
!
! See also: [[AbstractDomain_:DEALLOCATE]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(FEDomain_), INTENT(INOUT) :: obj
    !! domain object
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-28
! summary: Finalizer of FEDomain_
!
! Releases the data of the domain when the object goes out of scope.
! It does the same as `Deallocate`.
!
! See also: [[obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(FEDomain_), INTENT(INOUT) :: obj
    !! domain object
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                        FEDomain_Pointer@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-28
! summary: Get a pointer to a new domain
!
! Allocates a new `FEDomain_`, initiates it from the mesh file, and
! returns a pointer to it.
!
! @note
! The caller owns the new domain. Call `Deallocate` on it, then
! `DEALLOCATE` the pointer.
! @endnote
!
! Returns:
!   ans : `CLASS(FEDomain_)`, pointer - pointer to the new domain
!
! Examples
!
! - [test 1](|classes|FEDomain/examples/FEDomain_Pointer_test_1.F90)

INTERFACE FEDomain_Pointer
  MODULE FUNCTION obj_Constructor_1(hdf5, group) RESULT(ans)
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! mesh file, open with read access
    CHARACTER(*), INTENT(IN) :: group
    !! group in the mesh file
    CLASS(FEDomain_), POINTER :: ans
    !! pointer to the new domain
  END FUNCTION obj_Constructor_1
END INTERFACE FEDomain_Pointer

!----------------------------------------------------------------------------
!                                                           Import@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-28
! summary: Import the domain from a HDF5 mesh file
!
! Imports the domain from the group `group` of the mesh file `hdf5`.
!
! 1. It reads the meta data of the domain.
! 2. It reads the volume mesh if `nsd` is 3.
! 3. It reads the surface mesh if `nsd` is greater than 1.
! 4. It reads the curve mesh if `nsd` is at least 1.
! 5. It always reads the point mesh.
! 6. It makes `obj%mesh` point to the mesh of dimension `nsd`.
!
! Examples
!
! - [test 1](|classes|FEDomain/examples/Import_test_1.F90)
! - [test 2](|classes|FEDomain/examples/Import_test_2.F90)
!   with a 3D domain
!
! See also: [[AbstractDomain_:IMPORT]]

INTERFACE
  MODULE SUBROUTINE obj_Import(obj, hdf5, group)
    CLASS(FEDomain_), INTENT(INOUT) :: obj
    !! domain object
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! mesh file, open with read access
    CHARACTER(*), INTENT(IN) :: group
    !! group in the mesh file
  END SUBROUTINE obj_Import
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-20
! summary: Display the content of the domain
!
! Displays the meta data of the domain. It prints `msg` first.
! Then it reports each of the volume, surface, curve and point meshes.
! For each one it tells whether the mesh exists. It prints the mesh info
! if the mesh exists.
!
! If the domain is not initiated, it displays the meta data and nothing
! else.
!
! Examples
!
! - [test 1](|classes|FEDomain/examples/Display_test_1.F90)
!
! See also: [[obj_DisplayDomainInfo]]

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(FEDomain_), INTENT(INOUT) :: obj
    !! domain object
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed first
    INTEGER(I4B), INTENT(IN), OPTIONAL :: unitno
    !! unit number of the output; default is stdout
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                               DisplayDomainInfo@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-20
! summary: Display the meta data of the domain
!
! Displays the meta data of the domain, then the info of the mesh that
! `obj%mesh` points to. It prints `msg` first.
!
! See also: [[obj_Display]]

INTERFACE
  MODULE SUBROUTINE obj_DisplayDomainInfo(obj, msg, unitno)
    CLASS(FEDomain_), INTENT(INOUT) :: obj
    !! domain object
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed first
    INTEGER(I4B), INTENT(IN), OPTIONAL :: unitno
    !! unit number of the output; default is stdout
  END SUBROUTINE obj_DisplayDomainInfo
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetMeshPointer@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-23
! summary: Get a pointer to a mesh of the domain
!
! Returns a pointer to the mesh of dimension `dim`.
! If `dim` is absent, it returns the mesh of dimension `nsd`.
!
! The domain keeps one mesh for each dimension.
! That mesh holds all entities of the dimension.
! The pointer is not associated if the domain has no such mesh.
!
! @note
! The domain owns the meshes. Do not deallocate the pointer. It becomes
! invalid after `Deallocate`.
! @endnote
!
! Changes:
!   - 2026-10-23: Removed the unused `entityNum`, `globalElement` and
!     `islocal` arguments
!
! Returns:
!   ans : `CLASS(AbstractMesh_)`, pointer - pointer to the mesh
!
! Examples
!
! - [test 1](|classes|FEDomain/examples/GetMeshPointer_test_1.F90)
! - [test 2](|classes|FEDomain/examples/Import_test_2.F90)
!   with a 3D domain

INTERFACE
  MODULE FUNCTION obj_GetMeshPointer1(obj, dim) RESULT(ans)
    CLASS(FEDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dim
    !! dimension of the mesh: 0 points, 1 curves, 2 surfaces, 3 volumes;
    !! default is `nsd`
    CLASS(AbstractMesh_), POINTER :: ans
    !! pointer to the mesh
  END FUNCTION obj_GetMeshPointer1
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetLocalNodeNumber@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Get the local number of a global node
!
! Returns the local node number of a global node number.
! It asks the mesh that `obj%mesh` points to, which is the mesh of
! dimension `nsd`.
! If `islocal` is true, the mesh returns `globalNode` unchanged.
!
! Returns:
!   ans : INTEGER(I4B) - local node number
!
! Examples
!
! - [test 1](|classes|FEDomain/examples/GetLocalNodeNumber_test_1.F90)
!
! See also: [[AbstractDomain_:GetLocalNodeNumber]],
! [[obj_GetLocalNodeNumber2]]

INTERFACE
  MODULE FUNCTION obj_GetLocalNodeNumber1(obj, globalNode, islocal) &
    RESULT(ans)
    CLASS(FEDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! global node number, or local node number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalNode` already holds a local number and the mesh
    !! returns it unchanged. Default is false.
    INTEGER(I4B) :: ans
    !! local node number
  END FUNCTION obj_GetLocalNodeNumber1
END INTERFACE

!----------------------------------------------------------------------------
!                                              getLocalNodeNumber@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Get the local numbers of global nodes
!
! Returns the local node numbers of a list of global node numbers.
! It asks the mesh that `obj%mesh` points to, which is the mesh of
! dimension `nsd`.
! If `islocal` is true, the mesh returns `globalNode` unchanged.
!
! Returns:
!   `ans(SIZE(globalNode))` : INTEGER(I4B) - local node numbers
!
! See also: [[obj_GetLocalNodeNumber1]]

INTERFACE
  MODULE FUNCTION obj_GetLocalNodeNumber2(obj, globalNode, islocal) &
    RESULT(ans)
    CLASS(FEDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! global node numbers, or local node numbers if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalNode` already holds local numbers and the mesh
    !! returns them unchanged. Default is false.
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
! Returns the local element numbers of a list of global element numbers.
! It asks the mesh that `obj%mesh` points to, which is the mesh of
! dimension `nsd`.
! If `islocal` is true, the mesh returns `globalElement` unchanged.
!
! Returns:
!   `ans(SIZE(globalElement))` : INTEGER(I4B) - local element numbers
!
! See also: [[AbstractDomain_:GetLocalElemNumber]]

INTERFACE
  MODULE FUNCTION obj_GetLocalElemNumber1(obj, globalElement, islocal) &
    RESULT(ans)
    CLASS(FEDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN) :: globalElement(:)
    !! global element numbers, or local element numbers if `islocal` is
    !! true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` already holds local numbers and the mesh
    !! returns them unchanged. Default is false.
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
! Returns the local element number of a global element number.
! It asks the mesh that `obj%mesh` points to, which is the mesh of
! dimension `nsd`.
!
! If `islocal` is true, the mesh returns `globalElement` unchanged.
! Otherwise, in debug builds, the mesh raises an error when the element
! is not in the mesh.
!
! Returns:
!   ans : INTEGER(I4B) - local element number
!
! See also: [[AbstractDomain_:GetLocalElemNumber]],
! [[obj_GetLocalElemNumber1]]

INTERFACE
  MODULE FUNCTION obj_GetLocalElemNumber2(obj, globalElement, islocal) &
    RESULT(ans)
    CLASS(FEDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is
    !! true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` already holds a local number and the mesh
    !! returns it unchanged. Default is false.
    INTEGER(I4B) :: ans
    !! local element number
  END FUNCTION obj_GetLocalElemNumber2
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
! It asks the mesh that `obj%mesh` points to, which is the mesh of
! dimension `nsd`.
!
! @note
! Call `InitiateEdgeConnectivity` on the mesh first to number the edges.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - global edge number
!
! Examples
!
! - [test 1](|classes|FEDomain/examples/GetGlobalFaceNumber_test_1.F90)
!   also checks the edge numbers
!
! See also: [[AbstractDomain_:GetGlobalEdgeNumber]]

INTERFACE
  MODULE FUNCTION obj_GetGlobalEdgeNumber(obj, globalElement, &
                                          localEdgeNumber, &
                                          islocal) RESULT(ans)
    CLASS(FEDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is
    !! true
    INTEGER(I4B), INTENT(IN) :: localEdgeNumber
    !! local edge number in the element
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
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
! Returns the global face number of a face of an element.
! The argument `localFaceNumber` selects the face in the element.
! It asks the mesh that `obj%mesh` points to, which is the mesh of
! dimension `nsd`.
!
! Returns:
!   ans : INTEGER(I4B) - global face number
!
! Examples
!
! - [test 1](|classes|FEDomain/examples/GetGlobalFaceNumber_test_1.F90)
!
! See also: [[AbstractDomain_:GetGlobalFaceNumber]],
! [[obj_GetGlobalEdgeNumber]]

INTERFACE
  MODULE FUNCTION obj_GetGlobalFaceNumber(obj, globalElement, &
                                          localFaceNumber, &
                                          islocal) RESULT(ans)
    CLASS(FEDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is
    !! true
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! local face number in the element
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
    INTEGER(I4B) :: ans
    !! global face number
  END FUNCTION obj_GetGlobalFaceNumber
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetElemDataPointer@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-18
! summary: Get a copy of the element data
!
! Copies the data of an element into `elemdata`.
! It asks the mesh that `obj%mesh` points to, which is the mesh of
! dimension `nsd`.
!
! Examples
!
! - [test 1](|classes|FEDomain/examples/GetElemData_test_1.F90)
!
! See also: [[AbstractDomain_:GetElemData]],
! [[obj_GetElemDataPointer]]

INTERFACE
  MODULE SUBROUTINE obj_GetElemData(obj, elemdata, globalElement, islocal)
    CLASS(FEDomain_), INTENT(IN) :: obj
    !! domain object
    TYPE(ElemData_), INTENT(INOUT) :: elemdata
    !! copy of the element data
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is
    !! true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
  END SUBROUTINE obj_GetElemData
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetElemDataPointer@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-18
! summary: Get a pointer to the element data
!
! Returns a pointer to the data of an element.
! It asks the mesh that `obj%mesh` points to, which is the mesh of
! dimension `nsd`.
!
! @note
! The pointer refers to the data in the mesh. It does not copy the data.
! @endnote
!
! Returns:
!   ans : `TYPE(ElemData_)`, pointer - pointer to the element data
!
! Examples
!
! - [test 1](|classes|FEDomain/examples/GetElemData_test_1.F90)
!   also checks the pointer
!
! See also: [[AbstractDomain_:GetElemDataPointer]],
! [[obj_GetElemData]]

INTERFACE
  MODULE FUNCTION obj_GetElemDataPointer(obj, globalElement, islocal) &
    RESULT(ans)
    CLASS(FEDomain_), TARGET, INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is
    !! true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
    TYPE(ElemData_), POINTER :: ans
    !! pointer to the element data
  END FUNCTION obj_GetElemDataPointer
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetTotalEntitiesList@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-23
! summary: Get the number of entities of an element
!
! Returns the number of nodes, edges and faces of an element.
! The fourth entry is the number of cells, which is always 1.
! It asks the mesh that `obj%mesh` points to, which is the mesh of
! dimension `nsd`.
!
! Returns:
!   `ans(4)` : INTEGER(I4B) - nodes, edges, faces, cells (always 1)
!
! Examples
!
! - [test 1](|classes|FEDomain/examples/GetTotalVertexNodes_test_1.F90)
!   also checks this function
!
! See also: [[AbstractDomain_:GetTotalEntitiesList]]

INTERFACE
  MODULE FUNCTION obj_GetTotalEntitiesList(obj, globalElement, islocal) &
    RESULT(ans)
    CLASS(FEDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is
    !! true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
    INTEGER(I4B) :: ans(4)
    !! nodes, edges, faces and cells; the number of cells is always 1
  END FUNCTION obj_GetTotalEntitiesList
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetConnectivity@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-12
! summary: Get the connectivity of an element
!
! Writes the connectivity of an element into `ans`.
! It uses the mesh of dimension `dim`, or of dimension `nsd` if `dim` is
! absent. The array `ans` is not allocated here, so it must be big enough.
! The argument `tsize` returns the number of entries written.
!
! @note
! The routine does nothing if `dim` is outside the range 0 to 3.
! @endnote
!
! Changes:
!   - 2026-10-23: Removed the unused `entityNum` argument
!
! Examples
!
! - [test 1](|classes|FEDomain/examples/GetConnectivity_test_1.F90)
! - [test 2](|classes|FEDomain/examples/GetConnectivity_test_2.F90)
!   with `dim = 0`
!
! See also: [[AbstractDomain_:GetConnectivity_]],
! [[obj_GetConnectivity2_]]

INTERFACE
  MODULE SUBROUTINE obj_GetConnectivity1_(obj, globalElement, ans, tsize, &
                                          opt, dim, islocal)
    CLASS(FEDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is
    !! true
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! connectivity, size must be at least `tsize`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written
    CHARACTER(*), INTENT(IN), OPTIONAL :: opt
    !! connectivity: V vertex (default), E edges, F faces, C cell, A all
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dim
    !! dimension of the mesh: 0 points, 1 curves, 2 surfaces, 3 volumes;
    !! default is nsd
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
  END SUBROUTINE obj_GetConnectivity1_
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetConnectivity@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-14
! summary: Get all connectivities of an element
!
! Writes the cell, face, edge and node connectivity of an element into
! `cellCon`, `faceCon`, `edgeCon` and `nodeCon`.
! It uses the mesh of dimension `dim`, or of dimension `nsd` if `dim` is
! absent. The arrays are not allocated here, so they must be big enough.
! The arguments `tCellCon`, `tFaceCon`, `tEdgeCon` and `tnodeCon` return
! the number of entries written in each array.
!
! @note
! The routine does nothing if `dim` is outside the range 0 to 3.
! @endnote
!
! Changes:
!   - 2026-10-23: Removed the unused `entityNum` argument
!
! Examples
!
! - [test 2](|classes|FEDomain/examples/GetConnectivity_test_2.F90)
!
! See also: [[AbstractDomain_:GetConnectivity_]],
! [[obj_GetConnectivity1_]]

INTERFACE
  MODULE SUBROUTINE obj_GetConnectivity2_(obj, cellCon, faceCon, edgeCon, &
                                          nodeCon, tCellCon, tFaceCon, &
                                          tEdgeCon, tnodeCon, globalElement, &
                                          dim, islocal)
    CLASS(FEDomain_), INTENT(IN) :: obj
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
    !! global element number, or local element number if `islocal` is
    !! true
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dim
    !! dimension of the mesh: 0 points, 1 curves, 2 surfaces, 3 volumes;
    !! default is nsd
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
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
! It uses the mesh of dimension `dim`, or of dimension `nsd` if `dim` is
! absent. The result depends on the optional arguments.
!
! 1. If `globalElement` is present, it counts the vertex nodes of that
!    element.
! 2. Else, if `entityNum` is present, it counts the vertex nodes of that
!    entity.
! 3. Otherwise, it counts the vertex nodes of the whole mesh.
!
! Returns:
!   ans : INTEGER(I4B) - number of vertex nodes
!
! Examples
!
! - [test 1](|classes|FEDomain/examples/GetTotalVertexNodes_test_1.F90)
! - [test 2](|classes|FEDomain/examples/GetTotalVertexNodes_test_2.F90)
!   with `entityNum` and `islocal`
!
! See also: [[AbstractDomain_:GetTotalVertexNodes]],
! [[obj_GetTotalVertexNodes2]]

INTERFACE
  MODULE FUNCTION obj_GetTotalVertexNodes1(obj, globalElement, dim, &
                                           entityNum, islocal) RESULT(ans)
    CLASS(FEDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN), OPTIONAL :: globalElement
    !! global element number, or local element number if `islocal` is
    !! true
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dim
    !! dimension of the mesh: 0 points, 1 curves, 2 surfaces, 3 volumes;
    !! default is nsd
    INTEGER(I4B), INTENT(IN), OPTIONAL :: entityNum
    !! entity number of the mesh of dimension `dim`; ignored if
    !! `globalElement` is present
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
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
! It uses the mesh of dimension `dim`, or of dimension `nsd` if `dim` is
! absent.
!
! Changes:
!   - 2026-10-23: Removed the unused `entityNum` argument
!
! Returns:
!   ans : INTEGER(I4B) - number of vertex nodes of the elements
!
! Examples
!
! - [test 1](|classes|FEDomain/examples/GetTotalVertexNodes_test_1.F90)
! - [test 2](|classes|FEDomain/examples/GetTotalVertexNodes_test_2.F90)
!   with `islocal`
!
! See also: [[AbstractDomain_:GetTotalVertexNodes]],
! [[obj_GetTotalVertexNodes1]]

INTERFACE
  MODULE FUNCTION obj_GetTotalVertexNodes2(obj, globalElement, dim, &
                                           islocal) RESULT(ans)
    CLASS(FEDomain_), INTENT(IN) :: obj
    !! domain object
    INTEGER(I4B), INTENT(IN) :: globalElement(:)
    !! global element numbers, or local element numbers if `islocal` is
    !! true
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dim
    !! dimension of the mesh: 0 points, 1 curves, 2 surfaces, 3 volumes;
    !! default is nsd
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
    INTEGER(I4B) :: ans
    !! number of vertex nodes of the elements
  END FUNCTION obj_GetTotalVertexNodes2
END INTERFACE

!----------------------------------------------------------------------------
!                                     InitiateNodeToElements@MeshDataMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-11-04
! summary: Initiate the node to elements data of the meshes
!
! Builds the node to elements data of every mesh of the domain.
! This is the list of elements that contain each node.
! It visits the volume, surface, curve and point meshes in that order.
! It skips a mesh that is not associated.
!
! Examples
!
! - [test 1](|classes|FEDomain/examples/InitiateNodeToElements_test_1.F90)
!
! See also: [[AbstractDomain_:InitiateNodeToElements]]

INTERFACE
  MODULE SUBROUTINE obj_InitiateNodeToElements(obj)
    CLASS(FEDomain_), INTENT(INOUT) :: obj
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
! Builds the node to nodes data of every mesh of the domain.
! This is the list of nodes connected to each node.
! It visits the volume, surface, curve and point meshes in that order.
! It skips a mesh that is not associated.
!
! Examples
!
! - [test 1](|classes|FEDomain/examples/InitiateNodeToNodes_test_1.F90)
!
! See also: [[AbstractDomain_:InitiateNodeToNodes]]

INTERFACE
  MODULE SUBROUTINE obj_InitiateNodeToNodes(obj)
    CLASS(FEDomain_), INTENT(INOUT) :: obj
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
! Builds the element to elements data of every mesh of the domain.
! This is the list of neighbour elements of each element.
! It visits the volume, surface, curve and point meshes in that order.
! It skips a mesh that is not associated.
!
! Examples
!
! - [test 1](|classes|FEDomain/examples/InitiateElementToElements_test_1.F90)
!
! See also: [[AbstractDomain_:InitiateElementToElements]]

INTERFACE
  MODULE SUBROUTINE obj_InitiateElementToElements(obj)
    CLASS(FEDomain_), INTENT(INOUT) :: obj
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
! Builds the facet elements of every mesh of the domain.
! It visits the volume, surface, curve and point meshes in that order.
! It skips a mesh that is not associated.
!
! Examples
!
! - [test 1](|classes|FEDomain/examples/InitiateFacetElements_test_1.F90)
!   shows that the curve mesh gets no facet data
!
! See also: [[AbstractDomain_:InitiateFacetElements]]

INTERFACE
  MODULE SUBROUTINE obj_InitiateFacetElements(obj)
    CLASS(FEDomain_), INTENT(INOUT) :: obj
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
! Builds the extra node to nodes data of every mesh of the domain.
! It visits the volume, surface, curve and point meshes in that order.
! It skips a mesh that is not associated.
!
! Examples
!
! - [test 1](|classes|FEDomain/examples/InitiateExtraNodeToNodes_test_1.F90)
!
! See also: [[AbstractDomain_:InitiateExtraNodeToNodes]]

INTERFACE
  MODULE SUBROUTINE obj_InitiateExtraNodeToNodes(obj)
    CLASS(FEDomain_), INTENT(INOUT) :: obj
    !! domain object
  END SUBROUTINE obj_InitiateExtraNodeToNodes
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE FEDomain_Class

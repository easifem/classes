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

MODULE Elemdata_Class
USE BaseType, ONLY: TypeRefelemOpt
USE BaseType, ONLY: elemopt => TypeElemNameOpt
USE BaseType, ONLY: TypeMeshOpt
USE Display_Method, ONLY: Display
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B, INT8, LGT
USE IntegerUtility, ONLY: OPERATOR(.IN.)
USE InterpolationUtility, ONLY: GetTotalInDOF
USE ReallocateUtility, ONLY: Reallocate
USE ReferenceElement_Method, ONLY: ElementName
USE ReferenceElement_Method, ONLY: ElementOrder
USE ReferenceElement_Method, ONLY: ElementTopology
USE ReferenceElement_Method, ONLY: GetEdgeConnectivity
USE ReferenceElement_Method, ONLY: GetElementIndex
USE ReferenceElement_Method, ONLY: GetFaceElemType
USE ReferenceElement_Method, ONLY: RefElemGetGeoParam
USE ReferenceQuadrangle_Method, ONLY: FaceShapeMetaData_Quadrangle
USE ReferenceTriangle_Method, ONLY: FaceShapeMetaData_Triangle
USE SortUtility, ONLY: Sort
IMPLICIT NONE

PRIVATE

PUBLIC :: Elemdata_
PUBLIC :: ElemdataPointer_
PUBLIC :: Display
PUBLIC :: TypeElemdataOpt
PUBLIC :: Elemdata_Set
PUBLIC :: Elemdata_Pointer
PUBLIC :: Elemdata_Deallocate
PUBLIC :: Elemdata_Display
PUBLIC :: Elemdata_lt
PUBLIC :: Elemdata_eq
PUBLIC :: Elemdata_SetID
PUBLIC :: Elemdata_Copy
PUBLIC :: Elemdata_GetGlobalFaceCon
PUBLIC :: Elemdata_SetTotalMedium
PUBLIC :: ASSIGNMENT(=)
PUBLIC :: Elemdata_GetConnectivity
PUBLIC :: Elemdata_GetConnectivity2
PUBLIC :: Elemdata_GetTotalEntities
PUBLIC :: Elemdata_GetVertex
PUBLIC :: Elemdata_GetEdge
PUBLIC :: Elemdata_GetFace
PUBLIC :: Elemdata_GetCell
PUBLIC :: Elemdata_GetTotalEdgeDOF
PUBLIC :: Elemdata_GetTotalFaceDOF
PUBLIC :: Elemdata_GetTotalCellDOF
PUBLIC :: Elemdata_GetElementToElements
PUBLIC :: Elemdata_GetEdgeConnectivity
PUBLIC :: Elemdata_isActive
PUBLIC :: Elemdata_globalElemNum
PUBLIC :: Elemdata_localElemNum
PUBLIC :: Elemdata_elementType
PUBLIC :: Elemdata_name
PUBLIC :: Elemdata_topoName
PUBLIC :: Elemdata_topoIndx
PUBLIC :: Elemdata_meshID
PUBLIC :: Elemdata_GetTotalMaterial
PUBLIC :: Elemdata_GetTotalGlobalNodes
PUBLIC :: Elemdata_GetTotalGlobalVertexNodes
PUBLIC :: Elemdata_GetTotalGlobalEdges
PUBLIC :: Elemdata_GetTotalEdgeOrient
PUBLIC :: Elemdata_GetTotalGlobalFaces
PUBLIC :: Elemdata_GetTotalFaceOrient
PUBLIC :: Elemdata_GetTotalGlobalElements
PUBLIC :: Elemdata_GetTotalBoundaryData
PUBLIC :: Elemdata_GetMaterial
PUBLIC :: Elemdata_GetGlobalNodes
PUBLIC :: Elemdata_GetGlobalEdges
PUBLIC :: Elemdata_GetEdgeOrient
PUBLIC :: Elemdata_GetGlobalFaces
PUBLIC :: Elemdata_GetFaceOrient
PUBLIC :: Elemdata_GetGlobalElements
PUBLIC :: Elemdata_GetBoundaryData
PUBLIC :: Elemdata_GetGlobalNodesPointer
PUBLIC :: Elemdata_GetOrientation
PUBLIC :: Elemdata_IsBoundaryElement
PUBLIC :: Elemdata_FindFace
PUBLIC :: Elemdata_FindEdge
PUBLIC :: Elemdata_GetGlobalFaceNumber
PUBLIC :: Elemdata_GetGlobalEdgeNumber
PUBLIC :: Elemdata_Order
PUBLIC :: Elemdata_GetCellOrient

INTEGER(I4B), PARAMETER, PUBLIC :: INTERNAL_ELEMENT = 1
INTEGER(I4B), PARAMETER, PUBLIC :: BOUNDARY_ELEMENT = -1
INTEGER(I4B), PARAMETER, PUBLIC :: DOMAIN_BOUNDARY_ELEMENT = -2
INTEGER(I4B), PARAMETER, PUBLIC :: GHOST_ELEMENT = -4

CHARACTER(*), PARAMETER :: modName = "Elemdata_Class"

INTERFACE Display
  MODULE PROCEDURE Elemdata_Display
END INTERFACE Display

INTERFACE ASSIGNMENT(=)
  MODULE PROCEDURE Elemdata_Copy
END INTERFACE

INTERFACE Elemdata_GetElementToElements
  MODULE PROCEDURE Elemdata_GetElementToElements1, &
    Elemdata_GetElementToElements2
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Elemdata_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-26
! summary: Data type for storing element data

TYPE :: Elemdata_
  LOGICAL(LGT) :: isActive = .TRUE.
  !! Is element in active stage
  INTEGER(I4B) :: globalElemNum = 0_I4B
  !! global element number
  !! cell connectivity number
  INTEGER(I4B) :: localElemNum = 0_I4B
  !! local element number
  INTEGER(I4B) :: elementType = INTERNAL_ELEMENT
  !! `BOUNDARY_ELEMENT` if the element contains a boundary node.
  !! `INTERNAL_ELEMENT` if it contains none.
  !! TODO - Change `elementType` to Int8
  INTEGER(I4B) :: name = 0
  !! This is name of the element
  !! It can be Triangle, Triangle3, Triangle6, etc.
  !! Quadrangle, Quadrangle4, Quadrangle8, etc.
  INTEGER(I4B) :: topoName = 0
  !! topology name of the element
  !! Point, Line, Triangle, Quadrangle, Hexahedron, Tetrahedron
  !! Prism, Pyramid
  INTEGER(I4B) :: meshID = 0
  !! ID of mesh to which the element belong
  !! This is a gmsh concept
  !! TODO - Change `elementType` to Int8
  INTEGER(INT8), ALLOCATABLE :: material(:)
  !! materials mapped to the mesh.
  !! `material(1)` is the material id of medium 1.
  !! `material(2)` is the material id of medium 2.
  !!
  !! ...
  !!
  !! For example, soil is a porous medium with n = 1.
  !! Fluid is a medium with n = 2.
  !! Then `material(1)` gives the type of soil: clay, sand, silt.
  !! And `material(2)` gives the type of fluid: water, oil, air.
  !! TODO - Change material to Int8
  INTEGER(I4B), ALLOCATABLE :: globalNodes(:)
  !! nodes contained in the element, connectivity
  !! Vertex connectivity
  INTEGER(I4B), ALLOCATABLE :: globalEdges(:)
  !! Edge connectivity
  !! 3D elements define edges; other elements leave it empty
  INTEGER(INT8), ALLOCATABLE :: edgeOrient(:)
  !! Orientation of edge
  INTEGER(I4B), ALLOCATABLE :: globalFaces(:)
  !! Face connectivity
  INTEGER(INT8), ALLOCATABLE :: faceOrient(:, :)
  !! Orientation of face
  INTEGER(I4B), ALLOCATABLE :: globalElements(:)
  !! Data about the elements around an element.
  !! Let `globalElem1`, `globalElem2`, `globalElem3` surround a local
  !! element `ielem`. Its global element number is `globalElem`.
  !! Then
  !! - `globalElements([1,2,3])` holds `globalElem1`, `pFace`, `nFace`
  !! - `globalElements([4,5,6])` holds `globalElem2`, `pFace`, `nFace`
  !! - `globalElements([7,8,9])` holds `globalElem3`, `pFace`, `nFace`.
  !!
  !! Here, `pFace` is the local facet number of the parent element
  !! `globalElem`.
  !! It touches the facet `nFace` of the neighbour element.
  !! All element numbers are global element numbers.
  INTEGER(I4B), ALLOCATABLE :: boundaryData(:)
  !! If `iel` is a boundary element, `boundaryData` holds
  !! the local facet numbers of `iel` that lie on the mesh boundary.
  !! An element with a boundary node counts as a boundary element.
  !! A boundary element may have no boundary face.
  !! Then `boundaryData` has zero size.
END TYPE Elemdata_

!----------------------------------------------------------------------------
!                                                           ElemdataPointer_
!----------------------------------------------------------------------------

TYPE ElemdataPointer_
  CLASS(Elemdata_), POINTER :: ptr => NULL()
END TYPE ElemdataPointer_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-03-07
! summary:  List of element data type

TYPE ElemdataOpt_
  INTEGER(I4B) :: internal = INTERNAL_ELEMENT
  INTEGER(I4B) :: boundary = BOUNDARY_ELEMENT
  INTEGER(I4B) :: domainBoundary = DOMAIN_BOUNDARY_ELEMENT
  INTEGER(I4B) :: ghost = GHOST_ELEMENT
END TYPE ElemdataOpt_

TYPE(ElemdataOpt_), PARAMETER :: TypeElemdataOpt = ElemdataOpt_()

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

CONTAINS

!----------------------------------------------------------------------------
!                                                                     Copy
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:   2024-01-31
! summary: Copies the data of one element into another
!
! Copies every scalar component from `obj2` to `obj1`.
! It copies an array component when `obj2` has allocated it.
! Otherwise, the array in `obj1` stays as it is.
!
! This routine is also available as the assignment `obj1 = obj2`.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_Copy_test_1.F90)

SUBROUTINE Elemdata_Copy(obj1, obj2)
  TYPE(Elemdata_), INTENT(INOUT) :: obj1
  !! target element data
  TYPE(Elemdata_), INTENT(IN) :: obj2
  !! source element data

  obj1%isActive = obj2%isActive
  obj1%globalElemNum = obj2%globalElemNum
  obj1%localElemNum = obj2%localElemNum
  obj1%elementType = obj2%elementType
  obj1%name = obj2%name
  obj1%topoName = obj2%topoName
  obj1%meshID = obj2%meshID

  IF (ALLOCATED(obj2%material)) obj1%material = obj2%material
  IF (ALLOCATED(obj2%globalNodes)) obj1%globalNodes = obj2%globalNodes
  IF (ALLOCATED(obj2%globalEdges)) obj1%globalEdges = obj2%globalEdges
  IF (ALLOCATED(obj2%edgeOrient)) obj1%edgeOrient = obj2%edgeOrient
  IF (ALLOCATED(obj2%globalFaces)) obj1%globalFaces = obj2%globalFaces
  IF (ALLOCATED(obj2%faceOrient)) obj1%faceOrient = obj2%faceOrient
  IF (ALLOCATED(obj2%globalElements)) obj1%globalElements  &
    & = obj2%globalElements
  IF (ALLOCATED(obj2%boundaryData)) obj1%boundaryData&
    & = obj2%boundaryData

END SUBROUTINE Elemdata_Copy

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-26
! summary: Displays the data of one element
!
! Prints `msg`, then the scalar components of `obj`.
! For each array component, it prints a flag that tells if the array has
! memory.
! It prints the array itself when the flag is true.
!
! This routine is also available as the generic `Display`.

SUBROUTINE Elemdata_Display(obj, msg, unitno)
  TYPE(Elemdata_), INTENT(IN) :: obj
  !! element data to display
  CHARACTER(*), INTENT(IN) :: msg
  !! message printed first
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
  !! unit number of the output; the default is the standard output
  LOGICAL(LGT) :: abool

  CALL Display(TRIM(msg), unitno=unitno)
  CALL Display(obj%isActive, msg="isActive: ", unitno=unitno)
  CALL Display(obj%globalElemNum, msg="globalElemNum: ", unitno=unitno)
  CALL Display(obj%localElemNum, msg="localElemNum: ", unitno=unitno)
  CALL Display(Elemdata_ElemType2String(obj%elementType), "elementType: ",  &
    & unitno = unitno)
  CALL Display(ElementName(obj%name), "elementName: ", unitno=unitno)
  CALL Display(ElementName(obj%topoName), "topology: ", unitno=unitno)

  ! display material if it is allocated
  abool = ALLOCATED(obj%material)
  CALL Display(abool, "material ALLOCATED: ", unitno=unitno)
  IF (abool) THEN
    CALL Display(obj%material, msg="material: ", unitno=unitno)
  END IF

  ! globalNodes
  abool = ALLOCATED(obj%globalNodes)
  CALL Display(abool, "globalNodes ALLOCATED: ", unitno=unitno)
  IF (abool) THEN
    CALL Display(obj%globalNodes, msg="globalNodes: ", unitno=unitno)
  END IF

  ! globalEdges
  abool = ALLOCATED(obj%globalEdges)
  CALL Display(abool, "globalEdges ALLOCATED: ", unitno=unitno)
  IF (abool) THEN
    CALL Display(obj%globalEdges, msg="globalEdges: ", unitno=unitno)
  END IF

  abool = ALLOCATED(obj%edgeOrient)
  CALL Display(abool, "edgeOrient ALLOCATED: ", unitno=unitno)
  IF (abool) THEN
    CALL Display(obj%edgeOrient, msg="edgeOrient: ", unitno=unitno)
  END IF

  ! globalFaces
  abool = ALLOCATED(obj%globalFaces)
  CALL Display(abool, "globalFaces ALLOCATED: ", unitno=unitno)
  IF (abool) THEN
    CALL Display(obj%globalFaces, msg="globalFaces: ", unitno=unitno)
  END IF

  abool = ALLOCATED(obj%faceOrient)
  CALL Display(abool, "faceOrient ALLOCATED: ", unitno=unitno)
  IF (abool) THEN
    CALL Display(obj%faceOrient, msg="faceOrient: ", unitno=unitno)
  END IF

  ! globalElements
  abool = ALLOCATED(obj%globalElements)
  CALL Display(abool, "globalElements ALLOCATED: ", unitno=unitno)
  IF (abool) THEN
    CALL Display(obj%globalElements, msg="globalElements: ", &
    & unitno = unitno, full = .TRUE.)
  END IF

  ! boundaryData
  abool = ALLOCATED(obj%boundaryData)
  CALL Display(abool, "boundaryData ALLOCATED: ", unitno=unitno)
  IF (abool) THEN
    CALL Display(obj%boundaryData, msg="boundaryData: ", unitno=unitno)
  END IF
END SUBROUTINE Elemdata_Display

!----------------------------------------------------------------------------
!                                                   Elemdata_ElemType2String
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-01-29
! summary: Converts an element type code to its name
!
! Returns the name of the constant that has the value `elementType`.
! For example, `BOUNDARY_ELEMENT` gives `"BOUNDARY_ELEMENT"`.
! A value that matches no constant gives `"NONE"`.

FUNCTION Elemdata_ElemType2String(elementType) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: elementType
  !! one of `INTERNAL_ELEMENT`, `BOUNDARY_ELEMENT`,
  !! `DOMAIN_BOUNDARY_ELEMENT` or `GHOST_ELEMENT`
  CHARACTER(:), ALLOCATABLE :: ans
  !! name of the element type
  SELECT CASE (elementType)
  CASE (INTERNAL_ELEMENT)
    ans = "INTERNAL_ELEMENT"
  CASE (BOUNDARY_ELEMENT)
    ans = "BOUNDARY_ELEMENT"
  CASE (DOMAIN_BOUNDARY_ELEMENT)
    ans = "DOMAIN_BOUNDARY_ELEMENT"
  CASE (GHOST_ELEMENT)
    ans = "GHOST_ELEMENT"
  CASE DEFAULT
    ans = "NONE"
  END SELECT
END FUNCTION Elemdata_ElemType2String

!----------------------------------------------------------------------------
!                                                         ElemdataDeallocate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Resets an element data object
!
! Sets the scalar components to their defaults.
! It sets `isActive` to `.TRUE.`, `elementType` to `INTERNAL_ELEMENT`
! and the other scalars to 0.
! It also resizes every array component to size 0.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_Set_test_1.F90)

SUBROUTINE Elemdata_Deallocate(obj)
  TYPE(Elemdata_), INTENT(INOUT) :: obj
  !! element data to reset
  obj%isActive = .TRUE.
  obj%globalElemNum = 0
  obj%localElemNum = 0
  obj%elementType = INTERNAL_ELEMENT
  obj%name = 0
  obj%topoName = 0
  obj%meshID = 0

  CALL Reallocate(obj%material, 0)
  CALL Reallocate(obj%globalNodes, 0)
  CALL Reallocate(obj%globalEdges, 0)
  CALL Reallocate(obj%edgeOrient, 0)
  CALL Reallocate(obj%globalFaces, 0)
  CALL Reallocate(obj%faceOrient, 0, 0)
  CALL Reallocate(obj%globalElements, 0)
  CALL Reallocate(obj%boundaryData, 0)

END SUBROUTINE Elemdata_Deallocate

!----------------------------------------------------------------------------
!                                                         SetTotalMedium
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-04-12
! summary:  Sets the total number of media of an element
!
! Resizes `obj%material` to `n` entries.
! It keeps the material ids of the first `MIN(n, old size)` media.
! The new media get material id 0.
! If `obj%material` is not allocated, it allocates it with `n` entries.
!
! Changes:
!   - 2026-10-23: Sets the number of media to n; before, it added n
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_SetTotalMedium_test_1.F90)
!
! See also: [[Elemdata_Set]]

PURE SUBROUTINE Elemdata_SetTotalMedium(obj, n)
  TYPE(Elemdata_), INTENT(INOUT) :: obj
  !! element data
  INTEGER(I4B), INTENT(IN) :: n
  !! total number of media

  ! internal variables
  INTEGER(INT8), ALLOCATABLE :: temp_material(:)
  INTEGER(I4B) :: n0

  IF (ALLOCATED(obj%material)) THEN
    n0 = MIN(SIZE(obj%material), n)
    CALL Reallocate(temp_material, n)
    temp_material(1:n0) = obj%material(1:n0)
    CALL MOVE_ALLOC(from=temp_material, to=obj%material)

  ELSE
    CALL Reallocate(obj%material, n)
  END IF

END SUBROUTINE Elemdata_SetTotalMedium

!----------------------------------------------------------------------------
!                                                           ElemdataInitiate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets the data of one element
!
! Sets the components whose arguments are present.
! The other components keep their values.
!
! If `name` is present, it also sets `obj%topoName` to the topology of
! that element name.
! If `topoName` is present too, it overrides that value.
!
! You can set materials in two ways.
!
! - `medium` and `material` together set the material of one medium.
! - `materials` sets the materials of all media.
!
! @note
! `medium` and `material` need an allocated `obj%material`, and `medium`
! must be in range.
! Call [[Elemdata_SetTotalMedium]] first.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_Set_test_1.F90)
!
! See also: [[Elemdata_SetTotalMedium]]

PURE SUBROUTINE Elemdata_Set(obj, globalElemNum, localElemNum, &
                             elementType, globalNodes, globalElements, &
                             boundaryData, globalEdges, &
                             globalFaces, name, topoName, isActive, meshID, &
                             medium, material, materials)
  TYPE(Elemdata_), INTENT(INOUT) :: obj
  !! element data object
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: globalElemNum
  !! global element number
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: localElemNum
  !! local element number
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: elementType
  !! element type: internal element, boundary element, etc.
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: globalNodes(:)
  !! vertex connectivity
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: globalElements(:)
  !! element to element mapping
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: boundaryData(:)
  !! boundary data
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: globalEdges(:)
  !! edge connectivity
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: globalFaces(:)
  !! gace connectivity
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: name
  !! Type of element, triangle, triangle3, Quadrangle4, etc
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: topoName
  !! topology  name of the element
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isActive
  !! is element active
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: meshID
  !! ID of the mesh to which the element belongs
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: medium
  !! medium id like soil,water, etc; used with `material`
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: material
  !! material like soil1, soil2, wate1, water2, etc; used with `medium`
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: materials(:)
  !! materials of all media; replaces `obj%material`

  IF (PRESENT(globalElemNum)) obj%globalElemNum = globalElemNum
  IF (PRESENT(localElemNum)) obj%localElemNum = localElemNum
  IF (PRESENT(elementType)) obj%elementType = elementType
  IF (PRESENT(globalNodes)) obj%globalNodes = globalNodes
  IF (PRESENT(globalElements)) obj%globalElements = globalElements
  IF (PRESENT(boundaryData)) obj%boundaryData = boundaryData
  IF (PRESENT(globalEdges)) obj%globalEdges = globalEdges
  IF (PRESENT(globalFaces)) obj%globalFaces = globalFaces
  IF (PRESENT(name)) THEN
    obj%name = name
    obj%topoName = ElementTopology(name)
  END IF
  IF (PRESENT(topoName)) obj%topoName = topoName
  IF (PRESENT(isActive)) obj%isActive = isActive
  IF (PRESENT(meshID)) obj%meshID = meshID

  ! set obj%material(medium) to material if present
  IF (PRESENT(medium) .AND. PRESENT(material)) THEN
    obj%material(medium) = INT(material, kind=INT8)
  END IF

  ! set materials to obj%material if materials is present
  IF (PRESENT(materials)) THEN
    obj%material = INT(materials, kind=INT8)
  END IF

END SUBROUTINE Elemdata_Set

!----------------------------------------------------------------------------
!                                                          Elemdata_Pointer
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns a pointer to a new element data object
!
! Allocates a new `Elemdata_` object with default values.
! The caller owns the object and must deallocate it.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_Copy_test_1.F90)

FUNCTION Elemdata_Pointer() RESULT(ans)
  CLASS(Elemdata_), POINTER :: ans
  !! pointer to the new object
  ALLOCATE (Elemdata_ :: ans)
END FUNCTION Elemdata_Pointer

!----------------------------------------------------------------------------
!                                                               Elemdata_lt
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Compares the global numbers of two elements
!
! Returns `.TRUE.` if `obj%globalElemNum` is less than
! `obj2%globalElemNum`.
!
! Changes:
!   - 2026-12-19: The result is "less than". It was "greater than" before.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_lt_test_1.F90)
!
! See also: [[Elemdata_eq]]

FUNCTION Elemdata_lt(obj, obj2) RESULT(ans)
  TYPE(Elemdata_), INTENT(IN) :: obj
  !! first element
  TYPE(Elemdata_), INTENT(IN) :: obj2
  !! second element
  LOGICAL(LGT) :: ans
  !! `.TRUE.` if `obj` has the smaller global element number
  ans = obj%globalElemNum .LT. obj2%globalElemNum
END FUNCTION Elemdata_lt

!----------------------------------------------------------------------------
!                                                               Elemdata_eq
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Tests whether two elements have the same global number
!
! Returns `.TRUE.` if `obj` and `obj2` have the same `globalElemNum`.
! It compares no other component.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_Copy_test_1.F90)
!
! See also: [[Elemdata_lt]]

FUNCTION Elemdata_eq(obj, obj2) RESULT(ans)
  TYPE(Elemdata_), INTENT(IN) :: obj
  !! first element
  TYPE(Elemdata_), INTENT(IN) :: obj2
  !! second element
  LOGICAL(LGT) :: ans
  !! `.TRUE.` if the global element numbers are equal
  ans = obj%globalElemNum .EQ. obj2%globalElemNum
END FUNCTION Elemdata_eq

!----------------------------------------------------------------------------
!                                                         Elemdata_SetID
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets the local element number of an element
!
! Sets `obj%localElemNum` to `id`.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_Copy_test_1.F90)
!
! See also: [[Elemdata_Set]]

SUBROUTINE Elemdata_SetID(obj, id)
  TYPE(Elemdata_), INTENT(INOUT) :: obj
  !! element data
  INTEGER(I4B), INTENT(IN) :: id
  !! local element number
  obj%localElemNum = id
END SUBROUTINE Elemdata_SetID

!----------------------------------------------------------------------------
!                                                 Elemdata_GetGlobalFaceCon
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-03-12
! summary: Returns the vertex numbers of each face of an element
!
! Fills column `iface` of `globalFaceCon` with the global vertex numbers
! of local face `iface`, in canonical order. Two elements that share a face
! get the same column for it.
!
! The canonical order depends on the shape of the face:
!
! 1. Quadrangle: the smallest vertex, its smaller neighbour, the opposite
!    vertex, its other neighbour.
! 2. Triangle and line: the vertices in ascending order.
! 3. Point: the vertex.
!
! If present, `localFaceCon` gets the same vertices in the order of the
! element, rotated to start at the smallest one.
!
! The rows after the last vertex of a face are zero. For example, row 4 is
! zero for a triangle face. Columns after the last face are not changed.
!
! The routine returns only the vertices, also for an element of higher
! order. The faces of a surface element are its sides, and the faces of a
! line element are its end points.
!
! Changes:
!   - 2026-12-20: The routine works for all face shapes. Before, it was
!     under development: it treated each face as a quadrangle and needed
!     `localFaceCon`.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_GetGlobalFaceCon_test_1.F90)
!
! See also: [[Elemdata_GetFace]], [[Elemdata_FindFace]]

SUBROUTINE Elemdata_GetGlobalFaceCon(obj, globalFaceCon, localFaceCon)
  TYPE(Elemdata_), INTENT(IN) :: obj
  !! element data
  INTEGER(I4B), INTENT(INOUT) :: globalFaceCon(:, :)
  !! vertex numbers of the faces in canonical order, one column per face.
  !! 4 rows are enough for all elements
  INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: localFaceCon(:, :)
  !! rotated vertex numbers of the faces, same shape as `globalFaceCon`

  INTEGER(I4B), PARAMETER :: faceOpt = 1, order = 1
  INTEGER(I4B) :: tFaces, localFaces0(4, TypeRefelemOpt%maxFaces), &
                  faceElemType(TypeRefelemOpt%maxFaces), iface, tsize, &
                  face0(4), sorted0(4), rotated0(4)
  LOGICAL(LGT) :: isok

  ! tFaceNodes of RefElemGetGeoParam also counts the nodes of higher order,
  ! so the number of vertices comes from the shape of the face
  CALL RefElemGetGeoParam(elemType=obj%name, tFaces=tFaces, &
                          faceCon=localFaces0, faceOpt=faceOpt, &
                          faceElemType=faceElemType, order=order)

  isok = PRESENT(localFaceCon)

  DO iface = 1, tFaces

    SELECT CASE (ElementTopology(faceElemType(iface)))

    CASE (elemopt%quadrangle)
      tsize = 4
      face0(1:4) = obj%globalNodes(localFaces0(1:4, iface))
      CALL FaceShapeMetaData_Quadrangle(face=face0, sorted_face=sorted0, &
                                        localFaces=rotated0)

    CASE (elemopt%triangle)
      tsize = 3
      face0(1:3) = obj%globalNodes(localFaces0(1:3, iface))
      CALL FaceShapeMetaData_Triangle(face=face0(1:3), &
                                      sorted_face=sorted0(1:3), &
                                      localFaces=rotated0(1:3))

    CASE (elemopt%line)
      tsize = 2
      face0(1:2) = obj%globalNodes(localFaces0(1:2, iface))
      sorted0(1:2) = Sort(face0(1:2))
      rotated0(1:2) = sorted0(1:2)

    CASE DEFAULT
      tsize = 1
      sorted0(1) = obj%globalNodes(localFaces0(1, iface))
      rotated0(1) = sorted0(1)

    END SELECT

    globalFaceCon(1:tsize, iface) = sorted0(1:tsize)
    globalFaceCon(tsize + 1:, iface) = 0

    IF (isok) THEN
      localFaceCon(1:tsize, iface) = rotated0(1:tsize)
      localFaceCon(tsize + 1:, iface) = 0
    END IF

  END DO

END SUBROUTINE Elemdata_GetGlobalFaceCon

!----------------------------------------------------------------------------
!                                                   Elemdata_GetConnectivity
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2025-05-10
! summary: Returns one kind of connectivity of an element
!
! Copies the global numbers of the chosen entities into `con`.
! It returns the number of values written in `tsize`.
! The argument `opt` chooses the entities.
!
! - `"V"` or `"v"`: vertices. This is the default.
! - `"E"` or `"e"`: edges.
! - `"F"` or `"f"`: faces.
! - `"C"` or `"c"`: the cell, that is the global element number.
! - `"A"` or `"a"`: vertices, edges, faces and cell, in this order.
!
! The routine reads the first character of `opt` and ignores the rest.
! Any other character writes nothing, and `tsize` is 0.
!
! @note
! `con` must be large enough. The routine does not check its size.
! @endnote
!
! Changes:
!   - 2026-12-20: `tsize` is 0 for an unknown `opt`. Before, it was
!     undefined.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_GetConnectivity_test_1.F90)
!
! See also: [[Elemdata_GetConnectivity2]]

SUBROUTINE Elemdata_GetConnectivity(obj, con, tsize, opt)
  TYPE(Elemdata_), INTENT(IN) :: obj
  !! element data
  INTEGER(I4B), INTENT(INOUT) :: con(:)
  !! connectivity, filled from entry 1 to `tsize`
  INTEGER(I4B), INTENT(OUT) :: tsize
  !! number of values written to `con`
  CHARACTER(*), INTENT(IN), OPTIONAL :: opt
  !! kind of connectivity: `"V"`, `"E"`, `"F"`, `"C"` or `"A"`;
  !! lower case also works; the default is `"V"`

  !! internal variable
  CHARACTER(1) :: opt0
  INTEGER(I4B) :: aint, ii, jj

  opt0 = 'V'
  IF (PRESENT(opt)) opt0(1:1) = opt(1:1)

  SELECT CASE (opt0)
  CASE ("V", "v")
    tsize = SIZE(obj%globalNodes)
    DO ii = 1, tsize; con(ii) = obj%globalNodes(ii); END DO

  CASE ("E", "e")
    tsize = SIZE(obj%globalEdges)
    DO ii = 1, tsize; con(ii) = obj%globalEdges(ii); END DO

  CASE ("F", "f")
    tsize = SIZE(obj%globalFaces)
    DO ii = 1, tsize; con(ii) = obj%globalFaces(ii); END DO

  CASE ("C", "c")
    tsize = 1
    con(1) = obj%globalElemNum

  CASE ("A", "a")
    aint = 1
    tsize = SIZE(obj%globalNodes)
    jj = 0
    DO ii = aint, tsize
      jj = jj + 1
      con(ii) = obj%globalNodes(jj)
    END DO

    aint = tsize + 1
    tsize = tsize + SIZE(obj%globalEdges)
    jj = 0
    DO ii = aint, tsize
      jj = jj + 1
      con(ii) = obj%globalEdges(jj)
    END DO

    aint = tsize + 1
    tsize = tsize + SIZE(obj%globalFaces)
    jj = 0
    DO ii = aint, tsize
      jj = jj + 1
      con(ii) = obj%globalFaces(jj)
    END DO

    aint = tsize + 1
    tsize = tsize + 1
    con(aint) = obj%globalElemNum

  CASE DEFAULT
    tsize = 0

  END SELECT

END SUBROUTINE Elemdata_GetConnectivity

!----------------------------------------------------------------------------
!                                               Elemdata_GetConnectivity2
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-10
! summary: Returns the connectivity of an element, one array per entity
!
! Copies the global numbers of the vertices, edges, faces and cell into
! `nodeCon`, `edgeCon`, `faceCon` and `cellCon`.
! The cell connectivity is the global element number.
! The arguments `tNodeCon`, `tEdgeCon`, `tFaceCon` and `tCellCon` return
! the number of values written to each array.
!
! Each array must be large enough for its values.
! The routine does not check the sizes.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_GetConnectivity_test_1.F90)
!
! See also: [[Elemdata_GetConnectivity]]

SUBROUTINE Elemdata_GetConnectivity2(obj, cellCon, faceCon, &
                                     edgeCon, nodeCon, &
                                     tCellCon, tFaceCon, tEdgeCon, tNodeCon)
  TYPE(Elemdata_), INTENT(IN) :: obj
  !! element data
  INTEGER(I4B), INTENT(INOUT) :: cellCon(:)
  !! global cell number, at least 1 entry
  INTEGER(I4B), INTENT(INOUT) :: faceCon(:)
  !! global face numbers
  INTEGER(I4B), INTENT(INOUT) :: edgeCon(:)
  !! global edge numbers
  INTEGER(I4B), INTENT(INOUT) :: nodeCon(:)
  !! global vertex numbers
  INTEGER(I4B), INTENT(OUT) :: tCellCon
  !! number of values written to `cellCon`
  INTEGER(I4B), INTENT(OUT) :: tFaceCon
  !! number of values written to `faceCon`
  INTEGER(I4B), INTENT(OUT) :: tEdgeCon
  !! number of values written to `edgeCon`
  INTEGER(I4B), INTENT(OUT) :: tNodeCon
  !! number of values written to `nodeCon`

  !! internal variable
  INTEGER(I4B) :: ii

  tNodeCon = SIZE(obj%globalNodes)
  DO ii = 1, tNodeCon
    nodeCon(ii) = obj%globalNodes(ii)
  END DO

  tEdgeCon = SIZE(obj%globalEdges)
  DO ii = 1, tEdgeCon
    edgeCon(ii) = obj%globalEdges(ii)
  END DO

  tFaceCon = SIZE(obj%globalFaces)
  DO ii = 1, tFaceCon
    faceCon(ii) = obj%globalFaces(ii)
  END DO

  tCellCon = 1
  cellCon(1) = obj%globalElemNum

END SUBROUTINE Elemdata_GetConnectivity2

!----------------------------------------------------------------------------
!                                                 Elemdata_GetTotalEntities
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-15
! summary: Returns the number of vertices, edges, faces and cells
!
! Returns an array of four integers.
!
! 1. The number of vertices, which is the size of `obj%globalNodes`.
! 2. The number of edges, which is the size of `obj%globalEdges`.
! 3. The number of faces, which is the size of `obj%globalFaces`.
! 4. The number of cells, which is always 1.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_Set_test_1.F90)
!
! See also: [[Elemdata_GetConnectivity]]

FUNCTION Elemdata_GetTotalEntities(obj) RESULT(ans)
  TYPE(Elemdata_), INTENT(in) :: obj
  !! element data
  INTEGER(I4B) :: ans(4)
  !! numbers of vertices, edges, faces and cells
  ans(1) = SIZE(obj%globalNodes)
  ans(2) = SIZE(obj%globalEdges)
  ans(3) = SIZE(obj%globalFaces)
  ans(4) = 1
END FUNCTION Elemdata_GetTotalEntities

!----------------------------------------------------------------------------
!                                                     Elemdata_GetVertex
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-20
! summary: Returns the global vertex number of a local vertex of an element
!
! Returns `obj%globalNodes(ii)`.
! The routine does not check that `ii` is in range.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_Set_test_1.F90)
!
! See also: [[Elemdata_GetEdge]], [[Elemdata_GetFace]]

FUNCTION Elemdata_GetVertex(obj, ii) RESULT(ans)
  TYPE(Elemdata_), INTENT(in) :: obj
  !! element data
  INTEGER(I4B), INTENT(in) :: ii
  !! local vertex number, from 1 to the size of `obj%globalNodes`
  INTEGER(I4B) :: ans
  !! global vertex number

  ans = obj%globalNodes(ii)
END FUNCTION Elemdata_GetVertex

!----------------------------------------------------------------------------
!                                                     Elemdata_GetEdge
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-20
! summary: Returns the global edge number of a local edge of an element
!
! Returns `obj%globalEdges(ii)`.
! The routine does not check that `ii` is in range.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_GetConnectivity_test_1.F90)
!
! See also: [[Elemdata_GetFace]], [[Elemdata_GetVertex]]

FUNCTION Elemdata_GetEdge(obj, ii) RESULT(ans)
  TYPE(Elemdata_), INTENT(in) :: obj
  !! element data
  INTEGER(I4B), INTENT(in) :: ii
  !! local edge number, from 1 to the size of `obj%globalEdges`
  INTEGER(I4B) :: ans
  !! global edge number
  ans = obj%globalEdges(ii)
END FUNCTION Elemdata_GetEdge

!----------------------------------------------------------------------------
!                                                     Elemdata_GetFace
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-20
! summary: Returns the global face number of a local face of an element
!
! Returns `obj%globalFaces(ii)`.
! The routine does not check that `ii` is in range.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_GetConnectivity_test_1.F90)
!
! See also: [[Elemdata_GetEdge]], [[Elemdata_GetVertex]]

FUNCTION Elemdata_GetFace(obj, ii) RESULT(ans)
  TYPE(Elemdata_), INTENT(in) :: obj
  !! element data
  INTEGER(I4B), INTENT(in) :: ii
  !! local face number, from 1 to the size of `obj%globalFaces`
  INTEGER(I4B) :: ans
  !! global face number
  ans = obj%globalFaces(ii)
END FUNCTION Elemdata_GetFace

!----------------------------------------------------------------------------
!                                                     Elemdata_GetCell
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-20
! summary: Returns the local or the global number of the element
!
! Returns `obj%localElemNum` if `islocal` is true.
! Otherwise, it returns `obj%globalElemNum`.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_Set_test_1.F90)
!
! See also: [[Elemdata_localElemNum]], [[Elemdata_globalElemNum]]

FUNCTION Elemdata_GetCell(obj, islocal) RESULT(ans)
  TYPE(Elemdata_), INTENT(in) :: obj
  !! element data
  LOGICAL(LGT), INTENT(in) :: islocal
  !! if true, the function returns the local element number;
  !! otherwise it returns the global element number
  INTEGER(I4B) :: ans
  !! local or global element number

  IF (islocal) THEN
    ans = obj%localElemNum
  ELSE
    ans = obj%globalElemNum
  END IF
END FUNCTION Elemdata_GetCell

!----------------------------------------------------------------------------
!                                                   Elemdata_GetTotalEdgeDOF
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-20
! summary: Returns the number of DOF inside one edge of an element
!
! Returns the number of DOF that lie in the interior of the edge.
! Vertex DOF are not counted.
! The count is that of the interior of a line element of the given order.
! For H1 continuity it is `order - 1`.
! The result is never negative.
!
! @note
! Every edge is a line, so `ii` does not change the result.
! @endnote
!
! Changes:
!   - 2026-10-29: count the interior DOF of a line (order - 1 for H1), it
!     returned order - 2
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_GetEdgeConnectivity_test_1.F90)
!
! See also: [[Elemdata_GetTotalFaceDOF]], [[Elemdata_GetTotalCellDOF]]

FUNCTION Elemdata_GetTotalEdgeDOF(obj, ii, order, baseContinuity, &
                                  baseInterpolation) RESULT(ans)
  TYPE(Elemdata_), INTENT(in) :: obj
  !! element data
  INTEGER(I4B), INTENT(IN) :: ii
  !! local edge number
  INTEGER(I4B), INTENT(IN) :: order
  !! polynomial order on the edge
  CHARACTER(*), INTENT(IN) :: baseContinuity
  !! base continuity: `"H1"`, `"HDiv"` or `"HCurl"`
  CHARACTER(*), INTENT(IN) :: baseInterpolation
  !! base interpolation type
  INTEGER(I4B) :: ans
  !! number of DOF inside the edge

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "Elemdata_GetTotalEdgeDOF()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  ans = GetTotalInDOF(order=order, elemType=elemopt%line, &
                      baseContinuity=baseContinuity, &
                      baseInterpolation=baseInterpolation)
  ans = MAX(ans, 0_I4B)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END FUNCTION Elemdata_GetTotalEdgeDOF

!----------------------------------------------------------------------------
!                                                   Elemdata_GetTotalFaceDOF
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-20
! summary: Returns the number of DOF inside one face of an element
!
! Returns the number of DOF that lie in the interior of the face.
! Vertex and edge DOF are not counted.
! The count is that of the interior of the face's reference element
! for the given order.
! The result is never negative.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_GetEdgeConnectivity_test_1.F90)
!
! See also: [[Elemdata_GetTotalEdgeDOF]], [[Elemdata_GetTotalCellDOF]]

FUNCTION Elemdata_GetTotalFaceDOF(obj, ii, order, baseContinuity, &
                                  baseInterpolation) RESULT(ans)
  TYPE(Elemdata_), INTENT(in) :: obj
  !! element data
  INTEGER(I4B), INTENT(IN) :: ii
  !! local face number
  INTEGER(I4B), INTENT(IN) :: order
  !! polynomial order on the face
  CHARACTER(*), INTENT(IN) :: baseContinuity
  !! base continuity: `"H1"`, `"HDiv"` or `"HCurl"`
  CHARACTER(*), INTENT(IN) :: baseInterpolation
  !! base interpolation type
  INTEGER(I4B) :: ans
  !! number of DOF inside the face

  ! Internal variables
  INTEGER(I4B) :: faceElemType(TypeRefelemOpt%maxFaces)

  !! Get `faceElemType`

  faceelemtype = 0

  CALL GetFaceElemType(elemType=obj%name, faceElemType=faceElemType)

  !! Get the
  ans = GetTotalInDOF(order=order, elemType=faceElemType(ii), &
                      baseContinuity=baseContinuity, &
                      baseInterpolation=baseInterpolation)

  ans = MAX(ans, 0_I4B)

END FUNCTION Elemdata_GetTotalFaceDOF

!----------------------------------------------------------------------------
!                                                   Elemdata_GetTotalCellDOF
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-20
! summary: Returns the number of DOF inside the cell of an element
!
! Returns the number of DOF that lie in the interior of the cell.
! Vertex, edge and face DOF are not counted.
! The result is never negative.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_GetEdgeConnectivity_test_1.F90)
!
! See also: [[Elemdata_GetTotalEdgeDOF]], [[Elemdata_GetTotalFaceDOF]]

FUNCTION Elemdata_GetTotalCellDOF(obj, order, baseContinuity, &
                                  baseInterpolation) RESULT(ans)
  TYPE(Elemdata_), INTENT(in) :: obj
  !! element data
  INTEGER(I4B), INTENT(IN) :: order
  !! polynomial order of the cell
  CHARACTER(*), INTENT(IN) :: baseContinuity
  !! base continuity: `"H1"`, `"HDiv"` or `"HCurl"`
  CHARACTER(*), INTENT(IN) :: baseInterpolation
  !! base interpolation type
  INTEGER(I4B) :: ans
  !! number of DOF inside the cell

  ans = GetTotalInDOF(order=order, elemType=obj%name, &
                      baseContinuity=baseContinuity, &
                      baseInterpolation=baseInterpolation)

  ans = MAX(ans, 0_I4B)
END FUNCTION Elemdata_GetTotalCellDOF

!----------------------------------------------------------------------------
!                                              Elemdata_GetElementToElements
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-10
! summary: Returns the global numbers of the neighbour elements
!
! Writes the global element number of each neighbour into `ans`.
! The numbers are in the order stored in `obj%globalElements`.
!
! The routine does not check the size of `ans`.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_GetElementToElements_test_1.F90)
!
! See also: [[Elemdata_GetElementToElements2]]

SUBROUTINE Elemdata_GetElementToElements1(obj, ans, tsize)
  TYPE(Elemdata_), INTENT(IN) :: obj
  !! element data
  INTEGER(I4B), INTENT(INOUT) :: ans(:)
  !! global element numbers of the neighbours; allocate it before the
  !! call, filled from entry 1 to `tsize`
  INTEGER(I4B), INTENT(OUT) :: tsize
  !! number of neighbours, that is, the number of values written to `ans`

  INTEGER(I4B) :: ii

  tsize = SIZE(obj%globalElements) / 3

  DO ii = 1, tsize
    ans(ii) = obj%globalElements((ii - 1) * 3 + 1)
  END DO

END SUBROUTINE Elemdata_GetElementToElements1

!----------------------------------------------------------------------------
!                                              Elemdata_GetElementToElements
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-10
! summary: Returns the neighbours of an element and the faces they share
!
! Writes one row of `ans` for each neighbour element.
! Each row has three columns.
!
! 1. The global element number of the neighbour.
! 2. The local face number of this element.
! 3. The local face number of the neighbour.
!
! If `includeBoundaryElement` is true, the routine adds one more row
! for each entry of `obj%boundaryData`.
! In such a row, column 1 is the global number of this element.
! Column 2 is a local face that lies on the mesh boundary.
! Column 3 is 0.
!
! The routine does not check the size of `ans`.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_GetElementToElements_test_1.F90)
!
! See also: [[Elemdata_GetElementToElements1]]

SUBROUTINE Elemdata_GetElementToElements2(obj, ans, nrow, ncol, &
                                          includeBoundaryElement)
  TYPE(Elemdata_), INTENT(IN) :: obj
  !! element data
  INTEGER(I4B), INTENT(INOUT) :: ans(:, :)
  !! neighbour data, with at least 3 columns.
  !! Allocate it before the call.
  !! The routine fills rows 1 to `nrow` and columns 1 to `ncol`.
  INTEGER(I4B), INTENT(OUT) :: nrow
  !! number of rows written to `ans`
  INTEGER(I4B), INTENT(OUT) :: ncol
  !! number of columns written to `ans`, always 3
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: includeBoundaryElement
  !! if present and true, `ans` also gets the boundary rows;
  !! the default is to leave them out

  INTEGER(I4B) :: ii, jj

  nrow = SIZE(obj%globalElements) / 3
  ncol = 3

  DO ii = 1, nrow
    DO jj = 1, ncol
      ans(ii, jj) = obj%globalElements((ii - 1) * 3 + jj)
    END DO
  END DO

  IF (PRESENT(includeBoundaryElement)) THEN
    IF (includeBoundaryElement) THEN

      DO ii = 1, SIZE(obj%boundaryData)
        nrow = nrow + 1
        ans(nrow, 1) = obj%globalElemNum
        ans(nrow, 2) = obj%boundaryData(ii)
        ans(nrow, 3) = 0
      END DO

    END IF
  END IF

END SUBROUTINE Elemdata_GetElementToElements2

!----------------------------------------------------------------------------
!                                               Elemdata_GetEdgeConnectivity
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-22
! summary: Returns the global node numbers of one edge of an element
!
! Looks up the local nodes of edge `ii` in the reference element.
! It then writes the matching global node numbers from `obj%globalNodes`
! into `ans`.
!
! The routine does not check the size of `ans`.
!
! Changes:
!   - 2026-10-29: return global node numbers (it returned the local ones)
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_GetEdgeConnectivity_test_1.F90)
!
! See also: [[Elemdata_GetConnectivity]]

SUBROUTINE Elemdata_GetEdgeConnectivity(obj, ans, tsize, ii)
  TYPE(Elemdata_), INTENT(IN) :: obj
  !! element data
  INTEGER(I4B), INTENT(INOUT) :: ans(:)
  !! global node numbers of the edge, filled from entry 1 to `tsize`
  INTEGER(I4B), INTENT(OUT) :: tsize
  !! number of nodes on the edge, that is, values written to `ans`
  INTEGER(I4B), INTENT(IN) :: ii
  !! local edge number

  INTEGER(I4B) :: ncol, jj, con(TypeMeshOpt%maxNNE, TypeRefelemOpt%maxEdges)

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "Elemdata_GetEdgeConnectivity()"
  LOGICAL(LGT) :: problem
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  CALL GetEdgeConnectivity(elemType=obj%name, con=con, opt=1_I4B, &
                           nrow=tsize, ncol=ncol)

#ifdef DEBUG_VER
  problem = ii .GT. ncol
  IF (problem) THEN
    CALL e%RaiseError(modName//'::'//myName//' - '// &
      & '[INTERNAL ERROR]: Edge number is greater than the number of edges')
  END IF
#endif

  DO jj = 1, tsize
    ans(jj) = obj%globalNodes(con(jj, ii))
  END DO

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE Elemdata_GetEdgeConnectivity

!----------------------------------------------------------------------------
!                                                                  isActive
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-10
! summary: Returns true if the element is active
!
! Returns `obj%isActive`.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_Set_test_1.F90)
! - [test 2](|classes|AbstractMesh/examples/ElemData_Copy_test_1.F90)
!
! See also: [[Elemdata_globalElemNum]]

PURE FUNCTION Elemdata_isActive(obj) RESULT(ans)
  TYPE(Elemdata_), INTENT(IN) :: obj
  !! element data
  LOGICAL(LGT) :: ans
  !! true if the element is active
  ans = obj%isActive
END FUNCTION Elemdata_isActive

!----------------------------------------------------------------------------
!                                                              globalElemNum
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-10
! summary: Returns the global number of the element
!
! Returns `obj%globalElemNum`.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_Set_test_1.F90)
! - [test 2](|classes|AbstractMesh/examples/ElemData_Copy_test_1.F90)
!
! See also: [[Elemdata_localElemNum]], [[Elemdata_GetCell]]

PURE FUNCTION Elemdata_globalElemNum(obj) RESULT(ans)
  TYPE(Elemdata_), INTENT(IN) :: obj
  !! element data
  INTEGER(I4B) :: ans
  !! global element number
  ans = obj%globalElemNum
END FUNCTION Elemdata_globalElemNum

!----------------------------------------------------------------------------
!                                                              localElemNum
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-10
! summary: Returns the local number of the element
!
! Returns `obj%localElemNum`.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_Set_test_1.F90)
! - [test 2](|classes|AbstractMesh/examples/ElemData_Copy_test_1.F90)
!
! See also: [[Elemdata_globalElemNum]], [[Elemdata_GetCell]]

PURE FUNCTION Elemdata_localElemNum(obj) RESULT(ans)
  TYPE(Elemdata_), INTENT(IN) :: obj
  !! element data
  INTEGER(I4B) :: ans
  !! local element number
  ans = obj%localElemNum
END FUNCTION Elemdata_localElemNum

!----------------------------------------------------------------------------
!                                                              elementType
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-10
! summary: Returns the element type
!
! Returns `obj%elementType`.
! It is `INTERNAL_ELEMENT` when the element has no boundary node.
! It is `BOUNDARY_ELEMENT` when the element has a boundary node.
!
! Returns:
!   ans : INTEGER(I4B) - element type, such as `INTERNAL_ELEMENT`
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_Set_test_1.F90)
!
! See also: [[Elemdata_name]]

PURE FUNCTION Elemdata_elementType(obj) RESULT(ans)
  TYPE(Elemdata_), INTENT(IN) :: obj
  !! element data
  INTEGER(I4B) :: ans
  !! element type
  ans = obj%elementType
END FUNCTION Elemdata_elementType

!----------------------------------------------------------------------------
!                                                                      name
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-10
! summary: Returns the name of the element
!
! Returns `obj%name`.
! The name tells the shape and the order of the element, for example
! `Triangle3`, `Triangle6` or `Quadrangle4`.
!
! Returns:
!   ans : INTEGER(I4B) - element name
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_Set_test_1.F90)
!
! See also: [[Elemdata_topoName]]

PURE FUNCTION Elemdata_name(obj) RESULT(ans)
  TYPE(Elemdata_), INTENT(IN) :: obj
  !! element data
  INTEGER(I4B) :: ans
  !! element name
  ans = obj%name
END FUNCTION Elemdata_name

!----------------------------------------------------------------------------
!                                                                 topoName
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-10
! summary: Returns the topology name of the element
!
! Returns `obj%topoName`.
! The topology is the basic shape of the element, such as `Line`,
! `Triangle`, `Quadrangle`, `Tetrahedron`, `Hexahedron`, `Prism` or
! `Pyramid`.
!
! Returns:
!   ans : INTEGER(I4B) - topology name
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_Set_test_1.F90)
!
! See also: [[Elemdata_name]], [[Elemdata_topoIndx]]

PURE FUNCTION Elemdata_topoName(obj) RESULT(ans)
  TYPE(Elemdata_), INTENT(IN) :: obj
  !! element data
  INTEGER(I4B) :: ans
  !! topology name
  ans = obj%topoName
END FUNCTION Elemdata_topoName

!----------------------------------------------------------------------------
!                                                                  topoIndx
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-10
! summary: Returns the topology index of the element
!
! Returns the index that belongs to `obj%topoName`.
! The index is the position of the topology in the list of
! reference elements.
!
! Returns:
!   ans : INTEGER(I4B) - topology index
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_Set_test_1.F90)
!
! See also: [[Elemdata_topoName]]

PURE FUNCTION Elemdata_topoIndx(obj) RESULT(ans)
  TYPE(Elemdata_), INTENT(IN) :: obj
  !! element data
  INTEGER(I4B) :: ans
  !! topology index
  ans = GetElementIndex(obj%topoName)
END FUNCTION Elemdata_topoIndx

!----------------------------------------------------------------------------
!                                                                    meshid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-10
! summary: Returns the mesh ID of the element
!
! Returns `obj%meshID`, the ID of the mesh that holds the element.
! This ID follows the Gmsh convention.
!
! Returns:
!   ans : INTEGER(I4B) - mesh ID of the element
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_Set_test_1.F90)

PURE FUNCTION Elemdata_meshid(obj) RESULT(ans)
  TYPE(Elemdata_), INTENT(IN) :: obj
  !! element data
  INTEGER(I4B) :: ans
  !! mesh ID
  ans = obj%meshid
END FUNCTION Elemdata_meshid

!----------------------------------------------------------------------------
!                                                           GetTotalMaterial
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-10
! summary: Returns the number of materials of the element
!
! Returns the number of entries in `obj%material`.
! The component has one entry for each medium.
! The component must have memory allocated.
!
! Returns:
!   ans : INTEGER(I4B) - size of `obj%material`
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_SetTotalMedium_test_1.F90)

PURE FUNCTION Elemdata_GetTotalMaterial(obj) RESULT(ans)
  TYPE(Elemdata_), INTENT(IN) :: obj
  !! element data
  INTEGER(I4B) :: ans
  !! size of `obj%material`
  ans = SIZE(obj%material)
END FUNCTION Elemdata_GetTotalMaterial

!----------------------------------------------------------------------------
!                                                       GetTotalGlobalNodes
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-10
! summary: Returns the number of global nodes of the element
!
! Returns the number of entries in `obj%globalNodes`.
! The component must have memory allocated.
!
! Returns:
!   ans : INTEGER(I4B) - size of `obj%globalNodes`
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_Set_test_1.F90)
!
! See also: [[Elemdata_GetTotalGlobalVertexNodes]]

PURE FUNCTION Elemdata_GetTotalGlobalNodes(obj) RESULT(ans)
  TYPE(Elemdata_), INTENT(IN) :: obj
  !! element data
  INTEGER(I4B) :: ans
  !! size of `obj%globalNodes`
  ans = SIZE(obj%globalNodes)
END FUNCTION Elemdata_GetTotalGlobalNodes

!----------------------------------------------------------------------------
!                                                   GetTotalGlobalVertexNodes
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the number of vertices of the element
!
! Returns the number of vertices that the topology of the element has.
! The topology comes from `obj%topoName`.
! The value does not depend on the allocated size of `obj%globalNodes`.
!
! Returns:
!   ans : INTEGER(I4B) - number of vertices of the topology
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_Set_test_1.F90)
!
! See also: [[Elemdata_GetTotalGlobalNodes]]

PURE FUNCTION Elemdata_GetTotalGlobalVertexNodes(obj) RESULT(ans)
  TYPE(Elemdata_), INTENT(IN) :: obj
  !! element data
  INTEGER(I4B) :: ans
  !! number of vertices of the element topology

  INTEGER(I4B) :: indx

  indx = GetElementIndex(obj%topoName)
  ans = TypeRefelemOpt%tPoints(indx)
END FUNCTION Elemdata_GetTotalGlobalVertexNodes

!----------------------------------------------------------------------------
!                                                       GetTotalGlobalEdges
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-10
! summary: Returns the number of global edges of the element
!
! Returns the number of entries in `obj%globalEdges`.
! The component must have memory allocated.
!
! Returns:
!   ans : INTEGER(I4B) - size of `obj%globalEdges`
!
! Changes:
!   - 2026-12-20: The function is public.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_GetConnectivity_test_1.F90)
!
! See also: [[Elemdata_GetTotalEdgeOrient]]

PURE FUNCTION Elemdata_GetTotalGlobalEdges(obj) RESULT(ans)
  TYPE(Elemdata_), INTENT(IN) :: obj
  !! element data
  INTEGER(I4B) :: ans
  !! size of `obj%globalEdges`
  ans = SIZE(obj%globalEdges)
END FUNCTION Elemdata_GetTotalGlobalEdges

!----------------------------------------------------------------------------
!                                                       GetTotalEdgeOrient
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-10
! summary: Returns the size of the `edgeOrient` component
!
! Returns the number of entries in `obj%edgeOrient`.
! The component must have memory allocated.
!
! Returns:
!   ans : INTEGER(I4B) - size of `obj%edgeOrient`
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_GetOrientation_test_1.F90)
!
! See also: [[Elemdata_GetTotalGlobalEdges]]

PURE FUNCTION Elemdata_GetTotalEdgeOrient(obj) RESULT(ans)
  TYPE(Elemdata_), INTENT(IN) :: obj
  !! element data
  INTEGER(I4B) :: ans
  !! size of `obj%edgeOrient`
  ans = SIZE(obj%edgeOrient)
END FUNCTION Elemdata_GetTotalEdgeOrient

!----------------------------------------------------------------------------
!                                                       GetTotalGlobalFaces
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:   2025-05-10
! summary: Returns the number of global faces of the element
!
! Returns the number of entries in `obj%globalFaces`.
! The component must have memory allocated.
!
! Returns:
!   ans : INTEGER(I4B) - size of `obj%globalFaces`
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_GetConnectivity_test_1.F90)
!
! See also: [[Elemdata_GetTotalFaceOrient]], [[Elemdata_GetGlobalFaces]]

PURE FUNCTION Elemdata_GetTotalGlobalFaces(obj) RESULT(ans)
  TYPE(Elemdata_), INTENT(IN) :: obj
  !! element data
  INTEGER(I4B) :: ans
  !! size of `obj%globalFaces`
  ans = SIZE(obj%globalFaces)
END FUNCTION Elemdata_GetTotalGlobalFaces

!----------------------------------------------------------------------------
!                                                       GetTotalFaceOrient
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2025-05-10
! summary: Returns the size of the `faceOrient` component
!
! Returns the number of entries in `obj%faceOrient`.
! The component must have memory allocated.
!
! Returns:
!   ans : INTEGER(I4B) - size of `obj%faceOrient`
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_GetOrientation_test_1.F90)
!
! See also: [[Elemdata_GetTotalGlobalFaces]]

PURE FUNCTION Elemdata_GetTotalFaceOrient(obj) RESULT(ans)
  TYPE(Elemdata_), INTENT(IN) :: obj
  !! element data
  INTEGER(I4B) :: ans
  !! size of `obj%faceOrient`
  ans = SIZE(obj%faceOrient)
END FUNCTION Elemdata_GetTotalFaceOrient

!----------------------------------------------------------------------------
!                                                     GetTotalGlobalElements
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-10
! summary: Returns the size of the neighbour list of the element
!
! Returns the number of entries in `obj%globalElements`.
! The list holds three entries per neighbour, so the number of
! neighbours is this size divided by 3.
! The component must have memory allocated.
!
! Returns:
!   ans : INTEGER(I4B) - size of `obj%globalElements`
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_GetElementToElements_test_1.F90)
!
! See also: [[Elemdata_GetGlobalElements]]

PURE FUNCTION Elemdata_GetTotalGlobalElements(obj) RESULT(ans)
  TYPE(Elemdata_), INTENT(IN) :: obj
  !! element data
  INTEGER(I4B) :: ans
  !! size of `obj%globalElements`
  ans = SIZE(obj%globalElements)
END FUNCTION Elemdata_GetTotalGlobalElements

!----------------------------------------------------------------------------
!                                                     GetTotalBoundaryData
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-10
! summary: Returns the size of the `boundaryData` component
!
! Returns the number of entries in `obj%boundaryData`.
! The component must have memory allocated.
!
! Returns:
!   ans : INTEGER(I4B) - size of `obj%boundaryData`
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_GetElementToElements_test_1.F90)
!
! See also: [[Elemdata_GetBoundaryData]]

PURE FUNCTION Elemdata_GetTotalBoundaryData(obj) RESULT(ans)
  TYPE(Elemdata_), INTENT(IN) :: obj
  !! element data
  INTEGER(I4B) :: ans
  !! size of `obj%boundaryData`
  ans = SIZE(obj%boundaryData)
END FUNCTION Elemdata_GetTotalBoundaryData

!----------------------------------------------------------------------------
!                                                               GetMaterial
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2025-05-10
! summary: Returns the materials assigned to the element
!
! Copies `obj%material` into `ans`.
! The component has one entry for each medium.
! It writes the number of copied entries to `tsize`.
!
! @note
! `ans` must be at least as large as `obj%material`.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_SetTotalMedium_test_1.F90)
!
! See also: [[Elemdata_GetTotalMaterial]]

PURE SUBROUTINE Elemdata_GetMaterial(obj, ans, tsize)
  TYPE(Elemdata_), INTENT(in) :: obj
  !! element data
  INTEGER(I4B), INTENT(INOUT) :: ans(:)
  !! material of each medium, the routine fills `ans(1:tsize)`
  INTEGER(I4B), INTENT(OUT) :: tsize
  !! number of entries copied, equal to `SIZE(obj%material)`

  INTEGER(I4B) :: ii

  tsize = SIZE(obj%material)

  DO ii = 1, tsize
    ans(ii) = obj%material(ii)
  END DO

END SUBROUTINE Elemdata_GetMaterial

!----------------------------------------------------------------------------
!                                                            GetGlobalNodes
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-10
! summary: Returns the global node numbers of the element
!
! Copies `obj%globalNodes` into `ans`.
! It writes the number of copied entries to `tsize`.
!
! @note
! `ans` must be at least as large as `obj%globalNodes`.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_Set_test_1.F90)
! - [test 2](|classes|AbstractMesh/examples/ElemData_Copy_test_1.F90)
!
! See also: [[Elemdata_GetTotalGlobalNodes]]

PURE SUBROUTINE Elemdata_GetGlobalNodes(obj, ans, tsize)
  TYPE(Elemdata_), INTENT(in) :: obj
  !! element data
  INTEGER(I4B), INTENT(INOUT) :: ans(:)
  !! global node numbers, the routine fills `ans(1:tsize)`
  INTEGER(I4B), INTENT(OUT) :: tsize
  !! number of entries copied, equal to `SIZE(obj%globalNodes)`

  INTEGER(I4B) :: ii

  tsize = SIZE(obj%globalNodes)

  DO ii = 1, tsize
    ans(ii) = obj%globalNodes(ii)
  END DO

END SUBROUTINE Elemdata_GetGlobalNodes

!----------------------------------------------------------------------------
!                                                            GetGlobalEdges
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-10
! summary: Returns the global edge numbers of the element
!
! Copies `obj%globalEdges` into `ans`.
! It writes the number of copied entries to `tsize`.
!
! @note
! `ans` must be at least as large as `obj%globalEdges`.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_GetConnectivity_test_1.F90)
!
! See also: [[Elemdata_GetTotalGlobalEdges]]

PURE SUBROUTINE Elemdata_GetGlobalEdges(obj, ans, tsize)
  TYPE(Elemdata_), INTENT(in) :: obj
  !! element data
  INTEGER(I4B), INTENT(INOUT) :: ans(:)
  !! global edge numbers, the routine fills `ans(1:tsize)`
  INTEGER(I4B), INTENT(OUT) :: tsize
  !! number of entries copied, equal to `SIZE(obj%globalEdges)`

  INTEGER(I4B) :: ii

  tsize = SIZE(obj%globalEdges)

  DO ii = 1, tsize
    ans(ii) = obj%globalEdges(ii)
  END DO

END SUBROUTINE Elemdata_GetGlobalEdges

!----------------------------------------------------------------------------
!                                                            GetGlobalFaces
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-10
! summary: Returns the global face numbers of the element
!
! Copies `obj%globalFaces` into `ans`.
! It writes the number of copied entries to `tsize`.
!
! @note
! `ans` must be at least as large as `obj%globalFaces`.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_GetConnectivity_test_1.F90)
!
! See also: [[Elemdata_GetTotalGlobalFaces]]

PURE SUBROUTINE Elemdata_GetGlobalFaces(obj, ans, tsize)
  TYPE(Elemdata_), INTENT(in) :: obj
  !! element data
  INTEGER(I4B), INTENT(INOUT) :: ans(:)
  !! global face numbers, the routine fills `ans(1:tsize)`
  INTEGER(I4B), INTENT(OUT) :: tsize
  !! number of entries copied, equal to `SIZE(obj%globalFaces)`

  INTEGER(I4B) :: ii

  tsize = SIZE(obj%globalFaces)

  DO ii = 1, tsize
    ans(ii) = obj%globalFaces(ii)
  END DO

END SUBROUTINE Elemdata_GetGlobalFaces

!----------------------------------------------------------------------------
!                                                       GetGlobalFaceNumber
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2025-05-10
! summary: Returns the global face number of a local face
!
! Returns entry `localFaceNumber` of `obj%globalFaces`.
!
! @note
! `localFaceNumber` must lie between 1 and `SIZE(obj%globalFaces)`.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - global face number
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_GetConnectivity_test_1.F90)
!
! See also: [[Elemdata_GetGlobalFaces]]

PURE FUNCTION Elemdata_GetGlobalFaceNumber(obj, localFaceNumber) RESULT(ans)
  TYPE(Elemdata_), INTENT(IN) :: obj
  !! element data
  INTEGER(I4B), INTENT(IN) :: localFaceNumber
  !! local face number
  INTEGER(I4B) :: ans
  !! global face number
  ans = obj%globalFaces(localFaceNumber)
END FUNCTION Elemdata_GetGlobalFaceNumber

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-10
! summary: Returns the global edge number of a local edge
!
! Returns entry `localEdgeNumber` of `obj%globalEdges`.
!
! @note
! `localEdgeNumber` must lie between 1 and `SIZE(obj%globalEdges)`.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - global edge number
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_GetConnectivity_test_1.F90)
!
! See also: [[Elemdata_GetGlobalEdges]]

PURE FUNCTION Elemdata_GetGlobalEdgeNumber(obj, localEdgeNumber) RESULT(ans)
  TYPE(Elemdata_), INTENT(IN) :: obj
  !! element data
  INTEGER(I4B), INTENT(IN) :: localEdgeNumber
  !! local edge number
  INTEGER(I4B) :: ans
  !! global edge number
  ans = obj%globalEdges(localEdgeNumber)
END FUNCTION Elemdata_GetGlobalEdgeNumber

!----------------------------------------------------------------------------
!                                                          GetGlobalElements
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-10
! summary: Returns the neighbour data of the element
!
! Copies `obj%globalElements` into `ans`.
! The component holds three entries for each neighbour element.
! The first is the global element number of the neighbour.
! The second is the local face number in this element.
! The third is the local face number in the neighbour.
! It writes the number of copied entries to `tsize`.
!
! @note
! `ans` must be at least as large as `obj%globalElements`.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_GetElementToElements_test_1.F90)
!
! See also: [[Elemdata_GetElementToElements]]

PURE SUBROUTINE Elemdata_GetGlobalElements(obj, ans, tsize)
  TYPE(Elemdata_), INTENT(in) :: obj
  !! element data
  INTEGER(I4B), INTENT(INOUT) :: ans(:)
  !! neighbour data, the routine fills `ans(1:tsize)`
  INTEGER(I4B), INTENT(OUT) :: tsize
  !! number of entries copied, equal to `SIZE(obj%globalElements)`

  INTEGER(I4B) :: ii

  tsize = SIZE(obj%globalElements)

  DO ii = 1, tsize
    ans(ii) = obj%globalElements(ii)
  END DO

END SUBROUTINE Elemdata_GetGlobalElements

!----------------------------------------------------------------------------
!                                                          GetBoundaryData
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-10
! summary: Returns the boundary data of the element
!
! Copies `obj%boundaryData` into `ans`.
! For a boundary element, the component holds the local numbers of the
! faces that lie on the mesh boundary.
! It writes the number of copied entries to `tsize`.
!
! @note
! `ans` must be at least as large as `obj%boundaryData`.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_GetElementToElements_test_1.F90)
!
! See also: [[Elemdata_GetTotalBoundaryData]]

PURE SUBROUTINE Elemdata_GetBoundaryData(obj, ans, tsize)
  TYPE(Elemdata_), INTENT(in) :: obj
  !! element data
  INTEGER(I4B), INTENT(INOUT) :: ans(:)
  !! boundary data, the routine fills `ans(1:tsize)`
  INTEGER(I4B), INTENT(OUT) :: tsize
  !! number of entries copied, equal to `SIZE(obj%boundaryData)`

  INTEGER(I4B) :: ii

  tsize = SIZE(obj%boundaryData)

  DO ii = 1, tsize
    ans(ii) = obj%boundaryData(ii)
  END DO

END SUBROUTINE Elemdata_GetBoundaryData

!----------------------------------------------------------------------------
!                                                     GetGlobalNodesPointer
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-10
! summary: Returns a pointer to the global node numbers of the element
!
! The pointer refers to `obj%globalNodes`. It does not copy the data.
!
! @note
! `obj` must have the `TARGET` attribute in the caller.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B), POINTER - pointer to `obj%globalNodes`
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_Set_test_1.F90)
!
! See also: [[Elemdata_GetGlobalNodes]]

FUNCTION Elemdata_GetGlobalNodesPointer(obj) RESULT(ans)
  TYPE(Elemdata_), TARGET, INTENT(IN) :: obj
  !! element data
  INTEGER(I4B), POINTER :: ans(:)
  !! pointer to the global node numbers
  ans => obj%globalNodes
END FUNCTION Elemdata_GetGlobalNodesPointer

!----------------------------------------------------------------------------
!                                                            GetEdgeOrient
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2025-05-10
! summary: Returns the edge orientations of the element
!
! Copies `obj%edgeOrient` into `ans`.
! It writes the number of copied entries to `tsize`.
!
! @note
! `ans` must be at least as large as `obj%edgeOrient`.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_GetOrientation_test_1.F90)
!
! See also: [[Elemdata_GetOrientation]]

PURE SUBROUTINE Elemdata_GetEdgeOrient(obj, ans, tsize)
  TYPE(Elemdata_), INTENT(in) :: obj
  !! element data
  INTEGER(I4B), INTENT(INOUT) :: ans(:)
  !! edge orientations, the routine fills `ans(1:tsize)`
  INTEGER(I4B), INTENT(OUT) :: tsize
  !! number of entries copied, equal to `SIZE(obj%edgeOrient)`

  INTEGER(I4B) :: ii

  tsize = SIZE(obj%edgeOrient)

  DO ii = 1, tsize
    ans(ii) = obj%edgeOrient(ii)
  END DO

END SUBROUTINE Elemdata_GetEdgeOrient

!----------------------------------------------------------------------------
!                                                            GetCellOrient
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2025-05-10
! summary: Returns the cell orientation of the element
!
! The element stores no cell orientation.
! The routine sets `tsize` to 3 and writes 1 to `ans(1:3)`.
!
! @note
! `ans` must have at least three entries.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_GetOrientation_test_1.F90)
!
! See also: [[Elemdata_GetOrientation]]

PURE SUBROUTINE Elemdata_GetCellOrient(obj, ans, tsize)
  TYPE(Elemdata_), INTENT(IN) :: obj
  !! element data, not used
  INTEGER(I4B), INTENT(INOUT) :: ans(:)
  !! cell orientation, `ans(1:3)` is 1 on return
  INTEGER(I4B), INTENT(OUT) :: tsize
  !! number of entries written, always 3

  tsize = 3
  ans(1:3) = 1

END SUBROUTINE Elemdata_GetCellOrient

!----------------------------------------------------------------------------
!                                                            GetFaceOrient
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-10
! summary: Returns the face orientations of the element
!
! Copies the matrix `obj%faceOrient` into `ans`.
! It writes the size of the copied block to `nrow` and `ncol`.
!
! @note
! `ans` must be at least as large as `obj%faceOrient` in both
! dimensions.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_GetOrientation_test_1.F90)
!
! See also: [[Elemdata_GetOrientation]]

PURE SUBROUTINE Elemdata_GetFaceOrient(obj, ans, nrow, ncol)
  TYPE(Elemdata_), INTENT(in) :: obj
  !! element data
  INTEGER(I4B), INTENT(INOUT) :: ans(:, :)
  !! face orientations, the routine fills `ans(1:nrow, 1:ncol)`
  INTEGER(I4B), INTENT(OUT) :: nrow, ncol
  !! number of rows and columns copied

  INTEGER(I4B) :: ii, jj

  nrow = SIZE(obj%faceOrient, 1)
  ncol = SIZE(obj%faceOrient, 2)

  DO jj = 1, ncol
    DO ii = 1, nrow
      ans(ii, jj) = INT(obj%faceOrient(ii, jj), kind=I4B)
    END DO
  END DO

END SUBROUTINE Elemdata_GetFaceOrient

!----------------------------------------------------------------------------
!                                                             GetOrientation
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-10
! summary: Returns the cell, face and edge orientations of the element
!
! This routine returns all orientation data in one call.
! It works in three steps.
!
! 1. It sets `tCellOrient` to 3 and writes 1 to `cellOrient(1:3)`.
! 2. It copies the face orientations into `faceOrient`.
! 3. It copies the edge orientations into `edgeOrient`.
!
! @note
! Each output array must be at least as large as the matching data
! of `obj`. `cellOrient` needs at least three entries.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_GetOrientation_test_1.F90)
!
! See also: [[Elemdata_GetCellOrient]], [[Elemdata_GetFaceOrient]],
! [[Elemdata_GetEdgeOrient]]

PURE SUBROUTINE Elemdata_GetOrientation(obj, cellOrient, faceOrient, &
                                        edgeOrient, tCellOrient, &
                                        tFaceOrient, tEdgeOrient)
  TYPE(Elemdata_), INTENT(IN) :: obj
  !! element data
  INTEGER(I4B), INTENT(INOUT) :: cellOrient(:)
  !! cell orientation, the routine fills `cellOrient(1:tCellOrient)`
  INTEGER(I4B), INTENT(INOUT) :: faceOrient(:, :)
  !! face orientations, the routine fills
  !! `faceOrient(1:tFaceOrient(1), 1:tFaceOrient(2))`
  INTEGER(I4B), INTENT(INOUT) :: edgeOrient(:)
  !! edge orientations, the routine fills `edgeOrient(1:tEdgeOrient)`
  INTEGER(I4B), INTENT(OUT) :: tCellOrient
  !! number of entries written to `cellOrient`, always 3
  INTEGER(I4B), INTENT(OUT) :: tFaceOrient(2)
  !! number of rows and columns written to `faceOrient`
  INTEGER(I4B), INTENT(OUT) :: tEdgeOrient
  !! number of entries written to `edgeOrient`

  tCellOrient = 3
  cellOrient(1:3) = 1

  CALL Elemdata_GetFaceOrient(obj=obj, ans=faceOrient, nrow=tFaceOrient(1), &
                              ncol=tFaceOrient(2))

  CALL Elemdata_GetEdgeOrient(obj=obj, ans=edgeOrient, tsize=tEdgeOrient)

END SUBROUTINE Elemdata_GetOrientation

!----------------------------------------------------------------------------
!                                                                  FindFace
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-10
! summary: Finds the local face of the element from the face vertices
!
! Finds the face of the element that has the vertices in `faceCon`.
! The order of the vertices in `faceCon` does not matter.
! If the face exists, `isFace` is true and `localFaceNumber` holds its
! local number.
!
! `faceCon` can also have the other nodes of a face of higher order. The
! vertices must come first. The routine does not compare the other nodes
! with the face.
!
! If `onlyBoundaryElement` is true and the element is not a boundary
! element, the routine returns at once with `isFace` false.
!
! @note
! `isFace` is true when all vertices of `faceCon` belong to the element.
! The routine does not check that they form a face of the element. In
! that case `localFaceNumber` stays 0.
! @endnote
!
! Changes:
!   - 2026-12-20: The routine compares only the vertices of a face, so it
!     works for elements of higher order. Before, it read past its arrays.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_FindFace_test_1.F90)
!
! See also: [[Elemdata_FindEdge]], [[Elemdata_IsBoundaryElement]]

SUBROUTINE Elemdata_FindFace(obj, faceCon, isFace, &
                             localFaceNumber, onlyBoundaryElement)
  TYPE(Elemdata_), INTENT(IN) :: obj
  !! element data
  INTEGER(I4B), INTENT(IN) :: faceCon(:)
  !! global node numbers of the face, vertices first
  LOGICAL(LGT), INTENT(OUT) :: isFace
  !! true if the vertices of `faceCon` belong to the element
  INTEGER(I4B), INTENT(OUT) :: localFaceNumber
  !! local face number if found, else 0
  LOGICAL(LGT), INTENT(IN) :: onlyBoundaryElement
  !! if true, the search runs for a boundary element and skips others

  LOGICAL(LGT) :: isok
  INTEGER(I4B), PARAMETER :: faceopt = 1
  INTEGER(I4B) :: tFaces, localFaces0(4, TypeRefelemOpt%maxFaces), &
                  faceElemType(TypeRefelemOpt%maxFaces), iface, &
                  found(4), want(4), tsize

  isFace = .FALSE.
  localFaceNumber = 0

  IF (onlyBoundaryElement) THEN
    isok = Elemdata_IsBoundaryElement(obj=obj)
    IF (.NOT. isok) RETURN
  END IF

  isFace = faceCon .IN. obj%globalNodes

  IF (.NOT. isFace) RETURN

  ! get the local face number
  CALL RefElemGetGeoParam(elemType=obj%name, &
                          tFaces=tFaces, faceCon=localFaces0, &
                          faceOpt=faceopt, faceElemType=faceElemType, &
                          order=1_I4B)

  faceloop: DO iface = 1, tFaces

    ! number of vertices; tFaceNodes of RefElemGetGeoParam also counts the
    ! other nodes of a face of higher order
    SELECT CASE (ElementTopology(faceElemType(iface)))
    CASE (elemopt%quadrangle)
      tsize = 4
    CASE (elemopt%triangle)
      tsize = 3
    CASE (elemopt%line)
      tsize = 2
    CASE DEFAULT
      tsize = 1
    END SELECT

    isok = SIZE(faceCon) .LT. tsize
    IF (isok) CYCLE faceloop

    want(1:tsize) = Sort(faceCon(1:tsize))
    found(1:tsize) = Sort(obj%globalNodes(localFaces0(1:tsize, iface)))

    isok = ALL(found(1:tsize) .EQ. want(1:tsize))
    IF (isok) THEN
      localFaceNumber = iface
      EXIT faceloop
    END IF

  END DO faceloop

END SUBROUTINE Elemdata_FindFace

!----------------------------------------------------------------------------
!                                                           FindEdge
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Finds the local edge of the element from the edge vertices
!
! Finds the edge of the element that has the two vertices in `edgeCon`.
! The order of the vertices in `edgeCon` does not matter.
! If the edge exists, `isEdge` is true and `localEdgeNumber` holds its
! local number.
!
! If `onlyBoundaryElement` is true and the element is not a boundary
! element, the routine returns at once with `isEdge` false.
!
! @note
! `isEdge` is true when both vertices of `edgeCon` belong to the element.
! The routine does not check that they form an edge of the element. In
! that case `localEdgeNumber` stays 0.
! @endnote
!
! Changes:
!   - 2026-12-20: `onlyBoundaryElement` also accepts an element of type
!     `DOMAIN_BOUNDARY_ELEMENT`. Before, the routine skipped it.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_FindFace_test_1.F90)
!
! See also: [[Elemdata_FindFace]], [[Elemdata_IsBoundaryElement]]

SUBROUTINE Elemdata_FindEdge(obj, edgeCon, isEdge, localEdgeNumber, &
                             onlyBoundaryElement)
  TYPE(Elemdata_), INTENT(IN) :: obj
  !! element data
  INTEGER(I4B), INTENT(IN) :: edgeCon(:)
  !! global vertex numbers of the edge, the routine uses the first two
  LOGICAL(LGT), INTENT(OUT) :: isEdge
  !! true if the vertices of `edgeCon` belong to the element
  INTEGER(I4B), INTENT(OUT) :: localEdgeNumber
  !! local edge number if found, else 0
  LOGICAL(LGT), INTENT(IN) :: onlyBoundaryElement
  !! if true, the search runs for a boundary element and skips others

  LOGICAL(LGT) :: isok
  INTEGER(I4B), PARAMETER :: edgeOpt = 1
  INTEGER(I4B) :: tEdges, localEdges0(2, TypeRefelemOpt%maxEdges), &
                  iedge, found(2), want(2), aint

  isEdge = .FALSE.
  localEdgeNumber = 0

  IF (onlyBoundaryElement) THEN
    isok = Elemdata_IsBoundaryElement(obj=obj)
    IF (.NOT. isok) RETURN
  END IF

  isEdge = edgeCon .IN. obj%globalNodes

  IF (.NOT. isEdge) RETURN

  ! get the local Edge number
  CALL RefElemGetGeoParam(elemType=obj%name, tEdges=tEdges, &
                          edgeCon=localEdges0, &
                          edgeOpt=edgeOpt)

  want(1:2) = Sort(edgeCon(1:2))

  DO iedge = 1, tEdges
    found(1:2) = obj%globalNodes(localEdges0(1:2, iedge))

    IF (found(1) .GT. found(2)) THEN
      aint = found(1)
      found(1) = found(2)
      found(2) = aint
    END IF

    isok = ALL(found(1:2) .EQ. want(1:2))
    IF (isok) THEN
      localEdgeNumber = iEdge
      EXIT
    END IF

  END DO

END SUBROUTINE Elemdata_FindEdge

!----------------------------------------------------------------------------
!                                                         IsboundaryElement
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns true if the element is a boundary element
!
! An element is a boundary element when `obj%elementType` is
! `BOUNDARY_ELEMENT` or `DOMAIN_BOUNDARY_ELEMENT`.
!
! Returns:
!   ans : LOGICAL(LGT) - true for a boundary element
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_Set_test_1.F90)
!
! See also: [[Elemdata_FindFace]]

FUNCTION Elemdata_IsBoundaryElement(obj) RESULT(ans)
  TYPE(Elemdata_), INTENT(IN) :: obj
  !! element data
  LOGICAL(LGT) :: ans
  !! true for a boundary element
  ans = (obj%elementType .EQ. TypeElemdataOpt%boundary) .OR. &
        (obj%elementType .EQ. TypeElemdataOpt%domainBoundary)
END FUNCTION Elemdata_IsBoundaryElement

!----------------------------------------------------------------------------
!                                                           Elemdata_Order
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the polynomial order of the element
!
! The order follows from the element type stored in `obj%name`.
! For example, a three-node triangle has order 1.
!
! Returns:
!   ans : INTEGER(I4B) - polynomial order of the element
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/ElemData_Set_test_1.F90)
!
! See also: [[Elemdata_name]]

PURE FUNCTION Elemdata_Order(obj) RESULT(ans)
  TYPE(Elemdata_), INTENT(IN) :: obj
  !! element data
  INTEGER(I4B) :: ans
  !! polynomial order of the element
  ans = ElementOrder(obj%name)
END FUNCTION Elemdata_Order

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE Elemdata_Class

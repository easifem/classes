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
! date: 2026-10-29
! summary: TetrahedronH1HierarchicalFE public interfaces
!
! Defines the finite element type, its pointer wrapper and the procedures
! declared in this module. Implementations reside in the corresponding
! submodule.
!
MODULE TetrahedronH1HierarchicalFE_Class
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: ElemShapeData_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE TetrahedronH1FE_Class, ONLY: TetrahedronH1FE_
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE
PRIVATE

PUBLIC :: TetrahedronH1HierarchicalFE_
PUBLIC :: TetrahedronH1HierarchicalFEPointer_
PUBLIC :: TetrahedronH1HierarchicalFEPointer

PUBLIC :: FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                                TetrahedronH1HierarchicalFE_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: TetrahedronH1HierarchicalFE finite element interfaces
!
! H1 hierarchical finite element on a tetrahedron.
! It extends `TetrahedronH1FE_` and adds no data components.
!
! The cell, the four faces and the six edges have their own orders. The
! functions come in this order: vertices, edges, faces, cell. Faces have
! functions from order 3 on, the cell from order 4 on.
!
! The type overrides the binding `SetOrder`, the four bindings of the
! cell and facet shape data, and `GetFacetDOFValue` and
! `GetEdgeDOFValue`, which give boundary values. The shape functions
! follow the orientation of the edges and faces, so `FixOrientOfNptrs`
! changes nothing.
!
! Changes:
!   - 2026-12-19: Implements `SetOrder`, `GetLocalElemShapeData` and
!     `GetGlobalElemShapeData`. Adds `GetLocalFacetElemShapeData` and
!     `GetGlobalFacetElemShapeData`.
!   - 2026-12-19: Implements `GetFacetDOFValue` and `GetEdgeDOFValue`.
!
! Examples
!
! - [test 1](|classes|TetrahedronH1HierarchicalFE/examples/TetrahedronH1HierarchicalFE_EmptyConstructor_test_1.F90)
! - [test 2](|classes|FEDOF/examples/H1TetHierarchical_test_1.F90)
!   six cells with different orders
!
! See also: [[TetrahedronH1FE_]], [[AbstractFE_]]
TYPE, EXTENDS(TetrahedronH1FE_) :: TetrahedronH1HierarchicalFE_
CONTAINS
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetLocalElemShapeData => &
    obj_GetLocalElemShapeData
  !! Evaluate reference cell shape data.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetLocalFacetElemShapeData => obj_GetLocalFacetElemShapeData
  !! Evaluate reference cell traces and face shapes.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetGlobalElemShapeData => &
    obj_GetGlobalElemShapeData
  !! Map cell shape data to physical coordinates.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetGlobalFacetElemShapeData => obj_GetGlobalFacetElemShapeData
  !! Map face shapes and compute normals.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: SetOrder => obj_SetOrder
  !! Set the orders of the cell, the faces and the edges.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetFacetDOFValueFromSTFunc => obj_GetFacetDOFValueFromSTFunc
  !! Project a user function on a face.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetFacetDOFValueFromConstant => obj_GetFacetDOFValueFromConstant
  !! Project the unit constant on a face.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetEdgeDOFValueFromSTFunc => obj_GetEdgeDOFValueFromSTFunc
  !! Project a user function on an edge.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetEdgeDOFValueFromConstant => obj_GetEdgeDOFValueFromConstant
  !! Project the unit constant on an edge.
END TYPE TetrahedronH1HierarchicalFE_

!----------------------------------------------------------------------------
!                                         TetrahedronH1HierarchicalFEPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Nullable TetrahedronH1HierarchicalFE pointer wrapper
!
! Holds a pointer to a `TetrahedronH1HierarchicalFE_`. It is useful for
! arrays of pointers.
! The wrapper does not own its target. Keep another reference to the
! target if you must deallocate it.
!
TYPE :: TetrahedronH1HierarchicalFEPointer_
  CLASS(TetrahedronH1HierarchicalFE_), POINTER :: ptr => NULL()
  !! pointer to the element; null by default
END TYPE TetrahedronH1HierarchicalFEPointer_

!----------------------------------------------------------------------------
!                                  TetrahedronH1HierarchicalFEPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Allocates an empty `TetrahedronH1HierarchicalFE_`
!
! Allocates a new `TetrahedronH1HierarchicalFE_` and returns a pointer to
! it. The element is not initiated.
!
! @note
! The caller owns the pointer. Call `ans%DEALLOCATE()` to reset the
! element. Then free it with the intrinsic `DEALLOCATE`.
! @endnote
!
! Returns:
!   ans : TYPE(TetrahedronH1HierarchicalFE_), POINTER - the new element
!
! Examples
!
! - [test 1](|classes|TetrahedronH1HierarchicalFE/examples/TetrahedronH1HierarchicalFE_EmptyConstructor_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE TetrahedronH1HierarchicalFEPointer
  MODULE FUNCTION obj_TetrahedronH1HierarchicalFEPointer1() RESULT(ans)
    TYPE(TetrahedronH1HierarchicalFE_), POINTER :: ans
    !! Allocated finite element target returned to the caller.
  END FUNCTION obj_TetrahedronH1HierarchicalFEPointer1
END INTERFACE TetrahedronH1HierarchicalFEPointer

!----------------------------------------------------------------------------
!                                  TetrahedronH1HierarchicalFEPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Allocates and initiates a `TetrahedronH1HierarchicalFE_`
!
! Allocates a new scalar finite element and initiates it.
!
! The element has the topology `Tetrahedron`, the continuity `"H1"` and
! the basis family `"Hierarchical"`. The cell, the four faces and the six
! edges all have the degree `order`. The routine reads `quadratureOrder`
! as the accuracy order of the quadrature rule. It reads the first entry
! of each quadrature array.
!
! @note
! The caller owns the pointer. Call `ans%DEALLOCATE()` to reset the
! element. Then free it with the intrinsic `DEALLOCATE`.
! @endnote
!
! Returns:
!   ans : `TYPE(TetrahedronH1HierarchicalFE_), POINTER` - the new element
!
! Examples
!
! - [test 1](|classes|TetrahedronH1HierarchicalFE/examples/TetrahedronH1HierarchicalFE_Constructor_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE TetrahedronH1HierarchicalFEPointer
  MODULE FUNCTION obj_TetrahedronH1HierarchicalFEPointer2( &
    order, nsd, cellOrient, quadratureType, quadratureOrder, &
    quadratureAlpha, quadratureBeta, quadratureLambda) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial degree of the cell, the faces and the edges
    INTEGER(I4B), INTENT(IN) :: nsd
    !! number of spatial dimensions
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrient(:)
    !! cell orientation flags
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType(:)
    !! quadrature rule type
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureOrder(:)
    !! quadrature accuracy order
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureAlpha(:)
    !! Jacobi parameter `alpha` of the quadrature rule
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureBeta(:)
    !! Jacobi parameter `beta` of the quadrature rule
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureLambda(:)
    !! ultraspherical parameter `lambda` of the quadrature rule
    TYPE(TetrahedronH1HierarchicalFE_), POINTER :: ans
    !! pointer to the new, initiated element
  END FUNCTION obj_TetrahedronH1HierarchicalFEPointer2
END INTERFACE TetrahedronH1HierarchicalFEPointer

!----------------------------------------------------------------------------
!                                                          Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Deallocates a vector of `TetrahedronH1HierarchicalFE_` objects
!
! Resets each element of `obj` and then deallocates the vector.
! If `obj` is not allocated, nothing happens.
! This is a specific procedure of the generic `FiniteElementDeallocate`.
!
! Examples
!
! - [test 1](|classes|TetrahedronH1HierarchicalFE/examples/TetrahedronH1HierarchicalFE_Deallocate_test_1.F90)
!
! See also: [[Deallocate_Ptr_Vector]]

INTERFACE FiniteElementDeallocate
  MODULE SUBROUTINE Deallocate_Vector(obj)
    TYPE(TetrahedronH1HierarchicalFE_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! Allocatable finite element value vector to reset and deallocate.
  END SUBROUTINE Deallocate_Vector
END INTERFACE FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                                          Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Deallocates a vector of `TetrahedronH1HierarchicalFEPointer_`
!
! Resets the target of each associated pointer, nullifies the pointer and
! then deallocates the vector `obj`.
! If `obj` is not allocated, nothing happens.
! This is a specific procedure of the generic `FiniteElementDeallocate`.
!
! @note
! The routine does not free the targets.
! Use the intrinsic `DEALLOCATE` on them if you own them.
! @endnote
!
! Examples
!
! - [test 1](|classes|TetrahedronH1HierarchicalFE/examples/TetrahedronH1HierarchicalFE_Deallocate_test_1.F90)
!
! See also: [[Deallocate_Vector]]

INTERFACE FiniteElementDeallocate
  MODULE SUBROUTINE Deallocate_Ptr_Vector(obj)
    TYPE(TetrahedronH1HierarchicalFEPointer_), ALLOCATABLE, &
      INTENT(INOUT) :: obj(:)
    !! Allocatable pointer-wrapper vector; target allocations are not freed.
  END SUBROUTINE Deallocate_Ptr_Vector
END INTERFACE FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                               GetLocalElemShapeData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Gets the shape data on the reference tetrahedron
!
! Fills `elemsd` with the shape functions, their reference derivatives
! and the weights at the points `quad` of the reference element. The
! caller must prepare `quad` first.
!
! The functions follow the orientation of the edges and faces. See
! [[BasisOpt_:TetrahedronH1HieFE_GetLocalElemShapeData]].
!
! Changes:
!   - 2026-12-19: Implemented; it was a placeholder.
!
! Examples
!
! - [test 1](|classes|TetrahedronH1HierarchicalFE/examples/TetrahedronH1HierarchicalFE_GetLocalElemShapeData_test_1.F90)
!
! See also: [[AbstractFE_:GetLocalElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetLocalElemShapeData(obj, elemsd, quad)
    CLASS(TetrahedronH1HierarchicalFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Cell shape data, or cell traces at a facet quadrature rule.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Cell quadrature, or reference cell points restricted to a facet.
  END SUBROUTINE obj_GetLocalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                          GetLocalFacetElemShapeData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Computes shape data on one face of the reference tetrahedron
!
! Computes shape data on the local face `localFaceNumber` of the
! reference tetrahedron. A face of a tetrahedron is a triangle.
!
! 1. `elemsd` receives the cell shape functions at the face points
!    given by `quad`.
! 2. `facetElemsd` receives the triangle shape functions of the face
!    at the points given by `facetQuad`.
!
! The caller must prepare both quadrature rules. They must
! describe the same points. Call `GetFacetQuadraturePoints` to get them.
!
! The routine works on the reference tetrahedron. Use
! `GetGlobalFacetElemShapeData` to map the result to a physical element.
!
! Examples
!
! - [test 1](|classes|TetrahedronH1HierarchicalFE/examples/TetrahedronH1HierarchicalFE_GetLocalElemShapeData_test_1.F90)
!
! See also: [[TetrahedronH1HierarchicalFE_:GetLocalElemShapeData]],
! [[TetrahedronH1HierarchicalFE_:GetGlobalFacetElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetLocalFacetElemShapeData( &
    obj, elemsd, facetElemsd, quad, facetQuad, localFaceNumber)
    CLASS(TetrahedronH1HierarchicalFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Cell shape data at the face points of `quad`; the output.
    TYPE(ElemShapedata_), INTENT(INOUT) :: facetElemsd
    !! Face shape data at the points of `facetQuad`; the output.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Face points in reference tetrahedron coordinates.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: facetQuad
    !! The same points in face reference coordinates.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local face number, from 1 to 4.
  END SUBROUTINE obj_GetLocalFacetElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                                            SetOrder@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Sets the orders of the cell, the faces and the edges
!
! Sets the orders of the element and updates its number of degrees of
! freedom (DOF). It needs `order`, `anisoOrder` or `cellOrder`. Debug
! builds check this.
!
! 1. The cell takes `cellOrder`, else `anisoOrder`, else `order`.
! 2. The faces take `faceOrder`. Without it, they take `anisoOrder`, else
!    `order`, else `cellOrder`.
! 3. The edges take `edgeOrder`. Without it, they take the same order as
!    the faces.
!
! A tetrahedron has one order in all directions, so the routine reads only
! the first entry of `cellOrder` and `anisoOrder` and row 1 of
! `faceOrder`. The faces are `[1,3,2]`, `[1,2,4]`, `[1,4,3]` and
! `[2,3,4]`. The edges are 1-2, 1-3, 1-4, 2-3, 2-4 and 3-4.
!
! Formula:
!   $$ tdof = 4 + \sum_{e=1}^{6} (p_e-1)
!      + \sum_{f=1}^{4} \frac{(p_f-1)(p_f-2)}{2} $$
!   $$ + \frac{(p_c-1)(p_c-2)(p_c-3)}{6} $$
!
! Changes:
!   - 2026-12-19: Implemented; it was a placeholder.
!
! Examples
!
! - [test 1](|classes|TetrahedronH1HierarchicalFE/examples/TetrahedronH1HierarchicalFE_SetOrder_test_1.F90)
!
! See also: [[AbstractFE_:SetOrder]]

INTERFACE
  MODULE SUBROUTINE obj_SetOrder( &
    obj, order, anisoOrder, cellOrder, faceOrder, edgeOrder, tCell, tFace, &
    tEdge, errCheck)
    CLASS(TetrahedronH1HierarchicalFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order
    !! One order for all directions.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: anisoOrder(:)
    !! Orders by direction. Only the first entry is used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrder(:)
    !! Cell order in the first entry. The others are not used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrder(:, :)
    !! Face orders, three rows and one column per face. Row 1 is used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrder(:)
    !! Approximation orders on the edges.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tCell
    !! Not used: the cell has one order.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tFace
    !! Number of columns of `faceOrder` to read. Default is 4.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tEdge
    !! Number of entries of `edgeOrder` to read. Default is 6.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: errCheck
    !! If true, debug builds check the sizes of `faceOrder` and
    !! `edgeOrder`.
  END SUBROUTINE obj_SetOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetGlobalElemShapeData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Gets the shape data on a physical tetrahedron
!
! Maps the shape data `elemsd` from the reference element to the
! physical element with nodal coordinates `xij`. It sets the physical
! coordinates, the Jacobian and the physical derivatives.
!
! Before the call, fill `elemsd` and `geoelemsd` with
! `GetLocalElemShapeData` at the same quadrature points.
!
! Changes:
!   - 2026-12-19: Implemented; it was a placeholder.
!
! Examples
!
! - [test 1](|classes|TetrahedronH1HierarchicalFE/examples/TetrahedronH1HierarchicalFE_GetGlobalElemShapeData_test_1.F90)
!
! See also: [[AbstractFE_:GetGlobalElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetGlobalElemShapeData(obj, elemsd, xij, geoelemsd)
    CLASS(TetrahedronH1HierarchicalFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Cell shape data, or cell traces at a facet quadrature rule.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Physical geometry-node coordinates; coordinate directions are rows.
    TYPE(ElemShapeData_), INTENT(INOUT) :: geoelemsd
    !! Required prepared geometry shapes at matching reference points.
  END SUBROUTINE obj_GetGlobalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                         GetGlobalFacetElemShapeData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Map face shapes and compute normals
!
! Maps the reference face shape data to the physical element. It
! updates `elemsd` and `facetElemsd` for the local face
! `localFaceNumber`, and computes the outward normal of the face.
!
! Before the call, prepare the data as follows.
!
! 1. Fill `elemsd` and `facetElemsd` with
!    [[TetrahedronH1HierarchicalFE_:GetLocalFacetElemShapeData]].
! 2. Fill `geoElemsd` and `geoFacetElemsd` with the same routine on the
!    geometry element, using the same quadrature points.
!
! The face geometry is linear. It uses the three vertices of the face.
!
! Examples
!
! - [test 1](|classes|TetrahedronH1HierarchicalFE/examples/TetrahedronH1HierarchicalFE_GetGlobalElemShapeData_test_1.F90)
!
! See also: [[TetrahedronH1HierarchicalFE_:GetLocalFacetElemShapeData]],
! [[TetrahedronH1HierarchicalFE_:GetGlobalElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetGlobalFacetElemShapeData( &
    obj, elemsd, facetElemsd, localFaceNumber, geoElemsd, geoFacetElemsd, xij)
    CLASS(TetrahedronH1HierarchicalFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Reference cell shape data on the face points; physical data on
    !! output.
    TYPE(ElemShapedata_), INTENT(INOUT) :: facetElemsd
    !! Reference face shape data on input; physical data on output.
    TYPE(ElemShapedata_), INTENT(INOUT) :: geoElemsd
    !! Cell shape data of the geometry element, at the same points.
    TYPE(ElemShapedata_), INTENT(INOUT) :: geoFacetElemsd
    !! Face shape data of the geometry element, at the same points.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Physical node coordinates. Each row is a coordinate direction and
    !! each column is a geometry node.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local face number, from 1 to 4.
  END SUBROUTINE obj_GetGlobalFacetElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GetFacetDOFValue@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Project a user function on a face of a tetrahedron
!
! Projects a user function of space and time on face `localFaceNumber`
! at one time. Set the orientation of the element first. The face shape
! data must come from `GetGlobalFacetElemShapeData` for the same face.
!
! If `onlyFaceBubble` is false, the routine projects the function on all
! functions of the face: its vertices, its edges 1-2, 2-3 and 3-1,
! and its interior.
!
! If `onlyFaceBubble` is true, it returns only the DOFs inside the face.
! It does these steps.
!
! 1. It takes the function values at the three vertices of the face.
! 2. It takes the DOFs inside each edge of the face from
!    [[obj_GetEdgeDOFValueFromSTFunc]].
! 3. It projects the function minus its vertex and edge parts on the
!    interior functions of the face.
!
! Each face function is the trace of a cell function, so the values are
! in the order of the global DOFs of the face.
!
! For a vector function, `icompo` selects the component.
!
! Examples
!
! - [test 1](|classes|TetrahedronH1HierarchicalFE/examples/TetrahedronH1HierarchicalFE_GetFacetDOFValue_test_1.F90)
!
! See also: [[obj_GetEdgeDOFValueFromSTFunc]],
! [[obj_GetFacetDOFValueFromConstant]]

INTERFACE
  MODULE SUBROUTINE obj_GetFacetDOFValueFromSTFunc( &
    obj, elemsd, facetElemsd, xij, times, localFaceNumber, func, ans, tsize, &
    massMat, ipiv, funcValue, onlyFaceBubble, icompo)
    CLASS(TetrahedronH1HierarchicalFE_), INTENT(INOUT) :: obj
    !! Finite element object.
    TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd
    !! Shape data of the cell on the face. Not used.
    TYPE(ElemShapeData_), INTENT(INOUT) :: facetElemsd
    !! Global shape data of the face.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Vertex coordinates of the cell. Each column is one vertex.
    REAL(DFP), INTENT(IN) :: times
    !! Time at which `func` is evaluated.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local number of the face, from 1 to 4.
    TYPE(UserFunction_), INTENT(INOUT) :: func
    !! Scalar or vector function of `(x, y, z, t)`.
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! Coefficients. The first `tsize` entries are set.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of coefficients returned in `ans`.
    REAL(DFP), INTENT(INOUT) :: massMat(:, :)
    !! Work array for the mass matrix. It must fit the face basis.
    INTEGER(I4B), INTENT(INOUT) :: ipiv(:)
    !! Work array for the LU pivots.
    REAL(DFP), INTENT(INOUT) :: funcValue(:)
    !! Work array for values at the quadrature points of the face and
    !! of its edges.
    LOGICAL(LGT), INTENT(IN) :: onlyFaceBubble
    !! If true, return only the DOFs inside the face.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: icompo
    !! Component of a vector function. The default is 1.
  END SUBROUTINE obj_GetFacetDOFValueFromSTFunc
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GetFacetDOFValue@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Project the unit constant on a face of a tetrahedron
!
! Projects the constant function one on face `localFaceNumber`. Multiply
! the result by a constant to get the DOFs of that constant. The steps
! are those of [[obj_GetFacetDOFValueFromSTFunc]]. The vertex functions
! add up to one, so the DOFs inside the face are zero.
!
! Examples
!
! - [test 1](|classes|TetrahedronH1HierarchicalFE/examples/TetrahedronH1HierarchicalFE_GetFacetDOFValue_test_1.F90)
!
! See also: [[obj_GetFacetDOFValueFromSTFunc]]

INTERFACE
  MODULE SUBROUTINE obj_GetFacetDOFValueFromConstant( &
    obj, elemsd, facetElemsd, xij, localFaceNumber, ans, tsize, &
    massMat, ipiv, funcValue, onlyFaceBubble, icompo)
    CLASS(TetrahedronH1HierarchicalFE_), INTENT(INOUT) :: obj
    !! Finite element object.
    TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd
    !! Shape data of the cell on the face. Not used.
    TYPE(ElemShapeData_), INTENT(INOUT) :: facetElemsd
    !! Global shape data of the face.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Vertex coordinates of the cell. Each column is one vertex.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local number of the face, from 1 to 4.
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! Coefficients. The first `tsize` entries are set.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of coefficients returned in `ans`.
    REAL(DFP), INTENT(INOUT) :: massMat(:, :)
    !! Work array for the mass matrix. It must fit the face basis.
    INTEGER(I4B), INTENT(INOUT) :: ipiv(:)
    !! Work array for the LU pivots.
    REAL(DFP), INTENT(INOUT) :: funcValue(:)
    !! Work array for values at the quadrature points of the face and
    !! of its edges.
    LOGICAL(LGT), INTENT(IN) :: onlyFaceBubble
    !! If true, return only the DOFs inside the face.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: icompo
    !! Not used.
  END SUBROUTINE obj_GetFacetDOFValueFromConstant
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetEdgeDOFValue@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Project a user function on an edge of a tetrahedron
!
! Projects a user function of space and time on edge `localEdgeNumber`
! at one time. It returns the DOFs inside the edge, in the order of the
! global DOFs of the edge. Set the orientation of the element first.
!
! The routine takes the function values at the two vertices of the edge.
! It then projects the function minus its vertex part on the interior
! functions of the edge. Each edge has its own order.
!
! For a vector function, `icompo` selects the component.
!
! Examples
!
! - [test 1](|classes|TetrahedronH1HierarchicalFE/examples/TetrahedronH1HierarchicalFE_GetEdgeDOFValue_test_1.F90)
!
! See also: [[obj_GetFacetDOFValueFromSTFunc]],
! [[obj_GetEdgeDOFValueFromConstant]]

INTERFACE
  MODULE SUBROUTINE obj_GetEdgeDOFValueFromSTFunc( &
    obj, xij, times, localEdgeNumber, func, ans, tsize, massMat, ipiv, &
    funcValue, icompo)
    CLASS(TetrahedronH1HierarchicalFE_), INTENT(INOUT) :: obj
    !! Finite element object.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Vertex coordinates of the cell. Each column is one vertex.
    REAL(DFP), INTENT(IN) :: times
    !! Time at which `func` is evaluated.
    INTEGER(I4B), INTENT(IN) :: localEdgeNumber
    !! Local number of the edge, from 1 to 6.
    TYPE(UserFunction_), INTENT(INOUT) :: func
    !! Scalar or vector function of `(x, y, z, t)`.
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! DOF values inside the edge. The first `tsize` entries are set.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of values returned in `ans`.
    REAL(DFP), INTENT(INOUT) :: massMat(:, :)
    !! Work array for the mass matrix. It must fit the edge basis.
    INTEGER(I4B), INTENT(INOUT) :: ipiv(:)
    !! Work array for the LU pivots.
    REAL(DFP), INTENT(INOUT) :: funcValue(:)
    !! Work array for values at the quadrature points of the edge.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: icompo
    !! Component of a vector function. The default is 1.
  END SUBROUTINE obj_GetEdgeDOFValueFromSTFunc
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetEdgeDOFValue@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Project the unit constant on an edge of a tetrahedron
!
! Projects the constant function one on edge `localEdgeNumber`. Multiply
! the result by a constant to get the DOFs of that constant. The steps
! are those of [[obj_GetEdgeDOFValueFromSTFunc]]. The vertex functions
! add up to one, so the DOFs inside the edge are zero.
!
! Examples
!
! - [test 1](|classes|TetrahedronH1HierarchicalFE/examples/TetrahedronH1HierarchicalFE_GetEdgeDOFValue_test_1.F90)
!
! See also: [[obj_GetEdgeDOFValueFromSTFunc]]

INTERFACE
  MODULE SUBROUTINE obj_GetEdgeDOFValueFromConstant( &
    obj, xij, localEdgeNumber, ans, tsize, massMat, ipiv, funcValue)
    CLASS(TetrahedronH1HierarchicalFE_), INTENT(INOUT) :: obj
    !! Finite element object.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Vertex coordinates of the cell. Each column is one vertex.
    INTEGER(I4B), INTENT(IN) :: localEdgeNumber
    !! Local number of the edge, from 1 to 6.
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! DOF values inside the edge. The first `tsize` entries are set.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of values returned in `ans`.
    REAL(DFP), INTENT(INOUT) :: massMat(:, :)
    !! Work array for the mass matrix. It must fit the edge basis.
    INTEGER(I4B), INTENT(INOUT) :: ipiv(:)
    !! Work array for the LU pivots.
    REAL(DFP), INTENT(INOUT) :: funcValue(:)
    !! Work array for values at the quadrature points of the edge.
  END SUBROUTINE obj_GetEdgeDOFValueFromConstant
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE TetrahedronH1HierarchicalFE_Class

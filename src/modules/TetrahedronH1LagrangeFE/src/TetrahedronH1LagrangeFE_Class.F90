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
! summary: TetrahedronH1LagrangeFE public interfaces
!
! Defines the finite element type, its pointer wrapper and the procedures
! declared in this module. Implementations reside in the corresponding
! submodule.
!
MODULE TetrahedronH1LagrangeFE_Class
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

PUBLIC :: TetrahedronH1LagrangeFE_
PUBLIC :: TetrahedronH1LagrangeFEPointer_
PUBLIC :: TetrahedronH1LagrangeFEPointer

PUBLIC :: FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                                    TetrahedronH1LagrangeFE_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: TetrahedronH1LagrangeFE finite element interfaces
!
! H1 Lagrange finite element on a tetrahedron.
! It extends `TetrahedronH1FE_` and adds no data components.
! It overrides the shape data methods, `SetOrder` and the methods that
! project boundary data on a face or an edge.
!
! Changes:
!   - 2026-12-17: Implement the shape data methods and `SetOrder`
!   - 2026-12-17: Implement `GetFacetDOFValue` and `GetEdgeDOFValue`
!
! Examples
!
! - [test 1](|classes|TetrahedronH1LagrangeFE/examples/TetrahedronH1LagrangeFE_EmptyConstructor_test_1.F90)
! - [test 2](|classes|TetrahedronH1LagrangeFE/examples/TetrahedronH1LagrangeFE_Shapes_test_1.F90)
!
TYPE, EXTENDS(TetrahedronH1FE_) :: TetrahedronH1LagrangeFE_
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
  !! Set the tetrahedron Lagrange polynomial degree.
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
END TYPE TetrahedronH1LagrangeFE_

!----------------------------------------------------------------------------
!                                             TetrahedronH1LagrangeFEPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Nullable TetrahedronH1LagrangeFE pointer wrapper
!
! Holds a pointer to a `TetrahedronH1LagrangeFE_`. It is useful for
! arrays of pointers.
! The wrapper does not own its target. Keep another reference to the
! target if you must deallocate it.
!
TYPE :: TetrahedronH1LagrangeFEPointer_
  CLASS(TetrahedronH1LagrangeFE_), POINTER :: ptr => NULL()
  !! pointer to the element; null by default
END TYPE TetrahedronH1LagrangeFEPointer_

!----------------------------------------------------------------------------
!                                      TetrahedronH1LagrangeFEPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Allocates an empty `TetrahedronH1LagrangeFE_` and returns a pointer
!
! Allocates a new `TetrahedronH1LagrangeFE_` and returns a pointer to it.
! The element is not initiated.
!
! @note
! The caller owns the pointer. Call `ans%DEALLOCATE()` to reset the
! element. Then free it with the intrinsic `DEALLOCATE`.
! @endnote
!
! Returns:
!   ans : TYPE(TetrahedronH1LagrangeFE_), POINTER - the new element
!
! Examples
!
! - [test 1](|classes|TetrahedronH1LagrangeFE/examples/TetrahedronH1LagrangeFE_EmptyConstructor_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE TetrahedronH1LagrangeFEPointer
  MODULE FUNCTION obj_TetrahedronH1LagrangeFEPointer1() RESULT(ans)
    TYPE(TetrahedronH1LagrangeFE_), POINTER :: ans
    !! Allocated finite element target returned to the caller.
  END FUNCTION obj_TetrahedronH1LagrangeFEPointer1
END INTERFACE TetrahedronH1LagrangeFEPointer

!----------------------------------------------------------------------------
!                                      TetrahedronH1LagrangeFEPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Allocates and initiates a `TetrahedronH1LagrangeFE_`
!
! Allocates a new scalar finite element and initiates it.
!
! The element has the topology `Tetrahedron`, the continuity `"H1"` and
! the basis family `"Lagrange"`. The routine reads `quadratureOrder` as
! the accuracy order of the quadrature rule. It reads the first entry of
! each quadrature array.
!
! @note
! The caller owns the pointer. Call `ans%DEALLOCATE()` to reset the
! element. Then free it with the intrinsic `DEALLOCATE`.
! @endnote
!
! Returns:
!   ans : `TYPE(TetrahedronH1LagrangeFE_), POINTER` - the new element
!
! Examples
!
! - [test 1](|classes|TetrahedronH1LagrangeFE/examples/TetrahedronH1LagrangeFE_Constructor_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE TetrahedronH1LagrangeFEPointer
  MODULE FUNCTION obj_TetrahedronH1LagrangeFEPointer2( &
    order, nsd, ipType, basisType, alpha, beta, lambda, cellOrient, &
    quadratureType, quadratureOrder, quadratureAlpha, quadratureBeta, &
    quadratureLambda) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial degree of the element
    INTEGER(I4B), INTENT(IN) :: nsd
    !! number of spatial dimensions
    INTEGER(I4B), INTENT(IN) :: ipType
    !! interpolation point type
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType(:)
    !! polynomial basis types
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha(:)
    !! Jacobi parameter `alpha` of the basis
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta(:)
    !! Jacobi parameter `beta` of the basis
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda(:)
    !! ultraspherical parameter `lambda` of the basis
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
    TYPE(TetrahedronH1LagrangeFE_), POINTER :: ans
    !! pointer to the new, initiated element
  END FUNCTION obj_TetrahedronH1LagrangeFEPointer2
END INTERFACE TetrahedronH1LagrangeFEPointer

!----------------------------------------------------------------------------
!                                                          Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Deallocates a vector of `TetrahedronH1LagrangeFE_` objects
!
! Resets each element of `obj` and then deallocates the vector.
! If `obj` is not allocated, nothing happens.
! This is a specific procedure of the generic `FiniteElementDeallocate`.
!
! Examples
!
! - [test 1](|classes|TetrahedronH1LagrangeFE/examples/TetrahedronH1LagrangeFE_Deallocate_test_1.F90)
!
! See also: [[Deallocate_Ptr_Vector]]

INTERFACE FiniteElementDeallocate
  MODULE SUBROUTINE Deallocate_Vector(obj)
    TYPE(TetrahedronH1LagrangeFE_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! Allocatable finite element value vector to reset and deallocate.
  END SUBROUTINE Deallocate_Vector
END INTERFACE FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                                          Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Deallocates a vector of `TetrahedronH1LagrangeFEPointer_`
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
! - [test 1](|classes|TetrahedronH1LagrangeFE/examples/TetrahedronH1LagrangeFE_Deallocate_test_1.F90)
!
! See also: [[Deallocate_Vector]]

INTERFACE FiniteElementDeallocate
  MODULE SUBROUTINE Deallocate_Ptr_Vector(obj)
    TYPE(TetrahedronH1LagrangeFEPointer_), ALLOCATABLE, &
      INTENT(INOUT) :: obj(:)
    !! Allocatable pointer-wrapper vector; target allocations are not freed.
  END SUBROUTINE Deallocate_Ptr_Vector
END INTERFACE FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                               GetLocalElemShapeData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Computes shape data on the reference tetrahedron
!
! Computes the shape functions at the quadrature points `quad`. The
! result holds the basis values, their reference derivatives and the
! quadrature weights.
!
! The caller prepares `quad`, for example with `GetQuadraturePoints`.
! The routine works on the reference tetrahedron. Use
! `GetGlobalElemShapeData` to map the result to a physical element.
!
! Changes:
!   - 2026-12-17: Implemented
!
! Examples
!
! - [test 1](|classes|TetrahedronH1LagrangeFE/examples/TetrahedronH1LagrangeFE_GetLocalElemShapeData_test_1.F90)
! - [test 2](|classes|TetrahedronH1LagrangeFE/examples/TetrahedronH1LagrangeFE_Shapes_test_1.F90)
!
! See also: [[TetrahedronH1LagrangeFE_:GetLocalFacetElemShapeData]],
! [[TetrahedronH1LagrangeFE_:GetGlobalElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetLocalElemShapeData(obj, elemsd, quad)
    CLASS(TetrahedronH1LagrangeFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Cell shape data at the points of `quad`; the output.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Quadrature points on the reference tetrahedron.
  END SUBROUTINE obj_GetLocalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                          GetLocalFacetElemShapeData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Computes shape data on one face of the reference tetrahedron
!
! Computes shape data on the local face `localFaceNumber` of the
! reference tetrahedron. A face of a tetrahedron is a triangle.
!
! 1. `elemsd` receives the cell shape functions at the face points
!    given by `quad`.
! 2. `facetElemsd` receives the triangle shape functions of the face at
!    the points given by `facetQuad`.
!
! The caller must prepare both quadrature rules. They must
! describe the same points. Call `GetFacetQuadraturePoints` to get them.
!
! The routine works on the reference tetrahedron. Use
! `GetGlobalFacetElemShapeData` to map the result to a physical element.
!
! Examples
!
! - [test 1](|classes|TetrahedronH1LagrangeFE/examples/TetrahedronH1LagrangeFE_Shapes_test_1.F90)
!
! See also: [[TetrahedronH1LagrangeFE_:GetLocalElemShapeData]],
! [[TetrahedronH1LagrangeFE_:GetGlobalFacetElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetLocalFacetElemShapeData( &
    obj, elemsd, facetElemsd, quad, facetQuad, localFaceNumber)
    CLASS(TetrahedronH1LagrangeFE_), INTENT(INOUT) :: obj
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
!                                                         GetOrder@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Set the tetrahedron Lagrange polynomial degree
!
! Sets the polynomial degree of the element and updates its number of
! degrees of freedom (DOF).
!
! The element uses one isotropic degree. The routine picks it from the
! first argument present in this list.
!
! 1. `order`
! 2. `anisoOrder(1)`
! 3. `cellOrder(1)`
!
! The other arguments are not used. In a debug build, the routine raises an
! error if none of the three is present.
!
! @note
! This routine does not change the quadrature rule.
! @endnote
!
! Changes:
!   - 2026-12-17: Implemented
!
! Examples
!
! - [test 1](|classes|TetrahedronH1LagrangeFE/examples/TetrahedronH1LagrangeFE_SetOrder_test_1.F90)
!
! See also: [[TetrahedronH1LagrangeFE_]]

INTERFACE
  MODULE SUBROUTINE obj_SetOrder( &
    obj, order, anisoOrder, cellOrder, faceOrder, edgeOrder, tCell, tFace, &
    tEdge, errCheck)
    CLASS(TetrahedronH1LagrangeFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order
    !! Polynomial degree; used first if present.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: anisoOrder(:)
    !! Anisotropic orders; only `anisoOrder(1)` is used, if `order` is absent.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrder(:)
    !! Cell orders; only `cellOrder(1)` is used, if the others are absent.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrder(:, :)
    !! Not used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrder(:)
    !! Not used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tCell
    !! Not used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tFace
    !! Not used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tEdge
    !! Not used.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: errCheck
    !! Not used.
  END SUBROUTINE obj_SetOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                          GetGlobalElemShapeData@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Maps cell shape data to the physical tetrahedron
!
! Maps the reference shape data in `elemsd` to the physical element.
! It sets the physical coordinates, the Jacobian and the physical
! derivatives. The geometry comes from the node coordinates `xij` and
! the geometry shape data `geoelemsd`.
!
! Before the call, fill `elemsd` and `geoelemsd` with
! `GetLocalElemShapeData` at the same quadrature points.
!
! Changes:
!   - 2026-12-17: Implemented
!
! Examples
!
! - [test 1](|classes|TetrahedronH1LagrangeFE/examples/TetrahedronH1LagrangeFE_GetGlobalElemShapeData_test_1.F90)
! - [test 2](|classes|TetrahedronH1LagrangeFE/examples/TetrahedronH1LagrangeFE_Shapes_test_1.F90)
!
! See also: [[TetrahedronH1LagrangeFE_:GetLocalElemShapeData]],
! [[TetrahedronH1LagrangeFE_:GetGlobalFacetElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetGlobalElemShapeData(obj, elemsd, xij, geoelemsd)
    CLASS(TetrahedronH1LagrangeFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Reference cell shape data on input; physical data on output.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Physical node coordinates. Each row is a coordinate direction and
    !! each column is a geometry node.
    TYPE(ElemShapeData_), INTENT(INOUT) :: geoelemsd
    !! Cell shape data of the geometry element, at the same points.
  END SUBROUTINE obj_GetGlobalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                         GetGlobalFacetElemShapeData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Map face shapes and compute normals
!
! Maps the reference face shape data to the physical element. It
! updates `elemsd` and `facetElemsd` for the local face
! `localFaceNumber`, and computes the outward normal of the face.
!
! Before the call, prepare the data as follows.
!
! 1. Fill `elemsd` and `facetElemsd` with
!    [[TetrahedronH1LagrangeFE_:GetLocalFacetElemShapeData]].
! 2. Fill `geoElemsd` and `geoFacetElemsd` with the same routine on the
!    geometry element, using the same quadrature points.
!
! The face geometry is linear. It uses the three vertices of the face.
!
! The face functions follow the facet DOFs of `GetFacetConnectivity`:
! face function `k` belongs to facet DOF `k`. For order 3 and above the
! routine reorders them for the edge and face orientation, as it does
! for the cell functions.
! See [[BasisOpt_:TetrahedronH1LagFE_GetGlobalFacetElemShapeData]].
!
! Changes:
!   - 2026-12-22: The face functions follow the facet DOFs for order 3
!     and above.
!
! Examples
!
! - [test 1](|classes|TetrahedronH1LagrangeFE/examples/TetrahedronH1LagrangeFE_Shapes_test_1.F90)
!
! See also: [[TetrahedronH1LagrangeFE_:GetLocalFacetElemShapeData]],
! [[TetrahedronH1LagrangeFE_:GetGlobalElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetGlobalFacetElemShapeData( &
    obj, elemsd, facetElemsd, localFaceNumber, geoElemsd, geoFacetElemsd, xij)
    CLASS(TetrahedronH1LagrangeFE_), INTENT(INOUT) :: obj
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
!
!----------------------------------------------------------------------------

!----------------------------------------------------------------------------
!                                                    GetFacetDOFValue@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Project a user function on a face of a tetrahedron
!
! Projects a user function of space and time on face `localFaceNumber`
! at one time. The face shape data must come from
! `GetGlobalFacetElemShapeData` for the same face.
!
! If `onlyFaceBubble` is false, the routine projects the function on all
! functions of the face.
!
! If `onlyFaceBubble` is true, it returns only the DOFs inside the face.
! It does these steps.
!
! 1. It takes the function values at the three vertices of the face.
! 2. On each edge of the face it projects the function minus its vertex
!    part on the interior functions of the edge. This gives the same
!    edge values as [[obj_GetEdgeDOFValueFromSTFunc]].
! 3. It projects the function minus its vertex and edge parts on the
!    interior functions of the face.
! 4. The face shape data already follow the global DOFs of the face, so
!    the values are in global order. The edge values of step 2 follow
!    the global direction of each edge.
!
! For a vector function, `icompo` selects the component.
!
! Changes:
!   - 2026-12-17: Supports orders above 3 with `onlyFaceBubble`.
!   - 2026-12-22: The face shape data are in global order, so the routine
!     no longer permutes the face DOFs.
!
! Examples
!
! - [test 1](|classes|TetrahedronH1LagrangeFE/examples/TetrahedronH1LagrangeFE_GetFacetDOFValue_test_1.F90)
!
! See also: [[obj_GetEdgeDOFValueFromSTFunc]],
! [[obj_GetFacetDOFValueFromConstant]]

INTERFACE
  MODULE SUBROUTINE obj_GetFacetDOFValueFromSTFunc( &
    obj, elemsd, facetElemsd, xij, times, localFaceNumber, func, ans, tsize, &
    massMat, ipiv, funcValue, onlyFaceBubble, icompo)
    CLASS(TetrahedronH1LagrangeFE_), INTENT(INOUT) :: obj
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
! date: 2026-12-17
! summary: Project the unit constant on a face of a tetrahedron
!
! Projects the constant function one on face `localFaceNumber`. Multiply
! the result by a constant to get the DOFs of that constant. The steps
! are those of [[obj_GetFacetDOFValueFromSTFunc]].
!
! Changes:
!   - 2026-12-17: Supports orders above 3 with `onlyFaceBubble`.
!   - 2026-12-22: The face shape data are in global order, so the routine
!     no longer permutes the face DOFs.
!
! Examples
!
! - [test 1](|classes|TetrahedronH1LagrangeFE/examples/TetrahedronH1LagrangeFE_GetFacetDOFValue_test_1.F90)
!
! See also: [[obj_GetFacetDOFValueFromSTFunc]]

INTERFACE
  MODULE SUBROUTINE obj_GetFacetDOFValueFromConstant( &
    obj, elemsd, facetElemsd, xij, localFaceNumber, ans, tsize, &
    massMat, ipiv, funcValue, onlyFaceBubble, icompo)
    CLASS(TetrahedronH1LagrangeFE_), INTENT(INOUT) :: obj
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
! date: 2026-12-17
! summary: Project a user function on an edge of a tetrahedron
!
! Projects a user function of space and time on edge `localEdgeNumber`
! at one time. It returns the DOFs inside the edge, in the order of the
! global DOFs of the edge. Set the orientation of the element first.
!
! The routine takes the function values at the two vertices of the edge.
! It then projects the function minus its vertex part on the interior
! functions of the edge.
!
! For a vector function, `icompo` selects the component.
!
! Examples
!
! - [test 1](|classes|TetrahedronH1LagrangeFE/examples/TetrahedronH1LagrangeFE_GetEdgeDOFValue_test_1.F90)
!
! See also: [[obj_GetFacetDOFValueFromSTFunc]],
! [[obj_GetEdgeDOFValueFromConstant]]

INTERFACE
  MODULE SUBROUTINE obj_GetEdgeDOFValueFromSTFunc( &
    obj, xij, times, localEdgeNumber, func, ans, tsize, massMat, ipiv, &
    funcValue, icompo)
    CLASS(TetrahedronH1LagrangeFE_), INTENT(INOUT) :: obj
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
! date: 2026-12-17
! summary: Project the unit constant on an edge of a tetrahedron
!
! Projects the constant function one on edge `localEdgeNumber`. Multiply
! the result by a constant to get the DOFs of that constant. The steps
! are those of [[obj_GetEdgeDOFValueFromSTFunc]].
!
! Examples
!
! - [test 1](|classes|TetrahedronH1LagrangeFE/examples/TetrahedronH1LagrangeFE_GetEdgeDOFValue_test_1.F90)
!
! See also: [[obj_GetEdgeDOFValueFromSTFunc]]

INTERFACE
  MODULE SUBROUTINE obj_GetEdgeDOFValueFromConstant( &
    obj, xij, localEdgeNumber, ans, tsize, massMat, ipiv, funcValue)
    CLASS(TetrahedronH1LagrangeFE_), INTENT(INOUT) :: obj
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

END MODULE TetrahedronH1LagrangeFE_Class

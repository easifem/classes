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
! summary: QuadrangleH1HierarchicalFE public interfaces
!
! Defines the finite element type, its pointer wrapper and the procedures
! declared in this module. Implementations reside in the corresponding
! submodule.
!
MODULE QuadrangleH1HierarchicalFE_Class
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: ElemShapeData_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE QuadrangleH1FE_Class, ONLY: QuadrangleH1FE_
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE
PRIVATE

PUBLIC :: QuadrangleH1HierarchicalFE_
PUBLIC :: QuadrangleH1HierarchicalFEPointer_
PUBLIC :: QuadrangleH1HierarchicalFEPointer

PUBLIC :: FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                                QuadrangleH1HierarchicalFE_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: QuadrangleH1HierarchicalFE finite element interfaces
!
! Hierarchical H1 finite element on a quadrangle.
!
! The type extends [[QuadrangleH1FE_]] and adds no components. It
! inherits the initialization state and the basis options `opt`. It
! overrides the shape data methods and `SetOrder`.
!
! The functions [[QuadrangleH1HierarchicalFEPointer]] give the caller
! ownership of the new object. Reset an object with its `DEALLOCATE`
! binding. Then free it with the intrinsic `DEALLOCATE`.
!
TYPE, EXTENDS(QuadrangleH1FE_) :: QuadrangleH1HierarchicalFE_
CONTAINS
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetLocalElemShapeData => &
    obj_GetLocalElemShapeData
  !! Evaluate reference cell shape data.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetLocalFacetElemShapeData => obj_GetLocalFacetElemShapeData
  !! Evaluate reference cell traces and facet shapes.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetGlobalElemShapeData => &
    obj_GetGlobalElemShapeData
  !! Map cell shape data to physical coordinates.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetGlobalFacetElemShapeData => obj_GetGlobalFacetElemShapeData
  !! Map facet shapes and compute normals.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: SetOrder => obj_SetOrder
  !! Update quadrangle hierarchical degrees and DOF count.
END TYPE QuadrangleH1HierarchicalFE_

!----------------------------------------------------------------------------
!                                          QuadrangleH1HierarchicalFEPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Nullable QuadrangleH1HierarchicalFE pointer wrapper
!
! Holds one pointer to a [[QuadrangleH1HierarchicalFE_]] object.
! Use it to build arrays of pointers.
!
! The pointer `ptr` is null at the start. The wrapper does not own its
! target. Keep another reference to free the target later.
!
! Examples
!
! - [test 1](|classes|QuadrangleH1HierarchicalFE/examples/QuadrangleH1HierarchicalFE_Deallocate_test_1.F90)
!
TYPE :: QuadrangleH1HierarchicalFEPointer_
  CLASS(QuadrangleH1HierarchicalFE_), POINTER :: ptr => NULL()
END TYPE QuadrangleH1HierarchicalFEPointer_

!----------------------------------------------------------------------------
!                                   QuadrangleH1HierarchicalFEPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Allocate an uninitialized finite element target
!
! Allocates a new, uninitialized finite element and returns a pointer
! to it.
!
! The routine does not call `Initiate`. The caller owns the result.
! Call its `DEALLOCATE` binding, then the intrinsic `DEALLOCATE`, when
! done.
!
! Returns:
!   ans : TYPE(QuadrangleH1HierarchicalFE_) - pointer to the new element
!
! Examples
!
! - [test 1](|classes|QuadrangleH1HierarchicalFE/examples/QuadrangleH1HierarchicalFE_EmptyConstructor_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE QuadrangleH1HierarchicalFEPointer
  MODULE FUNCTION obj_QuadrangleH1HierarchicalFEPointer1() RESULT(ans)
    TYPE(QuadrangleH1HierarchicalFE_), POINTER :: ans
    !! Pointer to the new element.
  END FUNCTION obj_QuadrangleH1HierarchicalFEPointer1
END INTERFACE QuadrangleH1HierarchicalFEPointer

!----------------------------------------------------------------------------
!                                                      HierarchicalFE@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-24
! summary: Allocate and initialize a finite element target
!
! Allocates a new scalar finite element and initializes it.
!
! The element has the topology `Quadrangle`, the continuity `"H1"` and
! the basis family `"Hierarchical"`. The routine reads `quadratureOrder`
! as accuracy orders of the quadrature rule. The caller owns the result.
! Call its `DEALLOCATE` binding, then the intrinsic `DEALLOCATE`, when
! done.
!
! Returns:
!   ans : TYPE(QuadrangleH1HierarchicalFE_) - pointer to the new element
!
! Examples
!
! - [test 1](|classes|QuadrangleH1HierarchicalFE/examples/QuadrangleH1HierarchicalFE_Constructor_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE QuadrangleH1HierarchicalFEPointer
  MODULE FUNCTION obj_QuadrangleH1HierarchicalFEPointer2( &
    cellOrder, faceOrder, nsd, cellOrient, faceOrient, &
    quadratureIsHomogeneous, quadratureType, quadratureOrder, &
    quadratureAlpha, quadratureBeta, quadratureLambda) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: cellOrder(:)
    !! Cell polynomial degrees.
    INTEGER(I4B), INTENT(IN) :: faceOrder(:, :)
    !! Facet polynomial degrees, three rows and one column per facet.
    INTEGER(I4B), INTENT(IN) :: nsd
    !! Number of spatial dimensions.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrient(3)
    !! Cell orientation flags.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrient(:, :)
    !! Facet orientation flags, three rows and one column per facet.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: quadratureIsHomogeneous
    !! If true, the quadrature settings are the same in all directions.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType(:)
    !! Quadrature rule types.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureOrder(:)
    !! Quadrature accuracy orders.
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureAlpha(:)
    !! Jacobi parameter `alpha` of the quadrature rule.
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureBeta(:)
    !! Jacobi parameter `beta` of the quadrature rule.
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureLambda(:)
    !! Ultraspherical parameter `lambda` of the quadrature rule.
    TYPE(QuadrangleH1HierarchicalFE_), POINTER :: ans
    !! Pointer to the new element.
  END FUNCTION obj_QuadrangleH1HierarchicalFEPointer2
END INTERFACE QuadrangleH1HierarchicalFEPointer

!----------------------------------------------------------------------------
!                                                          Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Deallocates a vector of `QuadrangleH1HierarchicalFE_` objects
!
! Resets each element of `obj` and then deallocates the vector.
! If `obj` is not allocated, nothing happens.
! This is a specific procedure of the generic `FiniteElementDeallocate`.
!
! Examples
!
! - [test 1](|classes|QuadrangleH1HierarchicalFE/examples/QuadrangleH1HierarchicalFE_Deallocate_test_1.F90)
!
! See also: [[Deallocate_Ptr_Vector]]

INTERFACE FiniteElementDeallocate
  MODULE SUBROUTINE Deallocate_Vector(obj)
    TYPE(QuadrangleH1HierarchicalFE_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! Allocatable finite element value vector to reset and deallocate.
  END SUBROUTINE Deallocate_Vector
END INTERFACE FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                                          Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Deallocates a vector of `QuadrangleH1HierarchicalFEPointer_`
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
! - [test 1](|classes|QuadrangleH1HierarchicalFE/examples/QuadrangleH1HierarchicalFE_Deallocate_test_1.F90)
!
! See also: [[Deallocate_Vector]]

INTERFACE FiniteElementDeallocate
  MODULE SUBROUTINE Deallocate_Ptr_Vector(obj)
    TYPE(QuadrangleH1HierarchicalFEPointer_), ALLOCATABLE, &
      INTENT(INOUT) :: obj(:)
    !! Allocatable pointer-wrapper vector; target allocations are not freed.
  END SUBROUTINE Deallocate_Ptr_Vector
END INTERFACE FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                            GetLocalElemShapeData@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Evaluate reference cell shape data
!
! Computes the shape data of the cell in reference coordinates.
!
! The caller must prepare `quad` first. The routine gives the basis
! values, the reference derivatives and the weights at the points of
! `quad`. It does not map them to physical coordinates. Use
! [[QuadrangleH1HierarchicalFE_:GetGlobalElemShapeData]] for that.
!
! Examples
!
! - [test 1](|classes|QuadrangleH1HierarchicalFE/examples/QuadrangleH1HierarchicalFE_Shapes_test_1.F90)
!   local and global cell and facet shape data
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetLocalElemShapeData(obj, elemsd, quad)
    CLASS(QuadrangleH1HierarchicalFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Receives the cell shape data.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Quadrature points in the reference cell.
  END SUBROUTINE obj_GetLocalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                         GetLocalFacetElemShapeData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Evaluate reference cell traces and facet shapes
!
! Computes the shape data of the cell and of one of its facets in
! reference coordinates.
!
! The caller must prepare `quad` and `facetQuad` first. They must
! describe the same points, one on the cell and one on the facet. The
! routine gives the basis values, derivatives and weights on the facet
! `localFaceNumber`.
!
! Examples
!
! - [test 1](|classes|QuadrangleH1HierarchicalFE/examples/QuadrangleH1HierarchicalFE_Shapes_test_1.F90)
!   local and global cell and facet shape data
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetLocalFacetElemShapeData( &
    obj, elemsd, facetElemsd, quad, facetQuad, localFaceNumber)
    CLASS(QuadrangleH1HierarchicalFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Receives the cell shape data at the facet points.
    TYPE(ElemShapedata_), INTENT(INOUT) :: facetElemsd
    !! Receives the facet shape data.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Quadrature points in the reference cell, restricted to the facet.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: facetQuad
    !! The same points in the reference coordinates of the facet.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! One-based local number of the facet.
  END SUBROUTINE obj_GetLocalFacetElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetGlobalElemShapeData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Map cell shape data to physical coordinates
!
! Maps the cell shape data to physical coordinates.
!
! The local shape data of the element and of the geometry must already
! exist, at the same reference points. Use
! [[QuadrangleH1HierarchicalFE_:GetLocalElemShapeData]] to prepare them.
! The routine uses `xij` and the geometry shape data to compute the
! physical coordinates, the Jacobian and the derivatives.
!
! Examples
!
! - [test 1](|classes|QuadrangleH1HierarchicalFE/examples/QuadrangleH1HierarchicalFE_Shapes_test_1.F90)
!   local and global cell and facet shape data
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetGlobalElemShapeData(obj, elemsd, xij, geoelemsd)
    CLASS(QuadrangleH1HierarchicalFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Cell shape data. On input it holds the local data.
    !! On output it also holds the physical data.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Physical coordinates of the geometry nodes. Each column is a node.
    TYPE(ElemShapeData_), INTENT(INOUT) :: geoelemsd
    !! Local shape data of the geometry at the same reference points.
  END SUBROUTINE obj_GetGlobalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                        GetGlobalFacetElemShapeData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-16
! summary: Map facet shapes and compute normals
!
! Maps the facet shape data to physical coordinates and computes the
! facet normals.
!
! The local data of the cell, the facet and the geometry must already
! exist, at the same reference points. Use
! [[QuadrangleH1HierarchicalFE_:GetLocalFacetElemShapeData]] to prepare
! them. `xij` holds the physical coordinates of the geometry nodes. The
! geometry of a facet is a straight line between its two end points.
!
! Examples
!
! - [test 1](|classes|QuadrangleH1HierarchicalFE/examples/QuadrangleH1HierarchicalFE_Shapes_test_1.F90)
!   local and global cell and facet shape data
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetGlobalFacetElemShapeData( &
    obj, elemsd, facetElemsd, localFaceNumber, geoElemsd, geoFacetElemsd, xij)
    CLASS(QuadrangleH1HierarchicalFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Cell shape data at the facet points. It is updated.
    TYPE(ElemShapedata_), INTENT(INOUT) :: facetElemsd
    !! Facet shape data. It is updated and receives the normals.
    TYPE(ElemShapedata_), INTENT(INOUT) :: geoElemsd
    !! Cell shape data of the geometry at the same reference points.
    TYPE(ElemShapedata_), INTENT(INOUT) :: geoFacetElemsd
    !! Facet shape data of the geometry at the same reference points.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Physical coordinates of the geometry nodes. Each column is a node.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! One-based local number of the facet.
  END SUBROUTINE obj_GetGlobalFacetElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                                           GetOrder@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Update quadrangle hierarchical degrees and DOF count
!
! Sets the polynomial degrees of the element and updates its number of
! degrees of freedom (DOFs).
!
! 1. The cell degrees come from the first argument present in this list:
!    `cellOrder`, `anisoOrder`, `order`.
! 2. The facet degrees come from the first argument present in this
!    list: `faceOrder`, `anisoOrder`, `order`, `cellOrder`.
! 3. It then recomputes the DOF count of the hierarchical quadrangle
!    from the two cell degrees and the four facet degrees.
!
! `anisoOrder` and `cellOrder` hold one degree per direction. Facets 1
! and 3 run along x and take the first degree. Facets 2 and 4 run along
! y and take the second degree. An array of size one sets the same
! degree in both directions.
!
! @note
! Pass at least one of `order`, `anisoOrder` and `cellOrder`.
! The sides of a quadrangle are its facets, so `edgeOrder` is not
! stored. Use `faceOrder` to set the degrees of the sides. Debug builds
! raise an error if `edgeOrder` comes without `faceOrder`.
! @endnote
!
! Changes:
!   - 2026-12-17: `anisoOrder` is used, and `cellOrder` and `faceOrder`
!     no longer need each other.
!
! Examples
!
! - [test 1](|classes|QuadrangleH1HierarchicalFE/examples/QuadrangleH1HierarchicalFE_SetOrder_test_1.F90)
!   sets a cubic order and checks the DOF count
! - [test 2](|classes|QuadrangleH1HierarchicalFE/examples/QuadrangleH1HierarchicalFE_SetOrder_test_2.F90)
!   sets different orders in the cell and on the facets
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_SetOrder( &
    obj, order, anisoOrder, cellOrder, faceOrder, edgeOrder, tCell, tFace, &
    tEdge, errCheck)
    CLASS(QuadrangleH1HierarchicalFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order
    !! Polynomial degree of the cell and the facets.
    !! The more specific arguments win over it.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: anisoOrder(:)
    !! Degrees in x and y, for the cell and the facets.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrder(:)
    !! Cell degrees, one per reference direction.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrder(:, :)
    !! Facet degrees, three rows and one column per facet.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrder(:)
    !! Not stored. Allowed only together with `faceOrder`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tCell
    !! Active size of `cellOrder`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tFace
    !! Active number of columns of `faceOrder`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tEdge
    !! Not used.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: errCheck
    !! If true, the checks on `cellOrder` and `faceOrder` are enabled.
  END SUBROUTINE obj_SetOrder
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE QuadrangleH1HierarchicalFE_Class

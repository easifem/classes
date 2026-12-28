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

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Abstract finite element configuration and projection interfaces
!
! Defines `AbstractFE_`, the base class of finite elements, and its pointer
! wrapper `AbstractFEPointer_`. The module also exports the generic names
! `AbstractFEDeallocate`, `AbstractFEDisplay` and `DEALLOCATE`.
!
! Concrete element classes implement the element-specific operations.
! The base class shares quadrature, shape evaluation and projection onto
! degrees of freedom.

MODULE AbstractFE_Class
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: QuadraturePoint_
USE BasisOpt_Class, ONLY: BasisOpt_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_
USE UserFunction_Class, ONLY: UserFunction_

IMPLICIT NONE
PRIVATE

PUBLIC :: AbstractFE_
PUBLIC :: AbstractFEPointer_
PUBLIC :: AbstractFEDeallocate
PUBLIC :: AbstractFEDisplay
PUBLIC :: DEALLOCATE

!----------------------------------------------------------------------------
!                                                                 AbstractFE_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Base class of all finite elements
!
! `AbstractFE_` holds the options shared by all finite elements. It is
! abstract, so you cannot declare it directly. Use a concrete child class.
! The child supplies the element-specific work, such as quadrature,
! shape functions, orientation and facet projection.
!
! The base class provides:
!
! - initiate, copy, deallocate, display and encode methods
! - access to the options with `GetParam` and `SetParam`
! - loops over all facets of an element
! - projection of values onto degrees of freedom
!
! Components:
!
! - `isInit`: true after `Initiate`, false at the start and after
!   `DEALLOCATE`
! - `opt`: a `BasisOpt_` object with the basis, topology, orders,
!   orientations and quadrature options
!
! @note
! Copy and assignment move `isInit` and `opt` and nothing else. A child
! class must copy its own components.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/Initiate_test_1.F90)
!
! See also: [[AbstractFEPointer_]], [[obj_Initiate]]

TYPE, ABSTRACT :: AbstractFE_
  ! PRIVATE
  LOGICAL(LGT) :: isInit = .FALSE.
  !! Initialization flag; set on initiation, cleared by DEALLOCATE.
  TYPE(BasisOpt_) :: opt
  !! Shared basis, topology, order, orientation and quadrature configuration.

CONTAINS
  !@ConstructorMethods
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Initialize finite element basis options.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: Copy => obj_Copy
  !! Copy initialization state and basis options.
  GENERIC, PUBLIC :: ASSIGNMENT(=) => Copy
  !! Initiate by copy

  !@IOMethods
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display initialization state and basis options.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: MdEncode => obj_MdEncode
  !! Encode basis options as Markdown.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: ReactEncode => &
    obj_ReactEncode
  !! Encode basis options as React markup.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: DEALLOCATE => &
    obj_Deallocate
  !! Reset initialization state and release basis options.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: ImportFromToml1 => &
    obj_ImportFromToml1
  !! Initialize basis options from a TOML table.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: ImportFromToml2 => &
    obj_ImportFromToml2
  !! Initialize basis options from a named TOML table.
  GENERIC, PUBLIC :: ImportFromToml => ImportFromToml1, &
    ImportFromToml2
  !! Initialize shared options from a TOML table or named file table.

  ! @SetMethods
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: SetParam => obj_SetParam
  !! Update selected stored basis parameters.
  PROCEDURE, PUBLIC, PASS(obj) :: SetOrder => obj_SetOrder
  !! Set approximation orders through a child implementation.
  PROCEDURE, PUBLIC, PASS(obj) :: SetOrientation => obj_SetOrientation
  !! Set cell, face and edge orientations in a child class.
  PROCEDURE, PUBLIC, PASS(obj) :: SetQuadratureOrder => &
    obj_SetQuadratureOrder
  !! Set quadrature accuracy in a child class.
  PROCEDURE, PUBLIC, PASS(obj) :: SetQuadratureType => &
    obj_SetQuadratureType
  !! Set quadrature rules in a child class.

  ! @GetMethods
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetRefElemCoord => &
    obj_GetRefElemCoord
  !! Copy reference element vertex coordinates.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetTopologyType => &
    obj_GetTopologyType
  !! Return the reference topology code.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetParam => obj_GetParam
  !! Read selected stored basis parameters.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetBaseInterpolation => &
    obj_GetBaseInterpolation
  !! Return the basis interpolation code.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetBaseContinuity => &
    obj_GetBaseContinuity
  !! Return the basis continuity code.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetIpType => &
    obj_GetIpType
  !! Return the interpolation point type code.
  PROCEDURE, PUBLIC, PASS(obj) :: GetLocalElemShapeData => &
    obj_GetLocalElemShapeData
  !! Evaluate reference cell shape data in a child class.
  PROCEDURE, PUBLIC, PASS(obj) :: GetGlobalElemShapeData => &
    obj_GetGlobalElemShapeData
  !! Map cell shape data in a child class.
  PROCEDURE, PUBLIC, PASS(obj) :: GetGlobalElemShapeData2 => &
    obj_GetGlobalElemShapeData2
  !! Prepare and map cell shape data.
  PROCEDURE, PUBLIC, PASS(obj) :: &
    GetLocalFacetElemShapeData => obj_GetLocalFacetElemShapeData
  !! Evaluate reference facet shape data in a child class.
  PROCEDURE, PUBLIC, PASS(obj) :: &
    GetAllLocalFacetElemShapeData => obj_GetAllLocalFacetElemShapeData
  !! Evaluate local shape data for every facet.
  PROCEDURE, PUBLIC, PASS(obj) :: GetGlobalFacetElemShapeData => &
    obj_GetGlobalFacetElemShapeData
  !! Map facet shape data in a child class.
  PROCEDURE, PUBLIC, PASS(obj) :: GetGlobalFacetElemShapeData2 => &
    obj_GetGlobalFacetElemShapeData2
  !! Prepare and map shape data on one facet.
  PROCEDURE, PUBLIC, PASS(obj) :: GetAllGlobalFacetElemShapeData => &
    obj_GetAllGlobalFacetElemShapeData
  !! Map prepared shape data for every facet.
  PROCEDURE, PUBLIC, PASS(obj) :: GetIsBrokenSpace => obj_GetIsBrokenSpace
  !! Get `isBrokenSpace` from `BasisOpt_`.

  ! @GeometryMethods
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetLocalCoordFromGlobalCoord => obj_GetLocalCoordFromGlobalCoord
  !! Reference coordinates of physical points, by Newton's method.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetSlaveFacetQuadraturePoints => obj_GetSlaveFacetQuadraturePoints
  !! Quadrature points of a master face in the slave cell.

  ! @QuadratureMethods
  PROCEDURE, PUBLIC, PASS(obj) :: GetQuadraturePoints => &
    obj_GetQuadraturePoints
  !! Construct cell quadrature in a child class.
  PROCEDURE, PUBLIC, PASS(obj) :: &
    GetFacetQuadraturePoints => obj_GetFacetQuadraturePoints
  !! Construct facet quadrature in a child class.
  PROCEDURE, PUBLIC, PASS(obj) :: &
    GetAllFacetQuadraturePoints => obj_GetAllFacetQuadraturePoints
  !! Obtain quadrature rules for every facet.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetTotalQuadraturePoints => obj_GetTotalQuadraturePoints
  !! Return the configured cell quadrature point count.

  ! @InterpolationMethods
  PROCEDURE, PUBLIC, PASS(obj) :: GetInterpolationPoints => &
    obj_GetInterpolationPoints
  !! Construct physical interpolation points in a child class.
  PROCEDURE, PUBLIC, PASS(obj) :: &
    GetTotalInterpolationPoints => obj_GetTotalInterpolationPoints
  !! Count interpolation points in a child class.
  PROCEDURE, PUBLIC, PASS(obj) :: FixOrientOfNptrs => obj_FixOrientOfNptrs
  !! Orient connectivity in a child class.

  ! @FacetDOFMethods
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetFacetDOFValueFromVertex => obj_GetFacetDOFValueFromVertex
  !! Project geometry nodal values onto a facet basis.
  PROCEDURE, PUBLIC, PASS(obj) :: &
    GetFacetDOFValueFromConstant => obj_GetFacetDOFValueFromConstant
  !! Project the unit constant on a facet in a child class.
  PROCEDURE, PUBLIC, PASS(obj) :: GetFacetDOFValueFromSTFunc => &
    obj_GetFacetDOFValueFromSTFunc
  !! Project a user function on a facet in a child class.
  PROCEDURE, PUBLIC, PASS(obj) :: GetSTFacetDOFValueFromSTFunc => &
    obj_GetSTFacetDOFValueFromSTFunc
  !! Project a user function on a space-time facet.
  PROCEDURE, PUBLIC, PASS(obj) :: GetSTFacetDOFValueFromConstant => &
    obj_GetSTFacetDOFValueFromConstant
  !! Project the unit constant on a space-time facet.
  GENERIC, PUBLIC :: GetFacetDOFValue => &
    GetFacetDOFValueFromSTFunc, GetFacetDOFValueFromVertex, &
    GetFacetDOFValueFromConstant, GetSTFacetDOFValueFromSTFunc, &
    GetSTFacetDOFValueFromConstant
  !! Project nodal values, a user function or the unit constant on a facet.
  PROCEDURE, PUBLIC, PASS(obj) :: GetEdgeDOFValueFromSTFunc => &
    obj_GetEdgeDOFValueFromSTFunc
  !! Project a user function on an edge of a 3D cell in a child class.
  PROCEDURE, PUBLIC, PASS(obj) :: GetEdgeDOFValueFromConstant => &
    obj_GetEdgeDOFValueFromConstant
  !! Project the unit constant on an edge of a 3D cell in a child class.
  GENERIC, PUBLIC :: GetEdgeDOFValue => GetEdgeDOFValueFromSTFunc, &
    GetEdgeDOFValueFromConstant
  !! Project a user function or the unit constant on an edge.

  ! @CellDOFMethods
  PROCEDURE, PUBLIC, PASS(obj) :: GetVertexDOFValueFromSTUserFunc => &
    obj_GetVertexDOFValueFromSTFunc
  !! Evaluate a user function at cell vertices.
  GENERIC, PUBLIC :: GetVertexDOFValue => GetVertexDOFValueFromSTUserFunc
  !! Get the vertex dof values
  PROCEDURE, PUBLIC, PASS(obj) :: GetInCellDOFValueFromSTUserFunc => &
    obj_GetInCellDOFValueFromSTFunc
  !! Project the residual onto interior cell degrees of freedom.
  GENERIC, PUBLIC :: GetInCellDOFValue => GetInCellDOFValueFromSTUserFunc
  !! Project the interior residual after the boundary coefficients.
  PROCEDURE, PUBLIC, PASS(obj) :: GetDOFValueFromSTFunc => &
    obj_GetDOFValueFromSTFunc
  !! Compute vertex, facet and interior cell coefficients.
  PROCEDURE, PUBLIC, PASS(obj) :: GetDOFValueFromSTFunc2 => &
    obj_GetDOFValueFromSTFunc2
  !! Prepare quadrature and shape data before DOF projection.
  PROCEDURE, PUBLIC, PASS(obj) :: GetDOFValueFromQuadrature => &
    obj_GetDOFValueFromQuadrature
  !! Project sampled values onto a cell basis.
  GENERIC, PUBLIC :: GetDOFValue => GetDOFValueFromSTFunc, &
    GetDOFValueFromSTFunc2, GetDOFValueFromQuadrature
  !! Get the degree of freedom values
END TYPE AbstractFE_

!----------------------------------------------------------------------------
!                                                         AbstractFEPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Pointer wrapper for `AbstractFE_`
!
! Holds one pointer to a concrete finite element. Use it to build arrays
! of elements of different types.
!
! The wrapper does not own the target. Deallocating a vector of wrappers
! resets the targets but does not free them.
!
! Components:
!
! - `ptr`: pointer to the element, disassociated at the start
!
! See also: [[Deallocate_Ptr_Vector]]

TYPE :: AbstractFEPointer_
  CLASS(AbstractFE_), POINTER :: ptr => NULL()
  !! Pointer to a concrete finite element. It starts disassociated.
END TYPE AbstractFEPointer_

!----------------------------------------------------------------------------
!                                                            Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-27
! summary: Initiate a finite element object
!
! Sets up the basis, order, orientation and quadrature options of `obj`.
! It sets `isInit` to true and passes all arguments to `obj%opt%Initiate`.
!
! You must give `elemType`, `nsd`, `baseContinuity` and
! `baseInterpolation`. The checks and defaults of the other arguments
! belong to `BasisOpt_`.
!
! @note
! `AbstractFE_` is abstract. Call this routine on a concrete child, such
! as a Lagrange element. The child supplies the element-specific
! operations.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/Initiate_test_1.F90)
!
! See also: [[obj_Copy]], [[obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate( &
    obj, elemType, nsd, baseContinuity, baseInterpolation, isBrokenSpace, &
    feType, ipType, basisType, alpha, beta, lambda, dofType, &
    transformType, order, anisoOrder, cellOrder, faceOrder, edgeOrder, &
    cellOrient, faceOrient, edgeOrient, tcell, tface, tedge, errCheck, &
    quadratureIsHomogeneous, quadratureType, quadratureOrder, &
    quadratureIsOrder, quadratureNips, quadratureIsNips, quadratureAlpha, &
    quadratureBeta, quadratureLambda)
    CLASS(AbstractFE_), INTENT(INOUT) :: obj
    !! Finite element object; use a concrete extension of `AbstractFE_`.
    INTEGER(I4B), INTENT(IN) :: elemType
    !! Element type code from TypeElemNameOpt.
    INTEGER(I4B), INTENT(IN) :: nsd
    !! Number of physical spatial dimensions.
    CHARACTER(*), INTENT(IN) :: baseContinuity
    !! Basis continuity or conformity, such as H1, HDiv, HCurl or DG.
    CHARACTER(*), INTENT(IN) :: baseInterpolation
    !! Basis family name, such as Lagrange or Hierarchy.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isBrokenSpace
    !! If true then we are dealing with broken spaces.
    !! Default value is false.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: ipType
    !! Interpolation point type code, or directional codes for point
    !! generation.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType(:)
    !! Polynomial basis type codes by reference direction.
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha(:)
    !! Jacobi alpha parameters by reference direction.
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta(:)
    !! Jacobi beta parameters by reference direction.
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda(:)
    !! Ultraspherical parameters by reference direction.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: fetype
    !! Finite element value type code: scalar, vector or matrix.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: dofType(:)
    !! DOF type codes for vertex, edge, face and cell entities; four entries.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: transformType
    !! Reference-to-physical transformation type code.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order
    !! Isotropic approximation order.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: anisoOrder(:)
    !! Anisotropic approximation orders by reference direction.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrder(:)
    !! Cell approximation orders.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrder(:, :)
    !! Face approximation orders; directions are rows and faces are columns.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrder(:)
    !! Approximation orders on the edges.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrient(:)
    !! Cell orientation data.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrient(:, :)
    !! Face orientation data, one face per column.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrient(:)
    !! Edge orientation data.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tcell
    !! Active size of cell order or orientation data.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tface
    !! Active number of face columns.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tedge
    !! Active size of edge data.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: errCheck
    !! Optional switch for the checks of `BasisOpt_` in DEBUG mode.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: quadratureIsHomogeneous
    !! Whether the same quadrature settings apply in all directions.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: quadratureType(:)
    !! Quadrature rule type codes by reference direction.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: quadratureOrder(:)
    !! Quadrature accuracy orders by reference direction.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: quadratureIsOrder
    !! If true, quadrature uses accuracy orders.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: quadratureNips(:)
    !! Quadrature point counts by reference direction.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: quadratureIsNips
    !! If true, quadrature uses point counts.
    REAL(DFP), INTENT(IN), OPTIONAL :: quadratureAlpha(:)
    !! Quadrature Jacobi alpha parameters by direction.
    REAL(DFP), INTENT(IN), OPTIONAL :: quadratureBeta(:)
    !! Quadrature Jacobi beta parameters by direction.
    REAL(DFP), INTENT(IN), OPTIONAL :: quadratureLambda(:)
    !! Quadrature ultraspherical parameters by direction.
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                                                Copy@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-22
! summary: Copy one finite element object into another
!
! Copies `isInit` and the basis options `opt` from `obj2` to `obj`.
! The assignment `obj = obj2` calls this routine.
!
! @note
! The copy covers the components of `AbstractFE_`. Components that a
! child class adds are not copied.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/Copy_test_1.F90)
!
! See also: [[obj_Initiate]], [[obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Copy(obj, obj2)
    CLASS(AbstractFE_), INTENT(INOUT) :: obj
    !! Target object that receives the copy.
    CLASS(AbstractFE_), INTENT(IN) :: obj2
    !! Source object to copy from.
  END SUBROUTINE obj_Copy
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-29
! summary: Reset the finite element object
!
! Sets `isInit` to false and releases the basis options `obj%opt`.
! The object itself stays allocated. You can call `Initiate` on it again.
!
! The generic name `AbstractFEDeallocate` is public and calls this
! routine.
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/Deallocate_test_1.F90)
!
! See also: [[obj_Initiate]], [[Deallocate_Ptr_Vector]]

INTERFACE AbstractFEDeallocate
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(AbstractFE_), INTENT(INOUT) :: obj
    !! Finite element object; use a concrete extension of `AbstractFE_`.
  END SUBROUTINE obj_Deallocate
END INTERFACE AbstractFEDeallocate

!----------------------------------------------------------------------------
!                                                          Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-09
! summary: Release a vector of finite element pointers
!
! Resets every target in the vector and then frees the vector.
! For each wrapper with an associated `ptr`, it does two steps.
!
! 1. It calls `DEALLOCATE` on the target.
! 2. It nullifies `ptr`.
!
! Then it deallocates the vector `obj`. If `obj` is not allocated,
! nothing happens.
!
! @note
! This routine does not free the targets. Their owner must release them.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/Deallocate_test_1.F90)
!
! See also: [[obj_Deallocate]]

INTERFACE AbstractFEDeallocate
  MODULE SUBROUTINE Deallocate_Ptr_Vector(obj)
    TYPE(AbstractFEPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! Vector of pointer wrappers. The routine frees it.
  END SUBROUTINE Deallocate_Ptr_Vector
END INTERFACE AbstractFEDeallocate

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Alias of `Deallocate_Ptr_Vector` under the name `DEALLOCATE`
!
! Lets you call `DEALLOCATE` on an allocatable vector of
! `AbstractFEPointer_`. It does the same as [[Deallocate_Ptr_Vector]].
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/Deallocate_test_1.F90)
!
! See also: [[Deallocate_Ptr_Vector]]

INTERFACE DEALLOCATE
  MODULE PROCEDURE Deallocate_Ptr_Vector
END INTERFACE DEALLOCATE

!----------------------------------------------------------------------------
!                                                             Display@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-14
! summary: Display the state and the basis options
!
! Prints the message `msg` and the value of `isInit`.
! If `isInit` is true, it also prints the basis options.
! Otherwise it stops after `isInit`.
!
! The generic name `AbstractFEDisplay` is public and calls this routine.
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/Display_test_1.F90)
!
! See also: [[obj_MdEncode]], [[obj_Initiate]]

INTERFACE AbstractFEDisplay
  MODULE SUBROUTINE obj_Display(obj, msg, unitno, notFull)
    CLASS(AbstractFE_), INTENT(IN) :: obj
    !! Finite element object; use a concrete extension of `AbstractFE_`.
    CHARACTER(*), INTENT(IN) :: msg
    !! Message printed before the state.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! Output unit. The default comes from `Display`.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: notFull
    !! Not used. Kept for a common interface.
  END SUBROUTINE obj_Display
END INTERFACE AbstractFEDisplay

!----------------------------------------------------------------------------
!                                                            MdEncode@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-20
! summary: Encode the basis options as Markdown
!
! Returns the basis options of `obj` as a Markdown string.
! The text comes from `obj%opt%MdEncode()`.
! It does not include the `isInit` flag.
!
! Returns:
!   ans : TYPE(String) - basis options as Markdown
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/MdEncode_test_1.F90)
!
! See also: [[obj_Display]], [[obj_Initiate]]

INTERFACE
  MODULE FUNCTION obj_MdEncode(obj) RESULT(ans)
    CLASS(AbstractFE_), INTENT(IN) :: obj
    !! Finite element object; use a concrete extension of `AbstractFE_`.
    TYPE(String) :: ans
    !! Markdown text of the basis options.
  END FUNCTION obj_MdEncode
END INTERFACE

!----------------------------------------------------------------------------
!                                                        ReactEncode@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-20
! summary: Encode basis options as React markup
!
! Returns the basis options `obj%opt` as React markup.
! The markup does not include `isInit`.
!
! Returns:
!   ans : TYPE(String) - Basis options encoded as React markup.
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/ReactEncode_test_1.F90)
!
! See also: [[obj_MdEncode]], [[obj_Display]]

INTERFACE
  MODULE FUNCTION obj_ReactEncode(obj) RESULT(ans)
    CLASS(AbstractFE_), INTENT(IN) :: obj
    !! Finite element object; use a concrete extension of `AbstractFE_`.
    TYPE(String) :: ans
    !! React markup of the basis options.
  END FUNCTION obj_ReactEncode
END INTERFACE

!----------------------------------------------------------------------------
!                                                            SetParam@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-27
! summary: Update selected stored basis parameters
!
! Changes the stored basis options `obj%opt` for each argument you pass.
! Arguments you leave out keep their values.
!
! @note
! This routine does not set `isInit`. It does not call the child
! `SetOrder` or the quadrature setters. Use those setters when cached
! data of the element must follow the change.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/SetParam_test_1.F90)
!
! See also: [[obj_GetParam]], [[obj_Initiate]], [[obj_SetOrder]]

INTERFACE
  MODULE SUBROUTINE obj_SetParam( &
    obj, nsd, order, anisoOrder, edgeOrder, faceOrder, cellOrder, fetype, &
    elemType, topoType, elemIndx, ipType, basisType, alpha, beta, lambda, &
    dofType, transformType, refElemDomain, baseContinuity, &
    baseInterpolation, isIsotropicOrder, isAnisotropicOrder, isEdgeOrder, &
    isFaceOrder, isCellOrder, tEdgeOrder, tFaceOrder, tCellOrder, &
    quadratureIsHomogeneous, quadratureType, quadratureType1, &
    quadratureType2, quadratureType3, quadratureOrder, quadratureOrder1, &
    quadratureOrder2, quadratureOrder3, quadratureIsOrder, quadratureNips, &
    quadratureNips1, quadratureNips2, quadratureNips3, quadratureIsNips, &
    quadratureAlpha, quadratureAlpha1, quadratureAlpha2, quadratureAlpha3, &
    quadratureBeta, quadratureBeta1, quadratureBeta2, quadratureBeta3, &
    quadratureLambda, quadratureLambda1, quadratureLambda2, quadratureLambda3)
    CLASS(AbstractFE_), INTENT(INOUT) :: obj
    !! Finite element object; use a concrete extension of `AbstractFE_`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: nsd
    !! Number of physical spatial dimensions.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order
    !! Isotropic approximation order.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: anisoOrder(:)
    !! Anisotropic approximation orders by reference direction.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrder(:)
    !! Approximation orders on the edges.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrder(:, :)
    !! Face approximation orders; directions are rows and faces are columns.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrder(:)
    !! Cell approximation orders.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: fetype
    !! Finite element value type code: scalar, vector or matrix.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: elemType
    !! Element type code from TypeElemNameOpt.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: topoType
    !! Reference element topology code.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: elemIndx
    !! Reference element index.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: ipType
    !! Interpolation point type code, or directional codes for point
    !! generation.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType(:)
    !! Polynomial basis type codes by reference direction.
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha(:)
    !! Jacobi alpha parameters by reference direction.
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta(:)
    !! Jacobi beta parameters by reference direction.
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda(:)
    !! Ultraspherical parameters by reference direction.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: dofType(:)
    !! DOF type codes for vertex, edge, face and cell entities; four entries.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: transformType
    !! Reference-to-physical transformation type code.
    CHARACTER(*), OPTIONAL, INTENT(IN) :: baseContinuity
    !! Basis continuity or conformity, such as H1, HDiv, HCurl or DG.
    CHARACTER(*), OPTIONAL, INTENT(IN) :: baseInterpolation
    !! Basis family name, such as Lagrange or Hierarchy.
    CHARACTER(*), OPTIONAL, INTENT(IN) :: refElemDomain
    !! Reference domain name.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isIsotropicOrder
    !! Whether isotropic approximation order is active.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isAnisotropicOrder
    !! Whether anisotropic approximation orders are active.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isEdgeOrder
    !! Whether edge-specific approximation orders are active.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isFaceOrder
    !! Whether face-specific approximation orders are active.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isCellOrder
    !! Whether cell-specific approximation orders are active.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tEdgeOrder
    !! Number of active edge orders.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tFaceOrder
    !! Number of active face-order columns.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tCellOrder
    !! Number of active cell orders.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: quadratureIsHomogeneous
    !! Whether the same quadrature settings apply in all directions.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType(:)
    !! Quadrature rule type codes by reference direction.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType1
    !! Quadrature rule type code for direction 1.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType2
    !! Quadrature rule type code for direction 2.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType3
    !! Quadrature rule type code for direction 3.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureOrder(:)
    !! Quadrature accuracy orders by reference direction.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureOrder1
    !! Quadrature accuracy order for direction 1.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureOrder2
    !! Quadrature accuracy order for direction 2.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureOrder3
    !! Quadrature accuracy order for direction 3.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: quadratureIsOrder
    !! If true, quadrature uses accuracy orders.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureNips(:)
    !! Quadrature point counts by reference direction.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureNips1
    !! Quadrature point count for direction 1.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureNips2
    !! Quadrature point count for direction 2.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureNips3
    !! Quadrature point count for direction 3.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: quadratureIsNips
    !! If true, quadrature uses point counts.
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureAlpha(:)
    !! Quadrature Jacobi alpha parameters by direction.
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureAlpha1
    !! Quadrature Jacobi alpha parameter for direction 1.
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureAlpha2
    !! Quadrature Jacobi alpha parameter for direction 2.
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureAlpha3
    !! Quadrature Jacobi alpha parameter for direction 3.
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureBeta(:)
    !! Quadrature Jacobi beta parameters by direction.
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureBeta1
    !! Quadrature Jacobi beta parameter for direction 1.
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureBeta2
    !! Quadrature Jacobi beta parameter for direction 2.
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureBeta3
    !! Quadrature Jacobi beta parameter for direction 3.
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureLambda(:)
    !! Quadrature ultraspherical parameters by direction.
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureLambda1
    !! Quadrature ultraspherical parameter for direction 1.
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureLambda2
    !! Quadrature ultraspherical parameter for direction 2.
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureLambda3
    !! Quadrature ultraspherical parameter for direction 3.
  END SUBROUTINE obj_SetParam
END INTERFACE

!----------------------------------------------------------------------------
!                                                            SetOrder@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Set approximation orders through a child implementation
!
! Sets the approximation orders of the element and updates the cached
! data that depend on them.
!
! @note
! This base routine does nothing. In DEBUG mode it raises an error.
! Call it on a concrete child class that overrides it.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/SetOrder_test_1.F90)
!
! See also: [[obj_SetParam]], [[obj_SetOrientation]]

INTERFACE
  MODULE SUBROUTINE obj_SetOrder( &
    obj, order, anisoorder, cellOrder, faceOrder, edgeOrder, tcell, tface, &
    tedge, errCheck)
    CLASS(AbstractFE_), INTENT(INOUT) :: obj
    !! Finite element object; use a concrete extension of `AbstractFE_`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order
    !! Isotropic approximation order.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: anisoorder(:)
    !! Anisotropic approximation orders by reference direction.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrder(:)
    !! Cell approximation orders.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrder(:, :)
    !! Face approximation orders; directions are rows and faces are columns.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrder(:)
    !! Approximation orders on the edges.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tcell
    !! Active size of cell order or orientation data.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tface
    !! Active number of face columns.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tedge
    !! Active size of edge data.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: errCheck
    !! Optional switch for the checks of `BasisOpt_` in DEBUG mode.
  END SUBROUTINE obj_SetOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                                       SetOrientation@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Set cell, face and edge orientations in a child class
!
! Sets the cell, face and edge orientations of the element.
! Each orientation array comes with the size of its active part.
!
! @note
! This base routine does nothing. In DEBUG mode it raises an error.
! Call it on a concrete child class that overrides it.
! @endnote
!
! See also: [[obj_SetOrder]], [[obj_FixOrientOfNptrs]]

INTERFACE
  MODULE SUBROUTINE obj_SetOrientation( &
    obj, cellOrient, faceOrient, edgeOrient, tcell, tface, tedge, errCheck)
    CLASS(AbstractFE_), INTENT(INOUT) :: obj
    !! Finite element object; use a concrete extension of `AbstractFE_`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrient(:)
    !! Cell orientation data.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrient(:, :)
    !! Face orientation data, one face per column.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrient(:)
    !! Edge orientation data.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tcell
    !! Active size of cell order or orientation data.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tface
    !! Active number of face columns.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tedge
    !! Active size of edge data.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: errCheck
    !! Optional switch for the checks of `BasisOpt_` in DEBUG mode.
  END SUBROUTINE obj_SetOrientation
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetRefElemCoord@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-13
! summary: Copy reference element vertex coordinates
!
! Copies the coordinates of the reference element vertices into `ans`.
! Column `j` holds the coordinates of vertex `j`.
!
! `nrow` is always 3, even for a 1D or 2D element. Unused coordinate
! directions are part of the data. `ncol` is the number of vertices.
!
! @note
! `ans` needs at least 3 rows. It needs one column for each vertex of
! the element.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/GetRefElemCoord_test_1.F90)
!
! See also: [[obj_GetParam]], [[obj_Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_GetRefElemCoord(obj, ans, nrow, ncol)
    CLASS(AbstractFE_), INTENT(IN) :: obj
    !! Finite element object; use a concrete extension of `AbstractFE_`.
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! Output buffer. The routine fills `ans(1:nrow, 1:ncol)`.
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! Number of rows written to `ans`. It is 3.
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! Number of columns written to `ans`. It equals the vertex count.
  END SUBROUTINE obj_GetRefElemCoord
END INTERFACE

!----------------------------------------------------------------------------
!                                                            GetParam@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-27
! summary: Read selected stored basis parameters
!
! Reads the stored basis options `obj%opt`.
! It returns a value for each argument you pass and ignores the others.
!
! @note
! Arrays such as `edgeOrder`, `faceOrder` and `cellOrder` must be large
! enough for the active orders of the element.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/GetParam_test_1.F90)
!
! See also: [[obj_SetParam]], [[obj_Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_GetParam( &
    obj, nsd, order, anisoOrder, edgeOrder, faceOrder, cellOrder, fetype, &
    elemType, topoType, elemIndx, ipType, basisType, alpha, beta, lambda, &
    dofType, transformType, refElemDomain, baseContinuity, &
    baseInterpolation, isIsotropicOrder, isAnisotropicOrder, isEdgeOrder, &
    isFaceOrder, isCellOrder, tEdgeOrder, tFaceOrder, tCellOrder, &
    quadratureIsHomogeneous, quadratureType, quadratureOrder, &
    quadratureNips, quadratureIsOrder, quadratureIsNips, quadratureAlpha, &
    quadratureBeta, quadratureLambda)
    CLASS(AbstractFE_), INTENT(IN) :: obj
    !! Finite element object; use a concrete extension of `AbstractFE_`.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: nsd
    !! Number of physical spatial dimensions.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: order
    !! Isotropic approximation order.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: anisoOrder(3)
    !! Anisotropic approximation orders by reference direction.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: edgeOrder(:)
    !! Approximation orders on the edges.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: faceOrder(:, :)
    !! Face approximation orders; directions are rows and faces are columns.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: cellOrder(:)
    !! Cell approximation orders.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: fetype
    !! Finite element value type code: scalar, vector or matrix.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: elemType
    !! Element type code from TypeElemNameOpt.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: topoType
    !! Reference element topology code.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: elemIndx
    !! Reference element index.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: ipType
    !! Interpolation point type code, or directional codes for point
    !! generation.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: basisType(3)
    !! Polynomial basis type codes by reference direction.
    REAL(DFP), OPTIONAL, INTENT(OUT) :: alpha(3)
    !! Jacobi alpha parameters by reference direction.
    REAL(DFP), OPTIONAL, INTENT(OUT) :: beta(3)
    !! Jacobi beta parameters by reference direction.
    REAL(DFP), OPTIONAL, INTENT(OUT) :: lambda(3)
    !! Ultraspherical parameters by reference direction.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: dofType(4)
    !! DOF type codes for vertex, edge, face and cell entities; four entries.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: transformType
    !! Reference-to-physical transformation type code.
    CHARACTER(*), OPTIONAL, INTENT(OUT) :: baseContinuity
    !! Basis continuity or conformity, such as H1, HDiv, HCurl or DG.
    CHARACTER(*), OPTIONAL, INTENT(OUT) :: baseInterpolation
    !! Basis family name, such as Lagrange or Hierarchy.
    CHARACTER(*), OPTIONAL, INTENT(OUT) :: refElemDomain
    !! Reference domain name.
    LOGICAL(LGT), OPTIONAL, INTENT(OUT) :: isIsotropicOrder
    !! Whether isotropic approximation order is active.
    LOGICAL(LGT), OPTIONAL, INTENT(OUT) :: isAnisotropicOrder
    !! Whether anisotropic approximation orders are active.
    LOGICAL(LGT), OPTIONAL, INTENT(OUT) :: isEdgeOrder
    !! Whether edge-specific approximation orders are active.
    LOGICAL(LGT), OPTIONAL, INTENT(OUT) :: isFaceOrder
    !! Whether face-specific approximation orders are active.
    LOGICAL(LGT), OPTIONAL, INTENT(OUT) :: isCellOrder
    !! Whether cell-specific approximation orders are active.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: tEdgeOrder
    !! Number of active edge orders.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: tFaceOrder
    !! Number of active face-order columns.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: tCellOrder
    !! Number of active cell orders.
    LOGICAL(LGT), OPTIONAL, INTENT(OUT) :: quadratureIsHomogeneous
    !! Whether the same quadrature settings apply in all directions.
    INTEGER(I4B), INTENT(OUT), OPTIONAL :: quadratureType(3)
    !! Quadrature rule type codes by reference direction.
    INTEGER(I4B), INTENT(OUT), OPTIONAL :: quadratureOrder(3)
    !! Quadrature accuracy orders by reference direction.
    INTEGER(I4B), INTENT(OUT), OPTIONAL :: quadratureNips(3)
    !! Quadrature point counts by reference direction.
    REAL(DFP), INTENT(OUT), OPTIONAL :: quadratureAlpha(3)
    !! Quadrature Jacobi alpha parameters by direction.
    REAL(DFP), INTENT(OUT), OPTIONAL :: quadratureBeta(3)
    !! Quadrature Jacobi beta parameters by direction.
    REAL(DFP), INTENT(OUT), OPTIONAL :: quadratureLambda(3)
    !! Quadrature ultraspherical parameters by direction.
    LOGICAL(LGT), OPTIONAL, INTENT(OUT) :: quadratureIsOrder
    !! If true, quadrature uses accuracy orders.
    LOGICAL(LGT), OPTIONAL, INTENT(OUT) :: quadratureIsNips
    !! If true, quadrature uses point counts.
  END SUBROUTINE obj_GetParam
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetLocalElemShapeData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Evaluate reference cell shape data in a child class
!
! Evaluates the basis functions and their reference derivatives at the
! quadrature points `quad`. The result goes into `elemsd`.
!
! @note
! This base routine does nothing. In DEBUG mode it raises an error.
! Call it on a concrete child class that overrides it.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/GetLocalElemShapeData_test_1.F90)
!
! See also: [[obj_GetGlobalElemShapeData]], [[obj_GetQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE obj_GetLocalElemShapeData(obj, elemsd, quad)
    CLASS(AbstractFE_), INTENT(INOUT) :: obj
    !! Finite element object; use a concrete extension of `AbstractFE_`.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Shape data on the reference cell.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Quadrature points on the reference cell.
  END SUBROUTINE obj_GetLocalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                          GetLocalFacetElemShapeData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Evaluate reference facet shape data in a child class
!
! Evaluates the shape data of one facet of the reference element.
! It fills `elemsd` with the cell basis at the cell quadrature points
! `quad`. It fills `facetElemsd` with the facet basis at the facet
! quadrature points `facetQuad`.
!
! @note
! This base routine does nothing. In DEBUG mode it raises an error.
! Call it on a concrete child class that overrides it.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/GetLocalFacetElemShapeData_test_1.F90)
!
! See also: [[obj_GetAllLocalFacetElemShapeData]],
! [[obj_GetFacetQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE obj_GetLocalFacetElemShapeData( &
    obj, elemsd, facetElemsd, quad, facetQuad, localFaceNumber)
    CLASS(AbstractFE_), INTENT(INOUT) :: obj
    !! Finite element object; use a concrete extension of `AbstractFE_`.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Cell shape data at the cell quadrature points of the facet.
    TYPE(ElemShapedata_), INTENT(INOUT) :: facetElemsd
    !! Facet shape data at the facet quadrature points.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Quadrature points on the cell that match the facet points.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: facetQuad
    !! Quadrature points on the facet.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local face number, counted from one.
  END SUBROUTINE obj_GetLocalFacetElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                       GetAllLocalFacetElemShapeData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Evaluate local shape data for every facet
!
! Evaluates the local shape data of every facet of the element.
! It sets `tsize` to the number of facets. Then it calls
! `GetLocalFacetElemShapeData` for each local face, in order.
!
! @note
! Each array needs at least `tsize` entries. The quadrature arrays
! `quad` and `facetQuad` must already hold valid rules.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/GetAllLocalFacetElemShapeData_test_1.F90)
!
! See also: [[obj_GetLocalFacetElemShapeData]],
! [[obj_GetAllFacetQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE obj_GetAllLocalFacetElemShapeData( &
    obj, elemsd, facetElemsd, quad, facetQuad, tsize)
    CLASS(AbstractFE_), INTENT(INOUT) :: obj
    !! Finite element object; use a concrete extension of `AbstractFE_`.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd(:)
    !! Cell shape data, one entry per facet.
    TYPE(ElemShapedata_), INTENT(INOUT) :: facetElemsd(:)
    !! Facet shape data, one entry per facet.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad(:)
    !! Quadrature points on the cell, one entry per facet.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: facetQuad(:)
    !! Quadrature points on the facet, one entry per facet.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of facets, and so the number of entries filled.
  END SUBROUTINE obj_GetAllLocalFacetElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetGlobalElemShapeData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Map cell shape data in a child class
!
! Maps the local shape data in `elemsd` to physical coordinates.
! The mapping uses the nodal coordinates `xij` and the geometry shape
! data `geoelemsd`.
!
! @note
! Call [[obj_GetLocalElemShapeData]] first on both `elemsd` and
! `geoelemsd`.
! @endnote
!
! @note
! This base routine does nothing. In DEBUG mode it raises an error.
! Call it on a concrete child class that overrides it.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/GetGlobalElemShapeData_test_1.F90)
!
! See also: [[obj_GetGlobalElemShapeData2]], [[obj_GetLocalElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetGlobalElemShapeData(obj, elemsd, xij, geoelemsd)
    CLASS(AbstractFE_), INTENT(INOUT) :: obj
    !! Finite element object; use a concrete extension of `AbstractFE_`.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Cell shape data. It holds local data on entry and physical data
    !! on exit.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Physical nodal coordinates. Each column is one node.
    TYPE(ElemShapeData_), INTENT(INOUT) :: geoelemsd
    !! Shape data of the geometry on the same quadrature points.
  END SUBROUTINE obj_GetGlobalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetGlobalElemShapeData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Build and map the cell shape data
!
! Computes the shape data of the cell in physical coordinates.
! It does all the preparation, so the caller needs no earlier calls.
!
! 1. Build the quadrature points of the cell, unless `doNotInitQuad`
!    is true.
! 2. Compute the local shape data of `obj` and of `geofeptr`.
! 3. Map the shape data to physical coordinates.
!
! @note
! Steps 1 and 3 need a concrete child class that overrides
! [[obj_GetQuadraturePoints]] and [[obj_GetGlobalElemShapeData]].
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/GetGlobalElemShapeData2_test_1.F90)
!
! See also: [[obj_GetGlobalElemShapeData]], [[obj_GetLocalElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetGlobalElemShapeData2( &
    obj, geofeptr, elemsd, geoelemsd, xij, quad, doNotInitQuad)
    CLASS(AbstractFE_), INTENT(INOUT) :: obj
    !! Finite element object; use a concrete extension of `AbstractFE_`.
    CLASS(AbstractFE_), INTENT(INOUT) :: geofeptr
    !! Finite element of the geometry; use a concrete extension.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Cell shape data. Physical data on exit.
    TYPE(ElemShapeData_), INTENT(INOUT) :: geoelemsd
    !! Shape data of the geometry on the same quadrature points.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Quadrature points of the cell.
    !! Set by this routine unless `doNotInitQuad` is true.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Physical nodal coordinates. Each column is one node.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: doNotInitQuad
    !! If true, the routine uses `quad` as given.
    !! Default is false.
  END SUBROUTINE obj_GetGlobalElemShapeData2
END INTERFACE

!----------------------------------------------------------------------------
!                                         GetGlobalFacetElemShapeData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Map facet shape data in a child class
!
! Maps the local shape data of one face to physical coordinates.
! The mapping uses the nodal coordinates `xij` and the geometry shape
! data `geoElemsd` and `geoFacetElemsd`.
!
! @note
! Fill `elemsd`, `facetElemsd`, `geoElemsd` and `geoFacetElemsd` first,
! for example with [[obj_GetLocalFacetElemShapeData]].
! @endnote
!
! @note
! This base routine does nothing. In DEBUG mode it raises an error.
! Call it on a concrete child class that overrides it.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/GetGlobalFacetElemShapeData_test_1.F90)
!
! See also: [[obj_GetGlobalFacetElemShapeData2]],
! [[obj_GetAllGlobalFacetElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetGlobalFacetElemShapeData( &
    obj, elemsd, facetElemsd, localFaceNumber, geoElemsd, geoFacetElemsd, xij)
    CLASS(AbstractFE_), INTENT(INOUT) :: obj
    !! Finite element object; use a concrete extension of `AbstractFE_`.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Cell shape data seen from the face.
    !! Local data on entry, physical data on exit.
    TYPE(ElemShapedata_), INTENT(INOUT) :: facetElemsd
    !! Facet shape data of the face.
    !! Local data on entry, physical data on exit.
    TYPE(ElemShapedata_), INTENT(INOUT) :: geoElemsd
    !! Geometry cell shape data seen from the face.
    TYPE(ElemShapedata_), INTENT(INOUT) :: geoFacetElemsd
    !! Geometry facet shape data of the face.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Physical nodal coordinates. Each column is one node.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local face number, starting from 1.
  END SUBROUTINE obj_GetGlobalFacetElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                        GetGlobalFacetElemShapeData2@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Build and map the shape data of one facet
!
! Computes the shape data of one face in physical coordinates.
! It does all the preparation, so the caller needs no earlier calls.
!
! 1. Build the quadrature points of the face.
! 2. Compute the local shape data of `obj` and of `geofeptr`.
! 3. Map the shape data to physical coordinates.
!
! @note
! Steps 1 and 3 need a concrete child class that overrides
! [[obj_GetFacetQuadraturePoints]] and
! [[obj_GetGlobalFacetElemShapeData]].
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/GetGlobalFacetElemShapeData2_test_1.F90)
!
! See also: [[obj_GetGlobalFacetElemShapeData]],
! [[obj_GetAllGlobalFacetElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetGlobalFacetElemShapeData2( &
    obj, geofeptr, elemsd, facetElemsd, geoElemsd, geoFacetElemsd, &
    localFaceNumber, quad, facetQuad, xij)
    CLASS(AbstractFE_), INTENT(INOUT) :: obj
    !! Finite element object; use a concrete extension of `AbstractFE_`.
    CLASS(AbstractFE_), INTENT(INOUT) :: geofeptr
    !! Finite element of the geometry; use a concrete extension.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Cell shape data seen from the face. Physical data on exit.
    TYPE(ElemShapedata_), INTENT(INOUT) :: facetElemsd
    !! Facet shape data of the face. Physical data on exit.
    TYPE(ElemShapedata_), INTENT(INOUT) :: geoElemsd
    !! Geometry cell shape data seen from the face.
    TYPE(ElemShapedata_), INTENT(INOUT) :: geoFacetElemsd
    !! Geometry facet shape data of the face.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local face number, starting from 1.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Quadrature points of the face in reference cell coordinates.
    !! Set by this routine.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: facetQuad
    !! Quadrature points of the face in facet coordinates.
    !! Set by this routine.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Physical nodal coordinates. Each column is one node.
  END SUBROUTINE obj_GetGlobalFacetElemShapeData2
END INTERFACE

!----------------------------------------------------------------------------
!                                     GetAllGlobalFacetElemShapeData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Map the shape data of every facet to physical coordinates
!
! Maps the local shape data of each face of the element to physical
! coordinates. It sets `tsize` to the number of faces of the element.
! Then it maps entry `i` of each array for face `i`.
!
! @note
! Each array needs at least `tsize` entries. They must hold local shape
! data on entry. Fill them with [[obj_GetAllLocalFacetElemShapeData]]
! first.
! @endnote
!
! @note
! This routine needs a concrete child class that overrides
! [[obj_GetGlobalFacetElemShapeData]].
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/GetAllGlobalFacetElemShapeData_test_1.F90)
!
! See also: [[obj_GetGlobalFacetElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetAllGlobalFacetElemShapeData( &
    obj, elemsd, facetElemsd, tsize, geoElemsd, geoFacetElemsd, xij)
    CLASS(AbstractFE_), INTENT(INOUT) :: obj
    !! Finite element object; use a concrete extension of `AbstractFE_`.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd(:)
    !! Cell shape data seen from each face, indexed by face.
    !! Local data on entry, physical data on exit.
    TYPE(ElemShapedata_), INTENT(INOUT) :: facetElemsd(:)
    !! Facet shape data of each face, indexed by face.
    !! Local data on entry, physical data on exit.
    TYPE(ElemShapedata_), INTENT(INOUT) :: geoElemsd(:)
    !! Geometry cell shape data seen from each face, indexed by face.
    TYPE(ElemShapedata_), INTENT(INOUT) :: geoFacetElemsd(:)
    !! Geometry facet shape data of each face, indexed by face.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Physical nodal coordinates. Each column is one node.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of faces of the element.
  END SUBROUTINE obj_GetAllGlobalFacetElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetIsBrokenSpace@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-02
! summary: Return the broken-space flag of the element
!
! Returns `.TRUE.` if the element belongs to a broken space.
! The flag comes from the basis options stored in the object.
!
! Returns:
!   ans : LOGICAL(LGT) - the `isBrokenSpace` flag
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/GetIsBrokenSpace_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetIsBrokenSpace(obj) RESULT(ans)
    CLASS(AbstractFE_), INTENT(IN) :: obj
    !! Finite element object; use a concrete extension of `AbstractFE_`.
    LOGICAL(LGT) :: ans
    !! `.TRUE.` for a broken space, `.FALSE.` otherwise.
  END FUNCTION obj_GetIsBrokenSpace
END INTERFACE

!----------------------------------------------------------------------------
!                                GetLocalCoordFromGlobalCoord@GeometryMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-26
! summary: Reference coordinates of physical points, by Newton's method
!
! Finds the reference coordinates of physical points in one cell.
! Call it on the finite element of the geometry.
! Column `q` of `xi` is the reference point of column `q` of `x`.
!
! The routine inverts the geometry map of the cell by Newton's method:
!
! 1. Every point starts at the centroid of the reference cell.
! 2. It evaluates the geometry shape functions at the current points.
! 3. It computes the residual and the Jacobian at each point.
! 4. It updates each point by a Gauss-Newton step.
! 5. It stops when the largest residual is below `tol * h`.
!
! Here `h` is the largest extent of `xij` in one direction.
! If the cell dimension equals the space dimension, the step is a
! Newton step.
!
! @note
! The physical points must lie in the cell or on its boundary.
! In the debug build, the routine raises an error when Newton's method
! does not converge in `maxIter` steps.
! @endnote
!
! Formula:
!   $$ \mathbf{r} = \sum_b \mathbf{x}_b \hat{M}_b(\hat{\xi}) - \mathbf{x},
!   \quad \mathbf{J} = \sum_b \mathbf{x}_b \otimes \hat{\nabla} \hat{M}_b,
!   \quad \mathbf{J}^T \mathbf{J} \Delta \hat{\xi}
!   = - \mathbf{J}^T \mathbf{r} $$
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/GetLocalCoordFromGlobalCoord_test_1.F90)
!
! See also: [[obj_GetLocalElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetLocalCoordFromGlobalCoord( &
    obj, xij, x, xi, nrow, ncol, quad, elemsd, tol, maxIter)
    CLASS(AbstractFE_), INTENT(INOUT) :: obj
    !! Finite element of the geometry; use a concrete child class.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Nodal coordinates, `xij(1:nsd, 1:nns)`, one column per node.
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! Physical points, `x(1:nsd, 1:np)`, one column per point.
    REAL(DFP), INTENT(INOUT) :: xi(:, :)
    !! Reference points. The routine fills `xi(1:nrow, 1:ncol)`.
    !! `SIZE(xi, 1)` must be larger than the cell dimension. The routine
    !! uses row `nrow + 1` as work space for the weights of `quad`.
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! Number of rows written, the dimension of the reference cell.
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! Number of columns written, `SIZE(x, 2)`.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Work object. On exit, it holds the reference points.
    TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd
    !! Work object. On exit, it holds the shape data at `xi`.
    REAL(DFP), OPTIONAL, INTENT(IN) :: tol
    !! Tolerance relative to the size of the cell. The default is 1e-10.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: maxIter
    !! Largest number of Newton steps. The default is 20.
  END SUBROUTINE obj_GetLocalCoordFromGlobalCoord
END INTERFACE

!----------------------------------------------------------------------------
!                               GetSlaveFacetQuadraturePoints@GeometryMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-28
! summary: Quadrature points of a master face in the slave cell
!
! An internal face $\Gamma_e$ is shared by a master cell $K^m$ and a slave
! cell $K^s$. `facetQuad` holds the quadrature points of $\Gamma_e$ in the
! local face coordinates of the master cell. The routine returns the same
! points in the reference coordinates of the slave cell. Call it on the
! finite element of the slave cell.
!
! For example, let $K^m = [1,2,3]$ and $K^s = [2,4,3]$ be two triangles
! (global vertex numbers). Their common edge is local face 2 of $K^m$,
! from vertex 2 to 3, and local face 3 of $K^s$, from vertex 3 to 2.
! A point of `facetQuad` has a coordinate $\eta \in [-1, 1]$ along the
! direction of $K^m$: $\eta = -1$ is vertex 2 and $\eta = 1$ is vertex 3.
! Along the direction of $K^s$, the same point has the coordinate
! $-\eta$. The routine finds this coordinate and maps it to the
! reference triangle of $K^s$.
!
! The routine composes three maps of base:
!
! 1. [[FaceLocalToCanonical_]] with the master code $o^m$,
! 2. [[FaceCanonicalToLocal_]] with the slave code $o^s$,
! 3. [[FaceToCellCoord_]] with the local face number of the slave cell.
!
! Formula:
!   $$ \hat{\xi}^s_q = \psi^s\big((o^s)^{-1}(o^m(\hat{\eta}_q))\big) $$
!
! The weights of `quad` are the weights of `facetQuad`.
! Get the codes $o^m$ and $o^s$ from the mesh with `GetFaceOrientation`,
! column `localFaceNumber` of each cell.
!
! @note
! Only line, triangle, quadrangle, tetrahedron and hexahedron cells are
! supported. Both cells must use the same reference domain for the face.
! For a line cell the face is a point, so the codes are not used.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/GetSlaveFacetQuadraturePoints_test_1.F90)
!
! See also: [[obj_GetFacetQuadraturePoints]],
! [[obj_GetLocalCoordFromGlobalCoord]]

INTERFACE
  MODULE SUBROUTINE obj_GetSlaveFacetQuadraturePoints( &
    obj, quad, facetQuad, localFaceNumber, masterFaceOrient, &
    slaveFaceOrient)
    CLASS(AbstractFE_), INTENT(INOUT) :: obj
    !! Finite element of the slave cell; use a concrete child class.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Quadrature points of the face in slave reference                         cell coordinates.
    TYPE(QuadraturePoint_), INTENT(IN) :: facetQuad
    !! Quadrature points of the face in master local face coordinates.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local face number of the face in the slave cell, starting from 1.
    INTEGER(I4B), INTENT(IN) :: masterFaceOrient(:)
    !! Orientation code $o^m$ of the face in the master cell.
    INTEGER(I4B), INTENT(IN) :: slaveFaceOrient(:)
    !! Orientation code $o^s$ of the face in the slave cell.
  END SUBROUTINE obj_GetSlaveFacetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetQuadraturePoints@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Get the cell quadrature points in a child class
!
! Builds the quadrature points of the cell from the quadrature options
! stored in the object.
!
! @note
! This base routine does nothing. In DEBUG mode it raises an error.
! Call it on a concrete child class that overrides it.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/GetQuadraturePoints_test_1.F90)
!
! See also: [[obj_GetTotalQuadraturePoints]],
! [[obj_GetFacetQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE obj_GetQuadraturePoints(obj, quad)
    CLASS(AbstractFE_), INTENT(INOUT) :: obj
    !! Finite element object; use a concrete extension of `AbstractFE_`.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Quadrature points of the cell.
  END SUBROUTINE obj_GetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                            GetFacetQuadraturePoints@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Get the quadrature points of one facet in a child class
!
! Builds the quadrature points of the local face `localFaceNumber`.
! `quad` receives the points in the coordinates of the reference cell.
! `facetQuad` receives the same points in the coordinates of the facet.
!
! @note
! This base routine does nothing. In DEBUG mode it raises an error.
! Call it on a concrete child class that overrides it.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/GetFacetQuadraturePoints_test_1.F90)
!
! See also: [[obj_GetAllFacetQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE obj_GetFacetQuadraturePoints( &
    obj, quad, facetQuad, localFaceNumber)
    CLASS(AbstractFE_), INTENT(INOUT) :: obj
    !! Finite element object; use a concrete extension of `AbstractFE_`.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Quadrature points of the face in reference cell coordinates.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: facetQuad
    !! Quadrature points of the face in facet coordinates.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local face number, starting from 1.
  END SUBROUTINE obj_GetFacetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                         GetAllFacetQuadraturePoints@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Get the quadrature points of every facet
!
! Builds the cell and facet quadrature points for each local face.
! It sets `tsize` to the number of faces of the element.
! Then it fills entry `i` of `quad` and `facetQuad` for face `i`.
!
! @note
! `quad` and `facetQuad` need at least `tsize` entries.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/GetAllFacetQuadraturePoints_test_1.F90)
!
! See also: [[obj_GetFacetQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE obj_GetAllFacetQuadraturePoints( &
    obj, quad, facetQuad, tsize)
    CLASS(AbstractFE_), INTENT(INOUT) :: obj
    !! Finite element object; use a concrete extension of `AbstractFE_`.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad(:)
    !! Cell quadrature points seen from each face, indexed by face.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: facetQuad(:)
    !! Facet quadrature points of each face, indexed by face.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of faces of the element.
  END SUBROUTINE obj_GetAllFacetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                            GetTotalQuadraturePoints@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-09-05
! summary: Return the number of cell quadrature points
!
! Returns the number of quadrature points of the cell rule.
! The value comes from the quadrature options stored in the object.
! The routine does not build a quadrature rule.
!
! Returns:
!   ans : INTEGER(I4B) - number of cell quadrature points
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/GetTotalQuadraturePoints_test_1.F90)
!
! See also: [[obj_GetQuadraturePoints]]

INTERFACE
  MODULE FUNCTION obj_GetTotalQuadraturePoints(obj) RESULT(ans)
    CLASS(AbstractFE_), INTENT(INOUT) :: obj
    !! Finite element object; use a concrete extension of `AbstractFE_`.
    INTEGER(I4B) :: ans
    !! Number of cell quadrature points.
  END FUNCTION obj_GetTotalQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                                  SetQuadratureOrder@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-17
! summary: Set the quadrature order in a child class
!
! Sets the accuracy order of the quadrature rule of the element.
! Pass the orders as the array `order`, or as the scalars `order1`,
! `order2` and `order3` for each direction.
!
! @note
! This base routine does nothing. In DEBUG mode it raises an error.
! Call it on a concrete child class that overrides it.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/SetQuadratureOrder_test_1.F90)
!
! See also: [[obj_SetQuadratureType]], [[obj_GetQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE obj_SetQuadratureOrder(obj, order, order1, order2, order3)
    CLASS(AbstractFE_), INTENT(INOUT) :: obj
    !! Finite element object; use a concrete extension of `AbstractFE_`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order(:)
    !! Quadrature order in each direction.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order1
    !! Quadrature order in direction 1.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order2
    !! Quadrature order in direction 2.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order3
    !! Quadrature order in direction 3.
  END SUBROUTINE obj_SetQuadratureOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                                   SetQuadratureType@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-17
! summary: Set the quadrature type in a child class
!
! Sets the type of the quadrature rule of the element.
! Pass the types as the array `quadratureType`, or as the scalars
! `quadratureType1`, `quadratureType2` and `quadratureType3` for each
! direction.
!
! @note
! This base routine does nothing. In DEBUG mode it raises an error.
! Call it on a concrete child class that overrides it.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/SetQuadratureType_test_1.F90)
!
! See also: [[obj_SetQuadratureOrder]], [[obj_GetQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE obj_SetQuadratureType( &
    obj, quadratureType, quadratureType1, quadratureType2, quadratureType3)
    CLASS(AbstractFE_), INTENT(INOUT) :: obj
    !! Finite element object; use a concrete extension of `AbstractFE_`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType(:)
    !! Quadrature type in each direction.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType1
    !! Quadrature type in direction 1.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType2
    !! Quadrature type in direction 2.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType3
    !! Quadrature type in direction 3.
  END SUBROUTINE obj_SetQuadratureType
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetTopologyType@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-24
! summary: Return the topology type of the reference element
!
! Returns the code of the reference element topology, for example
! a triangle.
!
! Returns:
!   ans : INTEGER(I4B) - topology type code
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/GetTopologyType_test_1.F90)
!
! See also: [[obj_GetBaseContinuity]], [[obj_GetBaseInterpolation]]

INTERFACE
  MODULE FUNCTION obj_GetTopologyType(obj) RESULT(ans)
    CLASS(AbstractFE_), INTENT(IN) :: obj
    !! Finite element object; use a concrete extension of `AbstractFE_`.
    INTEGER(I4B) :: ans
    !! Topology type code.
  END FUNCTION obj_GetTopologyType
END INTERFACE

!----------------------------------------------------------------------------
!                                                      ImportFromToml@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-12
! summary: Initialize the element from a TOML table
!
! Sets up the element from the options in the TOML table `table`.
! Use `elemType` and `nsd` to give values that are not in the table.
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/ImportFromToml_test_1.F90)
!
! See also: [[obj_ImportFromToml2]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table, elemType, nsd)
    CLASS(AbstractFE_), INTENT(INOUT) :: obj
    !! Finite element object; use a concrete extension of `AbstractFE_`.
    TYPE(toml_table), INTENT(INOUT) :: table
    !! TOML table that holds the element data.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: elemType
    !! Element type code from `TypeElemNameOpt`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: nsd
    !! Number of spatial dimensions.
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                      ImportFromToml@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-08
! summary: Initialize the element from a named table of a TOML file
!
! Reads a TOML document, finds the table named `tomlName` and sets up
! the element from it.
! Give the document as a file name `filename` or as an open file `afile`.
!
! If `printToml` is true, the routine also prints the table.
!
! In DEBUG mode, the routine raises an error if the table is missing.
!
! Changes:
!   - 2026-12-17: `printToml` now prints the table
!
! Examples
!
! - [test 2](|classes|AbstractFE/examples/ImportFromToml_test_2.F90)
! - [test 3](|classes|AbstractFE/examples/ImportFromToml_test_3.F90)
!   with `printToml`
!
! See also: [[obj_ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2(obj, tomlName, afile, filename, &
                                        printToml, elemType, nsd)
    CLASS(AbstractFE_), INTENT(INOUT) :: obj
    !! Finite element object; use a concrete extension of `AbstractFE_`.
    CHARACTER(*), INTENT(IN) :: tomlName
    !! Name of the table that holds the element data.
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! TOML file handle.
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! Name of the TOML file.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! If true, print the table. The default is false.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: elemType
    !! Element type code from `TypeElemNameOpt`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: nsd
    !! Number of spatial dimensions.
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetBaseInterpolation@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-16
! summary: Return the basis interpolation code of the element
!
! Returns the four-character code of the basis family, for example
! the code for Lagrange polynomials.
!
! Returns:
!   ans : CHARACTER(4) - interpolation family code
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/GetBaseInterpolation_test_1.F90)
!
! See also: [[obj_GetBaseContinuity]], [[obj_GetIpType]]

INTERFACE
  MODULE FUNCTION obj_GetBaseInterpolation(obj) RESULT(ans)
    CLASS(AbstractFE_), INTENT(IN) :: obj
    !! Finite element object; use a concrete extension of `AbstractFE_`.
    CHARACTER(4) :: ans
    !! Interpolation family code.
  END FUNCTION obj_GetBaseInterpolation
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetBaseContinuity@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Return the basis continuity code of the element
!
! Returns the two-character code of the basis continuity, for
! example `"H1"`.
!
! Returns:
!   ans : CHARACTER(2) - continuity code
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/GetBaseContinuity_test_1.F90)
!
! See also: [[obj_GetBaseInterpolation]], [[obj_GetIpType]]

INTERFACE
  MODULE FUNCTION obj_GetBaseContinuity(obj) RESULT(ans)
    CLASS(AbstractFE_), INTENT(IN) :: obj
    !! Finite element object; use a concrete extension of `AbstractFE_`.
    CHARACTER(2) :: ans
    !! Continuity code.
  END FUNCTION obj_GetBaseContinuity
END INTERFACE

!----------------------------------------------------------------------------
!                                                          GetIpType@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Return the interpolation point type of the element
!
! Returns the code of the interpolation point type, for example
! equidistant points.
!
! Returns:
!   ans : INTEGER(I4B) - interpolation point type code
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/GetIpType_test_1.F90)
!
! See also: [[obj_GetBaseInterpolation]], [[obj_GetBaseContinuity]]

INTERFACE
  MODULE FUNCTION obj_GetIpType(obj) RESULT(ans)
    CLASS(AbstractFE_), INTENT(IN) :: obj
    !! Finite element object; use a concrete extension of `AbstractFE_`.
    INTEGER(I4B) :: ans
    !! Interpolation point type code.
  END FUNCTION obj_GetIpType
END INTERFACE

!----------------------------------------------------------------------------
!                                         GetTotalInterpolationPoints@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-09-05
! summary: Return the number of interpolation points of an element
!
! Returns the number of interpolation points for the given orders and
! point types.
!
! @note
! This base routine does nothing. In DEBUG mode it raises an error.
! Call it on a concrete child class that overrides it.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - number of interpolation points
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/GetTotalInterpolationPoints_test_1.F90)
!
! See also: [[obj_GetInterpolationPoints]]

INTERFACE
  MODULE FUNCTION obj_GetTotalInterpolationPoints( &
    obj, order, ipType) RESULT(ans)
    CLASS(AbstractFE_), INTENT(INOUT) :: obj
    !! Finite element object; use a concrete extension of `AbstractFE_`.
    INTEGER(I4B), INTENT(IN) :: order(:)
    !! Order of the interpolation, in each direction.
    INTEGER(I4B), INTENT(IN) :: ipType(:)
    !! Interpolation point type, in each direction.
    INTEGER(I4B) :: ans
    !! Number of interpolation points.
  END FUNCTION obj_GetTotalInterpolationPoints
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetInterpolationPoints@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Compute the interpolation points of an element
!
! Computes the interpolation points for the given orders and point types.
! The points lie on the element with vertex coordinates `xij`.
! The routine writes them to `ans(1:nrow, 1:ncol)`.
!
! @note
! This base routine does nothing. In DEBUG mode it raises an error.
! Call it on a concrete child class that overrides it.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/GetInterpolationPoints_test_1.F90)
!
! See also: [[obj_GetTotalInterpolationPoints]]

INTERFACE
  MODULE SUBROUTINE obj_GetInterpolationPoints( &
    obj, xij, ans, nrow, ncol, order, ipType, alpha, beta, lambda)
    CLASS(AbstractFE_), INTENT(INOUT) :: obj
    !! Finite element object; use a concrete extension of `AbstractFE_`.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Vertex coordinates of the element, one vertex per column.
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! Interpolation points, one point per column.
    !! The active block is `ans(1:nrow, 1:ncol)`.
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! Number of active rows of `ans`.
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! Number of active columns of `ans`, which is the number of points.
    INTEGER(I4B), INTENT(IN) :: order(:)
    !! Order of the interpolation, in each direction.
    INTEGER(I4B), INTENT(IN) :: ipType(:)
    !! Interpolation point type, in each direction.
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha(:)
    !! Jacobi `alpha` parameter, in each direction.
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta(:)
    !! Jacobi `beta` parameter, in each direction.
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda(:)
    !! Ultraspherical `lambda` parameter, in each direction.
  END SUBROUTINE obj_GetInterpolationPoints
END INTERFACE

!----------------------------------------------------------------------------
!                                                    FixOrientOfNptrs@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-18
! summary: Reorder the node numbers of an element to match its orientation
!
! Reorders the first `tsize` entries of `nptrs` according to the
! orientation stored in the element.
!
! @note
! This base routine does nothing. In DEBUG mode it raises an error.
! Call it on a concrete child class that overrides it.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/FixOrientOfNptrs_test_1.F90)
!
! See also: [[obj_SetOrder]]

INTERFACE
  MODULE SUBROUTINE obj_FixOrientOfNptrs(obj, nptrs, tsize)
    CLASS(AbstractFE_), INTENT(INOUT) :: obj
    !! Finite element object; use a concrete extension of `AbstractFE_`.
    INTEGER(I4B), INTENT(INOUT) :: nptrs(:)
    !! Node numbers of the element; the first `tsize` entries are active.
    INTEGER(I4B), INTENT(IN) :: tsize
    !! Number of active entries in `nptrs`.
  END SUBROUTINE obj_FixOrientOfNptrs
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GetFacetDOFValue@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Project the unit constant on a facet in a child class
!
! Computes the facet coefficients of the constant function 1.
!
! If `onlyFaceBubble` is true, the result holds only the DOFs inside the
! facet.
!
! @note
! The base class does not implement this routine. In `DEBUG` mode it
! reports an error. A child class must override it.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/GetFacetDOFValue_test_1.F90)
!
! See also: [[obj_GetFacetDOFValueFromVertex]],
! [[obj_GetFacetDOFValueFromSTFunc]]

INTERFACE
  MODULE SUBROUTINE obj_GetFacetDOFValueFromConstant( &
    obj, elemsd, facetElemsd, xij, localFaceNumber, ans, tsize, &
    massMat, ipiv, funcValue, onlyFaceBubble, icompo)
    CLASS(AbstractFE_), INTENT(INOUT) :: obj
    !! Finite element object. Use a concrete child class.
    TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd
    !! Shape data of the cell on the facet.
    TYPE(ElemShapeData_), INTENT(INOUT) :: facetElemsd
    !! Shape data of the facet.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Vertex coordinates. Each column is one vertex.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local number of the facet, starting from 1.
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! Coefficients. The first `tsize` entries are set.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of coefficients returned in `ans`.
    REAL(DFP), INTENT(INOUT) :: massMat(:, :)
    !! Work array for the mass matrix.
    !! It must fit the projected basis.
    INTEGER(I4B), INTENT(INOUT) :: ipiv(:)
    !! Work array for the LU pivots.
    REAL(DFP), INTENT(INOUT) :: funcValue(:)
    !! Work array for values at quadrature points.
    LOGICAL(LGT), INTENT(IN) :: onlyFaceBubble
    !! If true, return only the DOFs inside the facet.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: icompo
    !! Component number, starting from 1. The base class ignores it.
  END SUBROUTINE obj_GetFacetDOFValueFromConstant
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GetFacetDOFValue@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Project geometry nodal values onto a facet basis
!
! Projects a function, given by its nodal values on the geometry of a
! facet, on the basis of the facet.
!
! The routine does these steps.
!
! 1. Interpolates `func` to the quadrature points of `geoFacetElemsd`.
! 2. Projects the sampled values on the basis of `facetElemsd`.
!
! Both shape data sets must use the same quadrature points.
!
! If `onlyFaceBubble` is true, the first `tVertices` DOFs are skipped.
! The result then holds only the DOFs inside the facet.
!
! @note
! This routine does not use `elemsd`, `geoElemsd`, `xij` and
! `localFaceNumber`.
! @endnote
!
! Changes:
!   - 2026-12-17: Changed the intent of `func` to `INTENT(IN)`
!
! Formula:
! $$ M_{ij} = \int N_i N_j \, d\Omega, \qquad
! b_i = \int N_i f \, d\Omega, \qquad M c = b. $$
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/GetFacetDOFValue_test_1.F90)
! - [test 3](|classes|AbstractFE/examples/GetFacetDOFValue_test_3.F90)
!   linear data on a cubic facet
! - [test 4](|classes|AbstractFE/examples/GetFacetDOFValue_test_4.F90)
!   with an expression as `func`
!
! See also: [[obj_GetDOFValueFromQuadrature]]

INTERFACE
  MODULE SUBROUTINE obj_GetFacetDOFValueFromVertex( &
    obj, elemsd, facetElemsd, geoElemsd, geoFacetElemsd, xij, &
    localFaceNumber, func, ans, tsize, massMat, ipiv, funcValue, &
    onlyFaceBubble, tVertices)
    CLASS(AbstractFE_), INTENT(INOUT) :: obj
    !! Finite element object. Use a concrete child class.
    TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd
    !! Shape data of the cell on the facet. Not used.
    TYPE(ElemShapeData_), INTENT(INOUT) :: geoElemsd
    !! Shape data of the geometry on the facet. Not used.
    TYPE(ElemShapeData_), INTENT(INOUT) :: facetElemsd
    !! Shape data of the facet. The result uses its basis.
    TYPE(ElemShapeData_), INTENT(INOUT) :: geoFacetElemsd
    !! Geometry shape data of the facet. It interpolates `func`.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Vertex coordinates. Not used.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local number of the facet. Not used.
    REAL(DFP), INTENT(IN) :: func(:)
    !! Nodal values on the geometry of the facet,
    !! `SIZE(func) >= geoFacetElemsd%nns`.
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! Coefficients. The first `tsize` entries are set.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of coefficients returned in `ans`.
    REAL(DFP), INTENT(INOUT) :: massMat(:, :)
    !! Work array for the mass matrix.
    !! It must fit the basis of `facetElemsd`.
    INTEGER(I4B), INTENT(INOUT) :: ipiv(:)
    !! Work array for the LU pivots.
    REAL(DFP), INTENT(INOUT) :: funcValue(:)
    !! Work array for values at quadrature points,
    !! `SIZE(funcValue) >= geoFacetElemsd%nips`.
    LOGICAL(LGT), INTENT(IN) :: onlyFaceBubble
    !! If true, skip the first `tVertices` DOFs.
    INTEGER(I4B), INTENT(IN) :: tVertices
    !! Number of vertex DOFs to skip when `onlyFaceBubble` is true.
  END SUBROUTINE obj_GetFacetDOFValueFromVertex
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GetFacetDOFValue@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Project a user function on a facet in a child class
!
! Projects a user function of space and time on a facet at one time. The
! result is the set of facet coefficients.
!
! If `onlyFaceBubble` is true, the result holds only the DOFs inside the
! facet. The vertex DOFs are left out.
!
! For a vector function, `icompo` selects the component.
!
! @note
! The base class does not implement this routine. In `DEBUG` mode it
! reports an error. A child class must override it.
! @endnote
!
! Examples
!
! - [test 2](|classes|AbstractFE/examples/GetDOFValue_test_2.F90)
!   called by `GetDOFValue` for each facet
!
! See also: [[obj_GetDOFValueFromSTFunc]]

INTERFACE
  MODULE SUBROUTINE obj_GetFacetDOFValueFromSTFunc( &
    obj, elemsd, facetElemsd, xij, times, localFaceNumber, func, ans, tsize, &
    massMat, ipiv, funcValue, onlyFaceBubble, icompo)
    CLASS(AbstractFE_), INTENT(INOUT) :: obj
    !! Finite element object. Use a concrete child class.
    TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd
    !! Shape data of the cell on the facet.
    TYPE(ElemShapeData_), INTENT(INOUT) :: facetElemsd
    !! Shape data of the facet.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Vertex coordinates. Each column is one vertex.
    REAL(DFP), INTENT(IN) :: times
    !! Time at which `func` is evaluated.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local number of the facet, starting from 1.
    TYPE(UserFunction_), INTENT(INOUT) :: func
    !! Scalar or vector function of `(x, y, z, t)`.
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! Coefficients. The first `tsize` entries are set.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of coefficients returned in `ans`.
    REAL(DFP), INTENT(INOUT) :: massMat(:, :)
    !! Work array for the mass matrix.
    !! It must fit the projected basis.
    INTEGER(I4B), INTENT(INOUT) :: ipiv(:)
    !! Work array for the LU pivots.
    REAL(DFP), INTENT(INOUT) :: funcValue(:)
    !! Work array for values at quadrature points.
    LOGICAL(LGT), INTENT(IN) :: onlyFaceBubble
    !! If true, return only the DOFs inside the facet.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: icompo
    !! Component of a vector function. The default is 1.
  END SUBROUTINE obj_GetFacetDOFValueFromSTFunc
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GetEdgeDOFValue@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Project a user function on an edge of a 3D cell in a child class
!
! Projects a user function of space and time on one edge of a 3D cell at
! one time. The result is the set of DOFs inside the edge. The vertex
! DOFs are left out.
!
! The routine subtracts the vertex part of the function and projects the
! rest on the interior functions of the edge. The result follows the
! order of the global DOFs of the edge, as given by `FEDOF%GetEdgeDOF`.
! Set the orientation of the element before the call.
!
! For a vector function, `icompo` selects the component.
!
! @note
! The base class does not implement this routine. In `DEBUG` mode it
! reports an error. A child class must override it.
! @endnote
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
    CLASS(AbstractFE_), INTENT(INOUT) :: obj
    !! Finite element object. Use a concrete child class.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Vertex coordinates of the cell. Each column is one vertex.
    REAL(DFP), INTENT(IN) :: times
    !! Time at which `func` is evaluated.
    INTEGER(I4B), INTENT(IN) :: localEdgeNumber
    !! Local number of the edge in the cell, starting from 1.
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
!                                                    GetEdgeDOFValue@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Project the unit constant on an edge of a 3D cell in a child class
!
! Projects the constant function one on one edge of a 3D cell. The result
! is the set of DOFs inside the edge. Multiply it by a constant to get the
! DOFs of that constant. The vertex DOFs are left out.
!
! The result follows the order of the global DOFs of the edge, as given
! by `FEDOF%GetEdgeDOF`. Set the orientation of the element before the
! call.
!
! @note
! The base class does not implement this routine. In `DEBUG` mode it
! reports an error. A child class must override it.
! @endnote
!
! Examples
!
! - [test 1](|classes|TetrahedronH1LagrangeFE/examples/TetrahedronH1LagrangeFE_GetEdgeDOFValue_test_1.F90)
!
! See also: [[obj_GetEdgeDOFValueFromSTFunc]],
! [[obj_GetFacetDOFValueFromConstant]]

INTERFACE
  MODULE SUBROUTINE obj_GetEdgeDOFValueFromConstant( &
    obj, xij, localEdgeNumber, ans, tsize, massMat, ipiv, funcValue)
    CLASS(AbstractFE_), INTENT(INOUT) :: obj
    !! Finite element object. Use a concrete child class.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Vertex coordinates of the cell. Each column is one vertex.
    INTEGER(I4B), INTENT(IN) :: localEdgeNumber
    !! Local number of the edge in the cell, starting from 1.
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
!                                                    GetFacetDOFValue@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Project a user function on a space-time facet
!
! Projects a user function of space and time on the product of a spatial
! facet and a time element. The time element covers the interval
! `times(1:2)`.
!
! The result is in the block `ans(nrowStart:nrowEnd, ncolStart:ncolEnd)`.
! Rows are spatial DOFs. Columns are time DOFs.
!
! @note
! The base class does not implement this routine. In `DEBUG` mode it
! reports an error. A child class must override it.
! @endnote
!
! Examples
!
! - [test 2](|classes|AbstractFE/examples/GetFacetDOFValue_test_2.F90)
!
! See also: [[obj_GetSTFacetDOFValueFromConstant]]

INTERFACE
  MODULE SUBROUTINE obj_GetSTFacetDOFValueFromSTFunc( &
    obj, elemsd, facetElemsd, timeElemsd, xij, times, localFaceNumber, &
    func, ans, nrowStart, nrowEnd, ncolStart, ncolEnd, massMat, ipiv, &
    funcValue, temp, onlyFaceBubble, icompo)
    CLASS(AbstractFE_), INTENT(INOUT) :: obj
    !! Finite element object. Use a concrete child class.
    TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd
    !! Shape data of the cell on the facet.
    TYPE(ElemShapeData_), INTENT(INOUT) :: facetElemsd
    !! Shape data of the facet.
    TYPE(ElemShapeData_), INTENT(INOUT) :: timeElemsd
    !! Shape data of the time element.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Vertex coordinates. Each column is one vertex.
    REAL(DFP), INTENT(IN) :: times(:)
    !! Start and end of the time interval, `SIZE(times) = 2`.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local number of the facet, starting from 1.
    TYPE(UserFunction_), INTENT(INOUT) :: func
    !! Scalar or vector function of `(x, y, z, t)`.
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! Coefficients. The block given by the four range arguments is set.
    INTEGER(I4B), INTENT(OUT) :: nrowStart
    !! First row of `ans` that is set.
    INTEGER(I4B), INTENT(OUT) :: nrowEnd
    !! Last row of `ans` that is set.
    INTEGER(I4B), INTENT(OUT) :: ncolStart
    !! First column of `ans` that is set.
    INTEGER(I4B), INTENT(OUT) :: ncolEnd
    !! Last column of `ans` that is set.
    REAL(DFP), INTENT(INOUT) :: massMat(:, :)
    !! Work array for the mass matrix.
    !! It must fit the projected basis.
    INTEGER(I4B), INTENT(INOUT) :: ipiv(:)
    !! Work array for the LU pivots.
    REAL(DFP), INTENT(INOUT) :: funcValue(:, :)
    !! Work array for values at quadrature points.
    REAL(DFP), INTENT(INOUT) :: temp(:)
    !! Work array for coefficients.
    LOGICAL(LGT), INTENT(IN) :: onlyFaceBubble
    !! If true, return only the DOFs inside the facet in space.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: icompo
    !! Component of a vector function. The default is 1.
  END SUBROUTINE obj_GetSTFacetDOFValueFromSTFunc
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GetFacetDOFValue@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Project the unit constant on a space-time facet
!
! Computes the coefficients of the constant function 1 on the product of
! a spatial facet and a time element.
!
! The result is in the block `ans(nrowStart:nrowEnd, ncolStart:ncolEnd)`.
! Rows are spatial DOFs. Columns are time DOFs.
!
! @note
! The base class does not implement this routine. In `DEBUG` mode it
! reports an error. A child class must override it.
! @endnote
!
! Examples
!
! - [test 2](|classes|AbstractFE/examples/GetFacetDOFValue_test_2.F90)
!
! See also: [[obj_GetSTFacetDOFValueFromSTFunc]]

INTERFACE
  MODULE SUBROUTINE obj_GetSTFacetDOFValueFromConstant( &
    obj, elemsd, facetElemsd, timeElemsd, xij, times, localFaceNumber, &
    ans, nrowStart, nrowEnd, ncolStart, ncolEnd, massMat, ipiv, funcValue, &
    temp, onlyFaceBubble, icompo)
    CLASS(AbstractFE_), INTENT(INOUT) :: obj
    !! Finite element object. Use a concrete child class.
    TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd
    !! Shape data of the cell on the facet.
    TYPE(ElemShapeData_), INTENT(INOUT) :: facetElemsd
    !! Shape data of the facet.
    TYPE(ElemShapeData_), INTENT(INOUT) :: timeElemsd
    !! Shape data of the time element.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Vertex coordinates. Each column is one vertex.
    REAL(DFP), INTENT(IN) :: times(:)
    !! Start and end of the time interval, `SIZE(times) = 2`.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local number of the facet, starting from 1.
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! Coefficients. The block given by the four range arguments is set.
    INTEGER(I4B), INTENT(OUT) :: nrowStart
    !! First row of `ans` that is set.
    INTEGER(I4B), INTENT(OUT) :: nrowEnd
    !! Last row of `ans` that is set.
    INTEGER(I4B), INTENT(OUT) :: ncolStart
    !! First column of `ans` that is set.
    INTEGER(I4B), INTENT(OUT) :: ncolEnd
    !! Last column of `ans` that is set.
    REAL(DFP), INTENT(INOUT) :: massMat(:, :)
    !! Work array for the mass matrix.
    !! It must fit the projected basis.
    INTEGER(I4B), INTENT(INOUT) :: ipiv(:)
    !! Work array for the LU pivots.
    REAL(DFP), INTENT(INOUT) :: funcValue(:, :)
    !! Work array for values at quadrature points.
    REAL(DFP), INTENT(INOUT) :: temp(:)
    !! Work array for coefficients.
    LOGICAL(LGT), INTENT(IN) :: onlyFaceBubble
    !! If true, return only the DOFs inside the facet in space.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: icompo
    !! Component number, starting from 1. The base class ignores it.
  END SUBROUTINE obj_GetSTFacetDOFValueFromConstant
END INTERFACE

!----------------------------------------------------------------------------
!                                    GetDOFValueFromQuadrature@CellDOFMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-01
! summary: Prepare quadrature and shape data before DOF projection
!
! Computes all DOF coefficients of a cell for a user function of space and
! time. Unlike [[obj_GetDOFValueFromSTFunc]], it also prepares the
! quadrature points and the shape data.
!
! The routine does these steps.
!
! 1. Gets the quadrature points of the cell and of every facet.
! 2. Computes the local shape data of the geometry element and of this
!    element, for the cell and for every facet.
! 3. Maps the shape data to physical coordinates with `xij`.
! 4. Computes the coefficients with `GetDOFValue`.
!
! The caller only supplies the containers. The routine overwrites their
! contents.
!
! Examples
!
! - [test 2](|classes|AbstractFE/examples/GetDOFValue_test_2.F90)
!
! See also: [[obj_GetDOFValueFromSTFunc]]

INTERFACE
  MODULE SUBROUTINE obj_GetDOFValueFromSTFunc2( &
    obj, geofeptr, elemsd, geoelemsd, facetElemsd, geoFacetElemsd, &
    cellElemsd, geoCellElemsd, quad, facetQuad, cellQuad, xij, times, &
    func, ans, tsize, massMat, ipiv, funcValue, temp, &
    icompo)
    CLASS(AbstractFE_), INTENT(INOUT) :: obj
    !! Finite element object. Use a concrete child class.
    CLASS(AbstractFE_), INTENT(INOUT) :: geofeptr
    !! Finite element of the geometry. Use a concrete child class.
    TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd(:)
    !! Output. Shape data of the cell on each facet.
    TYPE(ElemShapeData_), INTENT(INOUT) :: geoelemsd(:)
    !! Output. Shape data of the geometry on each facet.
    TYPE(ElemShapeData_), INTENT(INOUT) :: facetElemsd(:)
    !! Output. Shape data of each facet.
    TYPE(ElemShapeData_), INTENT(INOUT) :: geoFacetElemsd(:)
    !! Output. Geometry shape data of each facet.
    TYPE(ElemShapeData_), INTENT(INOUT) :: cellElemsd
    !! Output. Shape data of the cell.
    TYPE(ElemShapeData_), INTENT(INOUT) :: geoCellElemsd
    !! Output. Geometry shape data of the cell.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad(:)
    !! Output. Cell quadrature points, one set per facet.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: facetQuad(:)
    !! Output. Facet quadrature points, one set per facet.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: cellQuad
    !! Output. Quadrature points of the cell.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Vertex coordinates. Each column is one vertex.
    REAL(DFP), INTENT(IN) :: times
    !! Time at which `func` is evaluated.
    TYPE(UserFunction_), INTENT(INOUT) :: func
    !! Scalar or vector function of `(x, y, z, t)`.
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! Coefficients of all DOFs. The first `tsize` entries are set.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Total number of coefficients returned in `ans`.
    REAL(DFP), INTENT(INOUT) :: massMat(:, :)
    !! Work array for the mass matrix.
    !! It must fit the largest basis that is projected.
    INTEGER(I4B), INTENT(INOUT) :: ipiv(:)
    !! Work array for the LU pivots.
    REAL(DFP), INTENT(INOUT) :: funcValue(:)
    !! Work array for values at quadrature points.
    !! It must hold the largest number of quadrature points.
    REAL(DFP), INTENT(INOUT) :: temp(:)
    !! Work array for the coefficients of one facet or of the cell.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: icompo
    !! Component of a vector function. The default is 1.
  END SUBROUTINE obj_GetDOFValueFromSTFunc2
END INTERFACE

!----------------------------------------------------------------------------
!                                  GetDOFValueFromUserFunction@CellDOFMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Compute vertex, facet and interior cell coefficients
!
! Computes all DOF coefficients of a cell for a user function of space and
! time. The shape data must already be mapped to physical coordinates.
!
! The routine does these steps.
!
! 1. Evaluates `func` at the vertices.
! 2. For a 3D cell, projects `func` on the DOFs inside each edge in turn
!    (`GetEdgeDOFValue`).
! 3. Projects `func` on the bubble DOFs of each facet in turn.
! 4. Projects the remaining difference on the DOFs inside the cell.
!
! The coefficients in `ans` follow this order. First come the vertices.
! In 3D the DOFs of edge 1, edge 2, and so on come next. Then come the
! DOFs of facet 1, facet 2, and so on. The DOFs inside the cell come
! last. This is the order of the cell DOFs.
!
! @note
! The edge and facet steps call `GetEdgeDOFValue` and `GetFacetDOFValue`.
! The base class does not implement them. The child class must provide
! them for the chosen basis.
! @endnote
!
! Changes:
!   - 2026-12-22: Step 2. Before, a 3D cell got no edge values, and the
!     face values went to the places of the edge DOFs. `SetByFunction`
!     was wrong for 3D cells with face DOFs (hexahedron from order 2,
!     tetrahedron from order 3).
!
! Examples
!
! - [test 2](|classes|AbstractFE/examples/GetDOFValue_test_2.F90)
! - [test 3](|classes|ScalarField/examples/SetByFunction_test_3.F90)
!   3D Lagrange fields of orders 1 to 4
!
! See also: [[obj_GetVertexDOFValueFromSTFunc]],
! [[obj_GetFacetDOFValueFromSTFunc]], [[obj_GetInCellDOFValueFromSTFunc]]

INTERFACE
  MODULE SUBROUTINE obj_GetDOFValueFromSTFunc( &
    obj, elemsd, facetElemsd, cellElemsd, xij, times, func, ans, tsize, &
    massMat, ipiv, funcValue, temp, icompo)
    CLASS(AbstractFE_), INTENT(INOUT) :: obj
    !! Finite element object. Use a concrete child class.
    TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd(:)
    !! Shape data of the cell on each facet, indexed by local facet number.
    TYPE(ElemShapeData_), INTENT(INOUT) :: facetElemsd(:)
    !! Shape data of each facet, indexed by local facet number.
    TYPE(ElemShapeData_), INTENT(INOUT) :: cellElemsd
    !! Shape data of the cell, used for the DOFs inside the cell.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Vertex coordinates. Each column is one vertex.
    REAL(DFP), INTENT(IN) :: times
    !! Time at which `func` is evaluated.
    TYPE(UserFunction_), INTENT(INOUT) :: func
    !! Scalar or vector function of `(x, y, z, t)`.
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! Coefficients of all DOFs. The first `tsize` entries are set.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Total number of coefficients returned in `ans`.
    REAL(DFP), INTENT(INOUT) :: massMat(:, :)
    !! Work array for the mass matrix.
    !! It must fit the largest basis that is projected.
    INTEGER(I4B), INTENT(INOUT) :: ipiv(:)
    !! Work array for the LU pivots.
    REAL(DFP), INTENT(INOUT) :: funcValue(:)
    !! Work array for values at quadrature points.
    !! It must hold the largest number of quadrature points.
    REAL(DFP), INTENT(INOUT) :: temp(:)
    !! Work array for the coefficients of one facet or of the cell.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: icompo
    !! Component of a vector function. The default is 1.
  END SUBROUTINE obj_GetDOFValueFromSTFunc
END INTERFACE

!----------------------------------------------------------------------------
!                                  GetVertexDOFValueFromSTFunc@CellDOFMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-01
! summary: Evaluate a user function at cell vertices
!
! Evaluates a user function at the vertices of the cell. The values are
! the vertex DOF coefficients.
!
! The function receives the arguments `(x, y, z, t)`. Spatial coordinates
! beyond the dimension of the cell are zero.
!
! For a vector function, `icompo` selects the component. The default is 1.
! It must not exceed the number of values that `func` returns.
!
! Changes:
!   - 2026-12-17: Removed the limit of 10 values for a vector function
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/GetVertexDOFValue_test_1.F90)
! - [test 2](|classes|AbstractFE/examples/GetVertexDOFValue_test_2.F90)
! - [test 3](|classes|AbstractFE/examples/GetVertexDOFValue_test_3.F90)
!   with a vector function of 12 components
!
! See also: [[obj_GetDOFValueFromSTFunc]]

INTERFACE
  MODULE SUBROUTINE obj_GetVertexDOFValueFromSTFunc( &
    obj, ans, tsize, func, xij, times, icompo)
    CLASS(AbstractFE_), INTENT(INOUT) :: obj
    !! Finite element object. Use a concrete child class.
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! Vertex values. The first `tsize` entries are set.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of vertices of the cell.
    TYPE(UserFunction_), INTENT(INOUT) :: func
    !! Scalar or vector function of `(x, y, z, t)`.
    !! It must accept at least four arguments.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Vertex coordinates. Each column is one vertex, with
    !! at least `tsize` columns.
    REAL(DFP), INTENT(IN) :: times
    !! Time at which `func` is evaluated.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: icompo
    !! Component of a vector function. The default is 1.
  END SUBROUTINE obj_GetVertexDOFValueFromSTFunc
END INTERFACE

!----------------------------------------------------------------------------
!                                            GetInCellDOFValue@CellDOFMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Project the residual onto interior cell degrees of freedom
!
! Computes the coefficients of the DOFs inside a cell. These are the
! DOFs that belong to the cell and not to its vertices or facets.
!
! The routine assumes that `ans(1:offset)` already holds the vertex and
! facet coefficients. It does these steps.
!
! 1. Evaluates `func` at the quadrature points of `cellElemsd`.
! 2. Subtracts the interpolant of `ans(1:offset)` at those points.
! 3. Projects the difference onto the interior basis functions.
! 4. Stores the result in `ans(offset+1:offset+tsize)`.
!
! For a vector function, `icompo` selects the component. The default is 1.
! It must not exceed the number of values that `func` returns.
!
! @note
! The routine does not support matrix functions. A debug build raises an
! error for them.
! @endnote
!
! Changes:
!   - 2026-12-17: Removed the limit of 10 values for a vector function
!   - 2026-12-17: Added debug checks of the return type and arguments of
!     `func`
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/GetInCellDOFValue_test_1.F90)
! - [test 2](|classes|AbstractFE/examples/GetInCellDOFValue_test_2.F90)
!   with a vector function of 12 components
! - [test 3](|classes|AbstractFE/examples/GetInCellDOFValue_test_3.F90)
!   with functions that raise an error in a debug build
! - [test 2](|classes|AbstractFE/examples/GetDOFValue_test_2.F90)
!   as the last step of `GetDOFValue`
!
! See also: [[obj_GetDOFValueFromQuadrature]],
! [[obj_GetDOFValueFromSTFunc]]

INTERFACE
  MODULE SUBROUTINE obj_GetInCellDOFValueFromSTFunc( &
    obj, cellElemsd, func, times, ans, temp, tsize, massMat, ipiv, &
    funcValue, offset, icompo)
    CLASS(AbstractFE_), INTENT(INOUT) :: obj
    !! Finite element object. Use a concrete child class.
    TYPE(ElemShapeData_), INTENT(INOUT) :: cellElemsd
    !! Shape data of the cell, mapped to physical coordinates.
    TYPE(UserFunction_), INTENT(INOUT) :: func
    !! Scalar or vector function of `(x, y, z, t)`.
    !! It must accept at least four arguments.
    REAL(DFP), INTENT(IN) :: times
    !! Time at which `func` is evaluated.
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! On input, `ans(1:offset)` holds the known coefficients.
    !! On output, `ans(offset+1:offset+tsize)` holds the cell coefficients.
    REAL(DFP), INTENT(INOUT) :: temp(:)
    !! Work array, `SIZE(temp) >= cellElemsd%nns`.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of cell coefficients computed.
    REAL(DFP), INTENT(INOUT) :: massMat(:, :)
    !! Work array for the mass matrix.
    !! Both sizes must be at least `cellElemsd%nns`.
    INTEGER(I4B), INTENT(INOUT) :: ipiv(:)
    !! Work array for the LU pivots, `SIZE(ipiv) >= cellElemsd%nns`.
    REAL(DFP), INTENT(INOUT) :: funcValue(:)
    !! Work array, `SIZE(funcValue) >= cellElemsd%nips`.
    INTEGER(I4B), INTENT(IN) :: offset
    !! Number of known coefficients at the start of `ans`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: icompo
    !! Component of a vector function. The default is 1.
  END SUBROUTINE obj_GetInCellDOFValueFromSTFunc
END INTERFACE

!----------------------------------------------------------------------------
!                                    GetDOFValueFromQuadrature@CellDOFMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-01
! summary: Project sampled values onto a cell basis
!
! Projects values given at the quadrature points onto the basis of
! `elemsd`. The projection is an L2 projection. It returns the basis
! coefficients in `ans`.
!
! If `onlyInside` is true, the routine solves only for the DOFs after the
! first `tVertices` DOFs. It then moves them to `ans(1:tsize)`.
! Otherwise, it solves for all `elemsd%nns` DOFs.
!
! @note
! To project a residual, subtract the known part from `func` before the
! call.
! @endnote
!
! Formula:
! $$ M_{ij} = \int N_i N_j \, d\Omega, \qquad
! b_i = \int N_i f \, d\Omega, \qquad M c = b. $$
!
! Examples
!
! - [test 1](|classes|AbstractFE/examples/GetDOFValue_test_1.F90)
!
! See also: [[obj_GetInCellDOFValueFromSTFunc]]

INTERFACE
  MODULE SUBROUTINE obj_GetDOFValueFromQuadrature( &
    obj, elemsd, func, ans, tsize, massMat, ipiv, onlyInside, tVertices)
    CLASS(AbstractFE_), INTENT(INOUT) :: obj
    !! Finite element object. Use a concrete child class.
    TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd
    !! Shape data of the cell, with `elemsd%nips` quadrature points.
    REAL(DFP), INTENT(INOUT) :: func(:)
    !! Values at the quadrature points, `SIZE(func) >= elemsd%nips`.
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! Coefficients, `SIZE(ans) >= elemsd%nns`.
    !! The first `tsize` entries are the result.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of coefficients returned in `ans`.
    REAL(DFP), INTENT(INOUT) :: massMat(:, :)
    !! Work array for the mass matrix.
    !! Both sizes must be at least `elemsd%nns`.
    INTEGER(I4B), INTENT(INOUT) :: ipiv(:)
    !! Work array for the LU pivots, `SIZE(ipiv) >= elemsd%nns`.
    LOGICAL(LGT), INTENT(IN) :: onlyInside
    !! If true, solve only the DOFs after the first `tVertices` DOFs.
    INTEGER(I4B), INTENT(IN) :: tVertices
    !! Number of leading DOFs to skip when `onlyInside` is true.
  END SUBROUTINE obj_GetDOFValueFromQuadrature
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE AbstractFE_Class

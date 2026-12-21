! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
! Vikas Sharma, Ph.D., vickysharma0812@gmail.com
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

MODULE OneDimFEDOF_Class
USE AbstractOneDimFE_Class, ONLY: AbstractOneDimFE_
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE OneDimDomain_Class, ONLY: OneDimDomain_
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

PRIVATE
PUBLIC :: OneDimFEDOF_
PUBLIC :: OneDimFEDOFPointer_

!----------------------------------------------------------------------------
!                                                              OneDimFEDOF_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-14
! summary: Degrees of freedom of a one dimensional finite element space
!
! `OneDimFEDOF_` stores the cell order, the degree of freedom layout and
! the finite element of a one dimensional mesh.
!
! The degrees of freedom are numbered in two groups.
!
! 1. Vertex degrees of freedom come first, one per vertex node.
! 2. Cell degrees of freedom follow. A cell of order `p` has `p - 1` of
!    them, and a cell of order 1 or 0 has none.
!
! Use `Initiate` to build an object and `DEALLOCATE` to release it.
! All components are private.
!
! @note
! The object keeps a pointer to the mesh and does not copy it. The mesh
! must outlive the object.
! @endnote
!
! Examples
!
! - [test 1](|classes|OneDimFEDOF/examples/Initiate_test_1.F90)
! - [test 4](|classes|OneDimFEDOF/examples/Initiate_test_4.F90)
!   with a different order in each cell

TYPE :: OneDimFEDOF_
  PRIVATE
  LOGICAL(LGT) :: isinit = math%no
  !! It is set to true when OneDimFEDOF is initiated
  LOGICAL(LGT) :: isLagrange = math%yes
  !! It is true when `baseInterpolation` is Lagrange.
  LOGICAL(LGT) :: isMaxConSet = math%no
  !! It is true after `GetMaxTotalConnectivity` has set `maxCon`.
  LOGICAL(LGT) :: isMaxQuadPointSet = math%no
  !! It is true after `GetMaxTotalQuadraturePoints` has set
  !! `maxQuadPoint`.
  INTEGER(I4B) :: tdof = math%zero_i
  !! Total number of degrees of freedom
  INTEGER(I4B) :: tCells = math%zero_i
  !! Total number of cells
  INTEGER(I4B) :: tNodes = math%zero_i
  !! Total number of vertex nodes
  INTEGER(I4B) :: maxCon = math%zero_i
  !! maximum size of the connectivity of an element
  INTEGER(I4B) :: maxQuadPoint = math%zero_i
  !! maximum number of quadrature points in an element
  INTEGER(I4B) :: maxCellOrder = math%zero_i
  !! maximum value of cell order
  INTEGER(I4B) :: scaleForQuadOrder = math%two_i
  !! scale used to compute the order of the quadrature.
  !! `quadratureOrder = scaleForQuadOrder * cellOrder`
  CHARACTER(2) :: baseContinuity = "H1"
  !! Continuity of the basis on the reference element.
  !! The allowed values are H1, HCurl, HDiv and DG.
  CHARACTER(4) :: baseInterpolation = "LAGR"
  !! Type of basis functions used for interpolation on the reference
  !! element. The allowed values are:
  !! LAGR for Lagrange,
  !! HIER for hierarchical,
  !! ORTHO for orthogonal,
  !! HERM for Hermite,
  !! SERE for serendipity.
  INTEGER(I4B), ALLOCATABLE :: cellOrder(:)
  !! Order of each cell.
  !! The size is `tCells`.
  !! It is indexed by the local element number.
  INTEGER(I4B), ALLOCATABLE :: cellIA(:)
  !! Start index of the cell degrees of freedom of each cell.
  !! The size is `tCells + 1`.
  !! The cell degrees of freedom of cell `icell` are numbered from
  !! `cellIA(icell)` to `cellIA(icell + 1) - 1`.
  CLASS(AbstractOneDimFE_), POINTER :: fe => NULL()
  !! pointer to finite element object
  !! point, line, triangle, quadrangle, tetrahedron, hexahedron, prism,
  !! pyramid
  CLASS(OneDimDomain_), POINTER :: mesh => NULL()
  !! Pointer to domain

CONTAINS
  PRIVATE

  !@ConstructorMethods
  PROCEDURE, PASS(obj) :: Initiate1 => obj_Initiate1
  !! Initiate OneDimFEDOF by using homogeneous order
  PROCEDURE, PASS(obj) :: Initiate2 => obj_Initiate2
  !! Initiate OneDimFEDOF by using inhomogeneous order
  PROCEDURE, PASS(obj) :: Initiate3 => obj_Initiate3
  !! Initiate OneDimFEDOF from order vector defined for global elements
  GENERIC, PUBLIC :: Initiate => Initiate1, Initiate2, Initiate3
  !! Generic method for initiating OneDimFEDOF
  PROCEDURE, PUBLIC, PASS(obj) :: Copy => obj_Copy
  !! Copy
  GENERIC, PUBLIC :: ASSIGNMENT(=) => Copy
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Deallocate the data
  PROCEDURE, PUBLIC, PASS(obj) :: IsInitiated => obj_IsInitiated
  !! Returns true of the OneDimFEDOF is initiated
  PROCEDURE, PASS(obj) :: AllocateSizes => obj_AllocateSizes
  !! allocate sizes of arrays inside the onedimfedof, used while
  !! constructing the object

  !@IOMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the contents of OneDimFEDOF
  PROCEDURE, PUBLIC, PASS(obj) :: DisplayCellOrder => &
    obj_DisplayCellOrder
  !! Display cell order

  !@TomlMethods
  PROCEDURE, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  !! Import from toml
  PROCEDURE, PASS(obj) :: ImportFromToml2 => obj_ImportFromToml2
  !! Import from toml
  GENERIC, PUBLIC :: ImportFromToml => ImportFromToml1, ImportFromToml2
  !! Import from toml file

  !@SetMethods
  PROCEDURE, PASS(obj) :: SetCellOrder => obj_SetCellOrder
  !! Set the cell order, this is a private method
  PROCEDURE, PUBLIC, PASS(obj) :: SetSparsity => obj_SetSparsity1
  !! Set sparsity in the CSRMatrix by using single OneDimFEDOF
  !! This is for non block matrix
  PROCEDURE, PUBLIC, PASS(obj) :: SetFE => obj_SetFE
  !! Set the finite element for a given `globalElement`

  !@GetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: GetCaseName => obj_GetCaseName
  !! Get the case name of OneDimFEDOF.
  !! It returns `baseContinuity` followed by `baseInterpolation`.
  PROCEDURE, PUBLIC, PASS(obj) :: GetVertexDOF => obj_GetVertexDOF
  !! Get vertex degrees of freedom
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalVertexDOF => obj_GetTotalVertexDOF
  !! Retuns the total number of vertex dof
  PROCEDURE, PUBLIC, PASS(obj) :: GetCellDOF => obj_GetCellDOF
  !! Get cell degrees of freedom
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalCellDOF => obj_GetTotalCellDOF
  !! Get total cell degrees of freedom
  PROCEDURE, PASS(obj) :: GetTotalDOF1 => obj_GetTotalDOF1
  !! Retuns the total degrees of freedom in OneDimFEDOF
  PROCEDURE, PASS(obj) :: GetTotalDOF2 => obj_GetTotalDOF2
  !! Retuns the total dof of an element
  PROCEDURE, PASS(obj) :: GetTotalDOF3 => obj_GetTotalDOF3
  !! Retuns the total dof of an element with opt filter
  GENERIC, PUBLIC :: GetTotalDOF => GetTotalDOF1, GetTotalDOF2, GetTotalDOF3
  !! Generic mehthod for getting the total dof
  PROCEDURE, PUBLIC, PASS(obj) :: GetConnectivity_ => obj_GetConnectivity_
  !! Get the connectivity of an element
  PROCEDURE, PUBLIC, PASS(obj) :: GetConnectivity => obj_GetConnectivity
  PROCEDURE, PUBLIC, PASS(obj) :: GetMeshPointer => obj_GetMeshPointer
  !! Get the mesh pointer
  PROCEDURE, PUBLIC, PASS(obj) :: GetBaseInterpolation => &
    obj_GetBaseInterpolation
  !! Get the base interpolation
  PROCEDURE, PUBLIC, PASS(obj) :: GetCellOrder => obj_GetCellOrder
  !! Get the cell order
  PROCEDURE, PUBLIC, PASS(obj) :: GetMaxTotalConnectivity => &
    obj_GetMaxTotalConnectivity
  !! Get the maximum size of connectivity
  PROCEDURE, PUBLIC, PASS(obj) :: GetMaxTotalQuadraturePoints => &
    obj_GetMaxTotalQuadraturePoints
  !! Get the maximum size of quadrature
  PROCEDURE, PUBLIC, PASS(obj) :: GetFEPointer => obj_GetFEPointer
  !! Get FE pointer
END TYPE OneDimFEDOF_

!----------------------------------------------------------------------------
!                                                        OneDimFEDOFPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer to a `OneDimFEDOF_` object
!
! Use this type to build arrays of pointers to [[OneDimFEDOF_]].

TYPE :: OneDimFEDOFPointer_
  TYPE(OneDimFEDOF_), POINTER :: ptr => NULL()
  !! pointer to the `OneDimFEDOF_` object
END TYPE OneDimFEDOFPointer_

!----------------------------------------------------------------------------
!                                                           Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-14
! summary: Initiate `OneDimFEDOF_` with the same order in every cell
!
! Initiates the object on `mesh`. Every cell gets the polynomial order
! `order`.
!
! This routine builds a one-element order array and passes it on to
! [[OneDimFEDOF_:Initiate2]].
!
! @note
! `obj` is deallocated first, so any earlier content is lost.
! @endnote
!
! @note
! The quadrature order of a cell is always its order times
! `scaleForQuadOrder`. [[OneDimFEDOF_:SetFE]] and
! [[OneDimFEDOF_:GetMaxTotalQuadraturePoints]] set it. So
! `quadratureOrder` and `quadratureNips` have no effect.
! @endnote
!
! Examples
!
! - [test 1](|classes|OneDimFEDOF/examples/Initiate_test_1.F90)
!   Lagrange basis, order 1 and order 2
! - [test 2](|classes|OneDimFEDOF/examples/Initiate_test_2.F90)
!   hierarchical basis
!
! See also: [[OneDimFEDOF_:Initiate2]], [[OneDimFEDOF_:Initiate3]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate1( &
    obj, order, baseContinuity, baseInterpolation, fetype, ipType, &
    basisType, alpha, beta, lambda, quadratureType, quadratureOrder, &
    quadratureNips, quadratureAlpha, quadratureBeta, quadratureLambda, &
    scaleForQuadOrder, mesh)
    CLASS(OneDimFEDOF_), INTENT(INOUT) :: obj
    !! the object to initiate
    INTEGER(I4B), INTENT(IN) :: order
    !! order of every cell
    CHARACTER(*), INTENT(IN) :: baseContinuity
    !! continuity of the basis, for example `"H1"`
    CHARACTER(*), INTENT(IN) :: baseInterpolation
    !! type of basis, for example `"LAGR"` or `"HIER"`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: fetype
    !! finite element type
    !! see `AbstractOneDimFE_` for the default
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: ipType
    !! interpolation point type
    !! see `AbstractOneDimFE_` for the default
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType
    !! type of basis used to build the Lagrange polynomial
    !! used when `baseInterpolation` is `"LAGR"`
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! alpha parameter of the Jacobi polynomial
    !! used when `basisType` is Jacobi
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! beta parameter of the Jacobi polynomial
    !! used when `basisType` is Jacobi
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! parameter of the Ultraspherical polynomial
    !! used when `basisType` is Ultraspherical
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType
    !! quadrature type
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureOrder
    !! no effect: `scaleForQuadOrder` decides the quadrature order
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureNips
    !! no effect: `scaleForQuadOrder` decides the quadrature order
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureAlpha
    !! Jacobi parameter for the quadrature
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureBeta
    !! Jacobi parameter for the quadrature
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureLambda
    !! Ultraspherical parameter for the quadrature
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: scaleForQuadOrder
    !! scale used to compute the quadrature order from the cell order
    !! default is 2
    CLASS(OneDimDomain_), TARGET, INTENT(IN) :: mesh
    !! the one dimensional mesh
  END SUBROUTINE obj_Initiate1
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-14
! summary: Initiate `OneDimFEDOF_` with a given order in each cell
!
! Initiates the object on `mesh`. The array `order` gives the order of
! each cell.
!
! 1. It deallocates `obj`.
! 2. It creates the finite element from `baseContinuity` and
!    `baseInterpolation`.
! 3. It stores the mesh pointer and the number of cells and vertex nodes.
! 4. It sets the cell orders and the degree of freedom layout.
!
! If `order` has one entry, every cell gets that order.
! Otherwise, `order(ii)` is the order of element `ii`.
! The argument `islocal` tells whether `ii` is a local or a global
! element number.
!
! @note
! Elements missing from the mesh are skipped.
! @endnote
!
! @note
! The quadrature order of a cell is always its order times
! `scaleForQuadOrder`. [[OneDimFEDOF_:SetFE]] and
! [[OneDimFEDOF_:GetMaxTotalQuadraturePoints]] set it. So
! `quadratureOrder` and `quadratureNips` have no effect.
! @endnote
!
! Examples
!
! - [test 3](|classes|OneDimFEDOF/examples/Initiate_test_3.F90)
!   hierarchical basis
! - [test 4](|classes|OneDimFEDOF/examples/Initiate_test_4.F90)
!   Lagrange basis
!
! See also: [[OneDimFEDOF_:Initiate1]], [[OneDimFEDOF_:Initiate3]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate2( &
    obj, order, baseContinuity, baseInterpolation, fetype, ipType, &
    basisType, alpha, beta, lambda, islocal, quadratureType, &
    quadratureOrder, quadratureNips, quadratureAlpha, quadratureBeta, &
    quadratureLambda, scaleForQuadOrder, mesh)
    CLASS(OneDimFEDOF_), INTENT(INOUT) :: obj
    !! the object to initiate
    INTEGER(I4B), INTENT(IN) :: order(:)
    !! order of each cell
    !! one entry sets the same order in every cell
    !! otherwise `order(ii)` belongs to element `ii`, see `islocal`
    CHARACTER(*), INTENT(IN) :: baseContinuity
    !! continuity of the basis, for example `"H1"`
    CHARACTER(*), INTENT(IN) :: baseInterpolation
    !! type of basis, for example `"LAGR"` or `"HIER"`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: fetype
    !! finite element type
    !! see `AbstractOneDimFE_` for the default
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: ipType
    !! interpolation point type
    !! used when `baseInterpolation` is `"LAGR"`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType
    !! type of basis used to build the Lagrange polynomial
    !! used when `baseInterpolation` is `"LAGR"`
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! alpha parameter of the Jacobi polynomial
    !! used when `basisType` is Jacobi
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! beta parameter of the Jacobi polynomial
    !! used when `basisType` is Jacobi
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! parameter of the Ultraspherical polynomial
    !! used when `basisType` is Ultraspherical
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: islocal
    !! if true, `ii` in `order(ii)` is a local element number.
    !! if false, `ii` is a global element number.
    !! global numbers are easier for the caller.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType
    !! quadrature type
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureOrder
    !! no effect: `scaleForQuadOrder` decides the quadrature order
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureNips
    !! no effect: `scaleForQuadOrder` decides the quadrature order
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureAlpha
    !! Jacobi parameter for the quadrature
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureBeta
    !! Jacobi parameter for the quadrature
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureLambda
    !! Ultraspherical parameter for the quadrature
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: scaleForQuadOrder
    !! scale used to compute the quadrature order from the cell order
    !! default is 2
    CLASS(OneDimDomain_), TARGET, INTENT(IN) :: mesh
    !! the one dimensional mesh
  END SUBROUTINE obj_Initiate2
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-14
! summary: Initiate `OneDimFEDOF_` with orders given by global element
!
! Works like [[OneDimFEDOF_:Initiate2]], but `order` pairs each global
! element number with its order.
!
! `order` has two rows and one column per element.
! The first row holds the global element number.
! The second row holds the order of that element.
!
! The routine converts `order` to local element numbering and then
! initiates the object.
!
! @note
! `order` must have one column for every element of `mesh`.
! @endnote
!
! @note
! The quadrature order of a cell is always its order times
! `scaleForQuadOrder`. [[OneDimFEDOF_:SetFE]] and
! [[OneDimFEDOF_:GetMaxTotalQuadraturePoints]] set it. So
! `quadratureOrder` and `quadratureNips` have no effect.
! @endnote
!
! Changes:
!   - 2026-12-21: Pass `fetype` and the quadrature arguments on.
!     `quadratureNips` is a scalar, as in the other two routines.
!
! Examples
!
! - [test 5](|classes|OneDimFEDOF/examples/Initiate_test_5.F90)
! - [test 6](|classes|OneDimFEDOF/examples/Initiate_test_6.F90)
!   same finite element as [[OneDimFEDOF_:Initiate2]]
!
! See also: [[OneDimFEDOF_:Initiate1]], [[OneDimFEDOF_:Initiate2]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate3( &
    obj, order, baseContinuity, baseInterpolation, fetype, ipType, &
    basisType, alpha, beta, lambda, quadratureType, quadratureOrder, &
    quadratureNips, quadratureAlpha, quadratureBeta, quadratureLambda, &
    scaleForQuadOrder, mesh)
    CLASS(OneDimFEDOF_), INTENT(INOUT) :: obj
    !! the object to initiate
    INTEGER(I4B), INTENT(IN) :: order(:, :)
    !! element numbers and orders.
    !! the shape is `2` by the number of elements.
    !! `order(1, :)` holds the global element numbers.
    !! `order(2, :)` holds the order of each element.
    CHARACTER(*), INTENT(IN) :: baseContinuity
    !! continuity of the basis, for example `"H1"`
    CHARACTER(*), INTENT(IN) :: baseInterpolation
    !! type of basis, for example `"LAGR"` or `"HIER"`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: fetype
    !! finite element type
    !! see `AbstractOneDimFE_` for the default
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: ipType
    !! interpolation point type
    !! used when `baseInterpolation` is `"LAGR"`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType
    !! type of basis used to build the Lagrange polynomial
    !! used when `baseInterpolation` is `"LAGR"`
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! alpha parameter of the Jacobi polynomial
    !! used when `basisType` is Jacobi
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! beta parameter of the Jacobi polynomial
    !! used when `basisType` is Jacobi
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! parameter of the Ultraspherical polynomial
    !! used when `basisType` is Ultraspherical
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType
    !! quadrature type
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureOrder
    !! no effect: `scaleForQuadOrder` decides the quadrature order
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureNips
    !! no effect: `scaleForQuadOrder` decides the quadrature order
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureAlpha
    !! Jacobi parameter for the quadrature
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureBeta
    !! Jacobi parameter for the quadrature
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureLambda
    !! Ultraspherical parameter for the quadrature
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: scaleForQuadOrder
    !! scale used to compute the quadrature order from the cell order
    !! default is 2
    CLASS(OneDimDomain_), TARGET, INTENT(IN) :: mesh
    !! the one dimensional mesh
  END SUBROUTINE obj_Initiate3
END INTERFACE

!----------------------------------------------------------------------------
!                                                                Copy@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-23
! summary: Copy `obj2` into `obj`
!
! Copies `obj2` into `obj`. The assignment `obj = obj2` calls this
! routine.
!
! `obj` is deallocated first. Then the routine copies all components.
! The copy has its own finite element, a copy of the element of `obj2`.
! Both objects point to the same mesh.
!
! Changes:
!   - 2026-12-21: Copy all components. The copy has its own element.
!
! Examples
!
! - [test 1](|classes|OneDimFEDOF/examples/Copy_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Copy(obj, obj2)
    CLASS(OneDimFEDOF_), INTENT(INOUT) :: obj
    !! the copy
    CLASS(OneDimFEDOF_), INTENT(IN) :: obj2
    !! the object to copy
  END SUBROUTINE obj_Copy
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-20
! summary: Release the data of `OneDimFEDOF_`
!
! Sets every component to its default value and frees `cellOrder`,
! `cellIA` and the finite element. A pointer from `GetFEPointer` is not
! valid any more. The mesh itself is not touched.
!
! It is safe to call this routine on an object that is not initiated.
!
! Changes:
!   - 2026-12-21: Reset all components, also the stored maximum values.
!     Free the finite element.
!
! Examples
!
! - [test 1](|classes|OneDimFEDOF/examples/Deallocate_test_1.F90)
! - [test 2](|classes|OneDimFEDOF/examples/Deallocate_test_2.F90)
!   a second `Initiate` computes the maximum values again

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(OneDimFEDOF_), INTENT(INOUT) :: obj
    !! the object to deallocate
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                         IsInitiated@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-14
! summary: Returns true if the `OneDimFEDOF_` is initiated
!
! Returns true after `Initiate` and false after `DEALLOCATE`.
!
! Returns:
!   ans : LOGICAL(LGT) - true if the object is initiated
!
! Examples
!
! - [test 1](|classes|OneDimFEDOF/examples/Deallocate_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_IsInitiated(obj) RESULT(ans)
    CLASS(OneDimFEDOF_), INTENT(IN) :: obj
    !! the object to check
    LOGICAL(LGT) :: ans
    !! true if the object is initiated
  END FUNCTION obj_IsInitiated
END INTERFACE

!----------------------------------------------------------------------------
!                                                       AllocateSizes@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-06
! summary: Allocate `cellOrder` and `cellIA`
!
! Allocates `cellOrder` with size `tCells` and `cellIA` with size
! `tCells + 1`. The initiate routines call it after they set `tCells`.
!
! This is a private helper. Callers do not need it.

INTERFACE
  MODULE SUBROUTINE obj_AllocateSizes(obj)
    CLASS(OneDimFEDOF_), INTENT(INOUT) :: obj
    !! the object whose arrays are allocated
  END SUBROUTINE obj_AllocateSizes
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Display@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-19
! summary: Display the content of `OneDimFEDOF_`
!
! Prints `msg` and then the components of the object.
! It also prints the finite element and the mesh when they are set.
!
! If the object is not initiated, it prints nothing but `msg` and the
! initiated flag.
!
! Examples
!
! - [test 1](|classes|OneDimFEDOF/examples/ImportFromToml_test_1.F90)
!
! See also: [[OneDimFEDOF_:DisplayCellOrder]]

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(OneDimFEDOF_), INTENT(INOUT) :: obj
    !! the object to display
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before the content
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number of the output
    !! default is the screen
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                   DisplayCellOrder@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-19
! summary: Display the cell order
!
! Prints `msg`, then whether `cellOrder` is allocated, its size and its
! values.
!
! Changes:
!   - 2026-12-21: Print `msg` first.
!
! Examples
!
! - [test 1](|classes|OneDimFEDOF/examples/DisplayCellOrder_test_1.F90)
!
! See also: [[OneDimFEDOF_:Display]]

INTERFACE
  MODULE SUBROUTINE obj_DisplayCellOrder(obj, msg, unitno, full)
    CLASS(OneDimFEDOF_), INTENT(INOUT) :: obj
    !! the object to display
    CHARACTER(*), INTENT(IN) :: msg
    !! message to print first
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number of the output
    !! default is the screen
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: full
    !! if present and true, the routine prints all values of `cellOrder`
  END SUBROUTINE obj_DisplayCellOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                                 ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary: Initiate `OneDimFEDOF_` from a toml table
!
! Initiates `obj` on `mesh` with the data of `table`.
! The routine deallocates `obj` first.
!
! The table can hold these keys.
!
! - `order` gives the order of each cell. It is required.
! - `islocal` tells whether `order(ii)` uses local or global element
!   numbers. The default is true.
! - `scaleForQuadOrder` scales the cell order to get the quadrature
!   order. The default is 2.
!
! The table also holds the keys of the finite element. The routine reads
! them with the finite element object, which gives the base continuity
! and the base interpolation. The keys `order` and `nips` of the
! quadrature table have no effect.
!
! Examples
!
! - [test 1](|classes|OneDimFEDOF/examples/ImportFromToml_test_1.F90)
! - [test 2](|classes|OneDimFEDOF/examples/ImportFromToml_test_2.F90)
!   a different order in each cell
! - [test 3](|classes|OneDimFEDOF/examples/ImportFromToml_test_3.F90)
!   orders 1 to 4, given as a number or as an array
!
! See also: [[OneDimFEDOF_:ImportFromToml2]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table, mesh)
    CLASS(OneDimFEDOF_), INTENT(INOUT) :: obj
    !! the object to initiate
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table to read
    CLASS(OneDimDomain_), TARGET, INTENT(IN) :: mesh
    !! the one dimensional mesh
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                 ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary: Initiate `OneDimFEDOF_` from a named table of a toml file
!
! Reads the toml file, finds the table `tomlName` and initiates `obj`
! from it.
! The table must hold the keys described in
! [[OneDimFEDOF_:ImportFromToml1]].
!
! Give the toml content with `afile` or with `filename`.
!
! Changes:
!   - 2026-12-21: `mesh` is required. Print the table when `printToml` is
!     true.
!
! Examples
!
! - [test 1](|classes|OneDimFEDOF/examples/ImportFromToml_test_1.F90)
!
! See also: [[OneDimFEDOF_:ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2(obj, tomlName, mesh, afile, &
                                        filename, printToml)
    CLASS(OneDimFEDOF_), INTENT(INOUT) :: obj
    !! the object to initiate
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the toml table to read
    CLASS(OneDimDomain_), TARGET, INTENT(IN) :: mesh
    !! the one dimensional mesh
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! toml file that is already open
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! name of the toml file
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! if true, prints the table `tomlName`; default is false
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

!----------------------------------------------------------------------------
!                                                    SetCellOrder@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-22
! summary: Set the order of each cell
!
! Sets `cellOrder` and then rebuilds the degree of freedom layout.
! This method is private.
!
! If `order` has one entry, every cell gets that order.
! Otherwise, `order(ii)` is the order of element `ii`.
! Elements missing from the mesh are skipped.
!
! After this, the routine updates `maxCellOrder`, `cellIA` and `tdof`.
!
! @note
! `obj` must be allocated first, for example by `AllocateSizes`.
! @endnote

INTERFACE
  MODULE SUBROUTINE obj_SetCellOrder(obj, order, islocal)
    CLASS(OneDimFEDOF_), INTENT(INOUT) :: obj
    !! the degree of freedom object
    INTEGER(I4B), INTENT(IN) :: order(:)
    !! order of each cell
    !! one entry sets the same order in every cell
    !! otherwise `order(ii)` belongs to element `ii`, see `islocal`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: islocal
    !! if true, `ii` in `order(ii)` is a local element number.
    !! if false, `ii` is a global element number.
    !! global numbers are easier for the caller.
  END SUBROUTINE obj_SetCellOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                                         SetSparsity@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-09
! summary: Set the sparsity pattern of a `CSRMatrix_`
!
! Sets the sparsity pattern of `mat` for a non-block matrix.
! Two degrees of freedom are coupled when they share an element.
!
! 1. It reads the connectivity of every element.
! 2. It adds the coupling of each degree of freedom of the element.
! 3. It finishes the sparsity pattern of `mat`.
!
! Examples
!
! - [test 4](|classes|OneDimFEDOF/examples/SetSparsity_test_4.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetSparsity1(obj, mat)
    CLASS(OneDimFEDOF_), INTENT(INOUT) :: obj
    !! the degree of freedom object
    TYPE(CSRMatrix_), INTENT(INOUT) :: mat
    !! the matrix whose sparsity pattern is set
  END SUBROUTINE obj_SetSparsity1
END INTERFACE

!----------------------------------------------------------------------------
!                                                              SetFE@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-22
! summary: Set the finite element for one element
!
! Prepares the finite element object `obj%fe` for one element.
! It runs these steps.
!
! 1. It sets the order of the finite element to the cell order of the
!    element.
! 2. It sets the quadrature order to that cell order times
!    `scaleForQuadOrder`.
!
! Call this routine before you use `obj%fe` on an element.
!
! Examples
!
! - [test 1](|classes|OneDimFEDOF/examples/SetFE_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetFE(obj, globalElement, islocal)
    CLASS(OneDimFEDOF_), INTENT(INOUT) :: obj
    !! the degree of freedom object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! element number, see `islocal`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: islocal
    !! if true, `globalElement` is a local element number
  END SUBROUTINE obj_SetFE
END INTERFACE

!----------------------------------------------------------------------------
!                                                         GetCaseName@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-07-27
! summary: Get the case name of the degree of freedom object
!
! Returns the base continuity followed by the base interpolation.
! For example, `"H1"` and `"LAGR"` give `"H1LAGR"`.
!
! Examples
!
! - [test 1](|classes|OneDimFEDOF/examples/GetCaseName_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetCaseName(obj) RESULT(ans)
    CLASS(OneDimFEDOF_), INTENT(IN) :: obj
    !! the degree of freedom object
    CHARACTER(6) :: ans
    !! base continuity and base interpolation joined
  END FUNCTION obj_GetCaseName
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetConnectivity@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-14
! summary: Get the connectivity of an element as a new array
!
! Returns the degree of freedom numbers of one element.
! The vertex degrees of freedom come first, then the cell ones.
! The values are the same as those of [[OneDimFEDOF_:GetConnectivity_]].
!
! The result has one entry for every value that `opt` selects.
!
! Changes:
!   - 2026-12-21: The size of the result follows `opt`.
!
! Examples
!
! - [test 1](|classes|OneDimFEDOF/examples/GetConnectivity_test_1.F90)
! - [test 2](|classes|OneDimFEDOF/examples/GetConnectivity_test_2.F90)
!   all values of `opt`
!
! See also: [[OneDimFEDOF_:GetConnectivity_]]

INTERFACE
  MODULE FUNCTION obj_GetConnectivity(obj, opt, globalElement, islocal) &
    RESULT(ans)
    CLASS(OneDimFEDOF_), INTENT(INOUT) :: obj
    !! the degree of freedom object
    CHARACTER(*), INTENT(IN) :: opt
    !! part of the connectivity to return
    !! the first letter counts: `"V"` for vertex, `"C"` for cell, any
    !! other value for both
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! element number, see `islocal`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: islocal
    !! if true, `globalElement` is a local element number
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! connectivity of the element
  END FUNCTION obj_GetConnectivity
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetConnectivity_@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-14
! summary: Get the connectivity of an element into an existing array
!
! Writes the degree of freedom numbers of one element into `ans`.
! The vertex degrees of freedom come first, then the cell ones.
!
! The first letter of `opt` selects the part to return.
!
! - `"V"`, `"v"` or `"Vertex"` returns the two vertex degrees of freedom.
! - `"C"`, `"c"` or `"Cell"` returns the cell degrees of freedom.
! - Any other value returns both, for example `"A"` for all.
!
! @note
! `ans` must be large enough for the selected values.
! The routine does not check its size.
! @endnote
!
! Changes:
!   - 2026-12-21: Only the first letter of `opt` counts.
!
! Examples
!
! - [test 1](|classes|OneDimFEDOF/examples/GetConnectivity_test_1.F90)
! - [test 2](|classes|OneDimFEDOF/examples/GetConnectivity_test_2.F90)
!   all values of `opt`
!
! See also: [[OneDimFEDOF_:GetConnectivity]]

INTERFACE
  MODULE SUBROUTINE obj_GetConnectivity_(obj, ans, tsize, opt, &
                                         globalElement, islocal)
    CLASS(OneDimFEDOF_), INTENT(INOUT) :: obj
    !! the degree of freedom object
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! connectivity of the element, written in `ans(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `ans`
    CHARACTER(*), INTENT(IN) :: opt
    !! part of the connectivity to return, see the description
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! element number, see `islocal`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: islocal
    !! if true, `globalElement` is a local element number
  END SUBROUTINE obj_GetConnectivity_
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetVertexDOF@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-07
! summary: Get the vertex degree of freedom of a node
!
! Returns the degree of freedom of one vertex node.
! A vertex has one, so `tsize` is always 1.
! The degree of freedom equals the local node number of the vertex.
!
! Examples
!
! - [test 1](|classes|OneDimFEDOF/examples/GetVertexDOF_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_GetVertexDOF(obj, globalNode, ans, tsize, islocal)
    CLASS(OneDimFEDOF_), INTENT(IN) :: obj
    !! the degree of freedom object
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! node number, see `islocal`
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! vertex degree of freedom, written in `ans(1)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `ans`, always 1
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalNode` is a local node number
  END SUBROUTINE obj_GetVertexDOF
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetCellDOF@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-08
! summary: Get the cell degrees of freedom of an element
!
! Returns the numbers of the cell degrees of freedom of one element.
! The numbers are consecutive.
! An element of order 0 or 1 has none, so `tsize` is 0.
!
! @note
! `ans` must be large enough for all cell degrees of freedom.
! The routine does not check its size.
! @endnote
!
! Examples
!
! - [test 1](|classes|OneDimFEDOF/examples/GetCellOrder_test_1.F90)
! - [test 1](|classes|OneDimFEDOF/examples/GetConnectivity_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_GetCellDOF(obj, globalElement, ans, tsize, islocal)
    CLASS(OneDimFEDOF_), INTENT(IN) :: obj
    !! the degree of freedom object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! element number, see `islocal`
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! cell degree of freedom numbers, written in `ans(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `ans`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number
  END SUBROUTINE obj_GetCellDOF
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetCellDOF@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-08
! summary: Returns the number of cell DOF in one element
!
! This function returns the number of cell degrees of freedom of the
! element `globalElement`. It does not count the vertex DOF.
!
! Returns:
!   ans : INTEGER(I4B) - number of cell DOF in the element
!
! Examples
!
! - [test 1](|classes|OneDimFEDOF/examples/GetMethods_test_1.F90)
! - [test 1](|classes|OneDimFEDOF/examples/GetCellOrder_test_1.F90)
!
! See also: [[obj_GetTotalDOF2]], [[obj_GetCellDOF]]

INTERFACE
  MODULE FUNCTION obj_GetTotalCellDOF(obj, globalElement, islocal) &
    RESULT(ans)
    CLASS(OneDimFEDOF_), INTENT(IN) :: obj
    !! OneDimFEDOF object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number
    INTEGER(I4B) :: ans
    !! number of cell DOF in the element
  END FUNCTION obj_GetTotalCellDOF
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetTotalVertexDOF@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-07-29
! summary:  Returns the total number of vertex DOF of the whole object
!
! This function returns the number of vertex DOF in the whole object.
! This equals the number of vertex nodes in the mesh.
!
! Returns:
!   ans : INTEGER(I4B) - total number of vertex DOF
!
! Examples
!
! - [test 1](|classes|OneDimFEDOF/examples/GetVertexDOF_test_1.F90)
!
! See also: [[obj_GetTotalDOF1]]

INTERFACE
  MODULE FUNCTION obj_GetTotalVertexDOF(obj) RESULT(ans)
    CLASS(OneDimFEDOF_), INTENT(IN) :: obj
    !! OneDimFEDOF object
    INTEGER(I4B) :: ans
    !! total number of vertex DOF
  END FUNCTION obj_GetTotalVertexDOF
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetTotalDOF@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-21
! summary: Returns the total number of DOF in the whole object
!
! This function returns the number of DOF of the whole object.
! It counts the vertex DOF and the cell DOF of all elements.
!
! Returns:
!   ans : INTEGER(I4B) - total number of DOF
!
! Examples
!
! - [test 1](|classes|OneDimFEDOF/examples/GetCellOrder_test_1.F90)
! - [test 1](|classes|OneDimFEDOF/examples/Deallocate_test_1.F90)
!
! See also: [[obj_GetTotalVertexDOF]], [[obj_GetTotalDOF2]]

INTERFACE
  MODULE FUNCTION obj_GetTotalDOF1(obj) RESULT(ans)
    CLASS(OneDimFEDOF_), INTENT(IN) :: obj
    !! OneDimFEDOF object
    INTEGER(I4B) :: ans
    !! total number of DOF
  END FUNCTION obj_GetTotalDOF1
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetTotalDOF@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-21
! summary: Returns the total number of DOF in one element
!
! This function returns the number of DOF of the element `globalElement`.
! The count is the 2 vertex DOF plus the cell DOF of the element.
!
! Returns:
!   ans : INTEGER(I4B) - number of DOF in the element
!
! Examples
!
! - [test 1](|classes|OneDimFEDOF/examples/GetMethods_test_1.F90)
! - [test 1](|classes|OneDimFEDOF/examples/GetCellOrder_test_1.F90)
!
! See also: [[obj_GetTotalDOF1]], [[obj_GetTotalDOF3]],
! [[obj_GetTotalCellDOF]]

INTERFACE
  MODULE FUNCTION obj_GetTotalDOF2(obj, globalElement, islocal) RESULT(ans)
    CLASS(OneDimFEDOF_), INTENT(IN) :: obj
    !! OneDimFEDOF object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local number if `islocal` is true
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: islocal
    !! if true, `globalElement` is a local element number
    INTEGER(I4B) :: ans
    !! number of DOF in the element
  END FUNCTION obj_GetTotalDOF2
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetTotalDOF@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-21
! summary: Returns the number of DOF in one element, filtered by `opt`
!
! This function counts the DOF of the element `globalElement`.
! The argument `opt` selects which DOF are counted.
! The routine reads the first letter of `opt`, in upper or lower case.
!
! - `"Vertex"` counts the 2 vertex DOF.
! - `"Cell"` counts the cell DOF.
! - Any other value counts all DOF.
!
! Returns:
!   ans : INTEGER(I4B) - number of selected DOF in the element
!
! Examples
!
! - [test 1](|classes|OneDimFEDOF/examples/GetMethods_test_1.F90)
!
! See also: [[obj_GetTotalDOF2]], [[obj_GetTotalCellDOF]]

INTERFACE
  MODULE FUNCTION obj_GetTotalDOF3(obj, globalElement, opt, islocal) &
    RESULT(ans)
    CLASS(OneDimFEDOF_), INTENT(IN) :: obj
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local number if `islocal` is true
    CHARACTER(*), INTENT(IN) :: opt
    !! filter: "Vertex", "Cell" or "All"
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: islocal
    !! if true, `globalElement` is a local element number
    INTEGER(I4B) :: ans
    !! number of selected DOF in the element
  END FUNCTION obj_GetTotalDOF3
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetMeshPointer@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-23
! summary: Returns a pointer to the mesh
!
! This function returns a pointer to the mesh of the object.
! The pointer targets the mesh stored in `obj`. It is not a copy.
!
! Returns:
!   ans : POINTER to `OneDimDomain_` - the mesh
!
! Examples
!
! - [test 1](|classes|OneDimFEDOF/examples/GetMeshPointer_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetMeshPointer(obj) RESULT(ans)
    CLASS(OneDimFEDOF_), INTENT(IN) :: obj
    !! OneDimFEDOF object
    CLASS(OneDimDomain_), POINTER :: ans
    !! pointer to the mesh
  END FUNCTION obj_GetMeshPointer
END INTERFACE

!----------------------------------------------------------------------------
!                                           GetBaseInterpolation@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-24
! summary: Returns the name of the base interpolation
!
! This function returns the name of the base interpolation of the
! object.
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - name of the base interpolation
!
! Examples
!
! - [test 1](|classes|OneDimFEDOF/examples/GetCaseName_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetBaseInterpolation(obj) RESULT(ans)
    CLASS(OneDimFEDOF_), INTENT(IN) :: obj
    !! OneDimFEDOF object
    CHARACTER(:), ALLOCATABLE :: ans
    !! name of the base interpolation
  END FUNCTION obj_GetBaseInterpolation
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetCellOrder@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-17
! summary:  Returns the polynomial order of one cell
!
! This function returns the order stored for the element
! `globalElement`.
!
! Returns:
!   ans : INTEGER(I4B) - order of the cell
!
! Examples
!
! - [test 1](|classes|OneDimFEDOF/examples/GetCellOrder_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetCellOrder(obj, globalElement, islocal) RESULT(ans)
    CLASS(OneDimFEDOF_), INTENT(IN) :: obj
    !! OneDimFEDOF object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local number if `islocal` is true
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: islocal
    !! if true, `globalElement` is a local element number
    INTEGER(I4B) :: ans
    !! order of the cell
  END FUNCTION obj_GetCellOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                         GetMaxTotalConnectivity@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-17
! summary: Returns the largest number of DOF in any element
!
! This function returns the largest element DOF count over all
! elements. This is the maximum size of an element connectivity.
!
! The first call computes the value and stores it in `obj`. Later
! calls return the stored value.
!
! Returns:
!   ans : INTEGER(I4B) - maximum number of DOF in one element
!
! Examples
!
! - [test 1](|classes|OneDimFEDOF/examples/GetCellOrder_test_1.F90)
!
! See also: [[obj_GetTotalDOF2]]

INTERFACE
  MODULE FUNCTION obj_GetMaxTotalConnectivity(obj) RESULT(ans)
    CLASS(OneDimFEDOF_), INTENT(INOUT) :: obj
    !! OneDimFEDOF object, updated on the first call
    INTEGER(I4B) :: ans
    !! maximum number of DOF in one element
  END FUNCTION obj_GetMaxTotalConnectivity
END INTERFACE

!----------------------------------------------------------------------------
!                                      GetMaxTotalQuadraturePoints@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-17
! summary: Returns the maximum number of quadrature points in an element
!
! This function returns the largest number of quadrature points in any
! element.
!
! For each cell, the quadrature order is the cell order times
! `scaleForQuadOrder`. The first call computes the value and stores it
! in `obj`. Later calls return the stored value.
!
! @note
! The first call changes the quadrature order of the finite element. Call
! [[OneDimFEDOF_:SetFE]] before you use the element.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - maximum number of quadrature points
!
! Changes:
!   - 2026-12-21: Return the maximum, not the value of the last cell.
!
! Examples
!
! - [test 1](|classes|OneDimFEDOF/examples/GetMaxTotalQuadraturePoints_test_1.F90)
! - [test 2](|classes|OneDimFEDOF/examples/GetMaxTotalQuadraturePoints_test_2.F90)
!   a different order in each cell

INTERFACE
  MODULE FUNCTION obj_GetMaxTotalQuadraturePoints(obj) RESULT(ans)
    CLASS(OneDimFEDOF_), INTENT(INOUT) :: obj
    !! OneDimFEDOF object, updated on the first call
    INTEGER(I4B) :: ans
    !! maximum number of quadrature points
  END FUNCTION obj_GetMaxTotalQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetFEPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-21
! summary:  Get the finite element pointer
!
! This function returns a pointer to the finite element object of `obj`.
! The pointer targets the object stored in `obj`. It is not a copy.
!
! The pointer is not associated before `Initiate` and after `DEALLOCATE`.
!
! Returns:
!   ans : POINTER to `AbstractOneDimFE_` - the finite element
!
! Examples
!
! - [test 1](|classes|OneDimFEDOF/examples/GetMeshPointer_test_1.F90)
! - [test 2](|classes|OneDimFEDOF/examples/SetFE_test_1.F90)
! - [test 3](|classes|OneDimFEDOF/examples/Deallocate_test_1.F90)
!
! See also: [[OneDimFEDOF_:GetMeshPointer]]

INTERFACE
  MODULE FUNCTION obj_GetFEPointer(obj) RESULT(ans)
    CLASS(OneDimFEDOF_), INTENT(IN) :: obj
    !! OneDimFEDOF object
    CLASS(AbstractOneDimFE_), POINTER :: ans
    !! pointer to the finite element
  END FUNCTION obj_GetFEPointer
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE OneDimFEDOF_Class

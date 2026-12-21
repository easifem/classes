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
! date: 2021-07-15
! summary: Native serial finite element matrix field
!
! This module defines [[MatrixField_]], the native implementation of
! [[AbstractMatrixField_]]. It stores a global finite element matrix
! (tangent, stiffness, mass) in a CSR matrix and uses the
! `NATIVE_SERIAL` engine.
!
! A [[MatrixField_]] is created from a node field, for example a
! [[ScalarField_]] or a [[VectorField_]]. The degrees of freedom and the
! sparsity pattern come from the FEDOF of that node field.

MODULE MatrixField_Class
USE AbstractField_Class, ONLY: AbstractField_
USE AbstractMatrixField_Class, ONLY: AbstractMatrixField_
USE AbstractNodeField_Class, ONLY: AbstractNodeField_
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: math => TypeMathOpt
USE DirichletBC_Class, ONLY: DirichletBC_
USE DirichletBC_Class, ONLY: DirichletBCPointer_
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDOF_Class, ONLY: FEDOFPointer_
USE FieldOpt_Class, ONLY: TypeFieldOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DOF_FMT
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
IMPLICIT NONE
PRIVATE

PUBLIC :: MatrixField_
PUBLIC :: MatrixFieldPointer_
PUBLIC :: MatrixFieldAllocate
PUBLIC :: MatrixFieldDeallocate
PUBLIC :: MatrixFieldDisplay

INTEGER(I4B), PARAMETER :: MYSTORAGEFORMAT = TypeFieldOpt%storageFormatDOF
INTEGER(I4B), PRIVATE, PARAMETER :: IPAR_LENGTH = 14
INTEGER(I4B), PRIVATE, PARAMETER :: FPAR_LENGTH = 14

!----------------------------------------------------------------------------
!                                                   MatrixFieldPrecondition_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-13
! summary: Preconditioning matrix of a matrix field
!
! This type stores the preconditioning matrix of [[MatrixField_]]. It is
! meant for internal use. The storage depends on the preconditioner and
! on the linear solver library. Incomplete LU preconditioners (ILUT and
! its variants) are stored in the Modified Sparse Row (MSR) format of
! the Sparsekit library.
!
! The factors are L and U. L has a unit diagonal, which is not stored.
! In the MSR format, with n rows and nnz = number of nonzeros + 1:
!
!- A(1:n) contains the inverse of the diagonal of U.
!- A(n+2:nnz) contains the off-diagonal entries of L and U, stored row
!  by row. In each row, the entries of L come first.
!- JA(n+2:nnz) contains their column indices.
!- JA(1:n+1) points to the beginning of each row in A and JA.
!  For i <= n + 1, JA(i) is the start of row i.
!- JU(i) points to the first entry of U in row i.
!
! [[MatrixField_:SetPrecondition]] builds the factors. ILUTP and ILUDP
! factor `A P`, where `P` permutes the columns: column j of `A P` is
! column IPERM(j) of `A`.
!
! See also: [[MatrixField_]]

TYPE :: MatrixFieldPrecondition_
  LOGICAL(LGT) :: isInitiated = math%no
  !! True if the preconditioner is initiated
  INTEGER(I4B) :: pmatName = math%zero_i
  !! Name (kind) of the preconditioner
  INTEGER(I4B) :: nnz = math%zero_i
  !! Number of entries in A and JA, n + 1 + off-diagonal entries
  INTEGER(I4B) :: ncol = math%zero_i
  !! Number of columns
  INTEGER(I4B) :: nrow = math%zero_i
  !! Number of rows
  INTEGER(I4B) :: lfil = math%zero_i
  !! Fill-in parameter of ILUT and ILUK
  INTEGER(I4B) :: mbloc = math%zero_i
  !! Block size for the permutation of ILUTP and ILUDP
  REAL(DFP) :: alpha = math%zero
  !! Diagonal compensation parameter of ILUD and ILUDP
  REAL(DFP) :: droptol = math%zero
  !! Drop tolerance
  REAL(DFP) :: permtol = math%zero
  !! Permutation tolerance
  REAL(DFP), ALLOCATABLE :: A(:)
  !! Values in MSR format
  INTEGER(I4B), ALLOCATABLE :: JA(:)
  !! Column indices and row pointers in MSR format
  INTEGER(I4B), ALLOCATABLE :: IA(:)
  !! Row pointers
  INTEGER(I4B), ALLOCATABLE :: JU(:)
  !! Pointers to the diagonal of U
  INTEGER(I4B), ALLOCATABLE :: IPERM(:)
  !! Permutation of the columns, size 2n, only for ILUTP and ILUDP.
  !! IPERM(1:n) is the old number of each column, and IPERM(n+1:2n) is
  !! the new number.
  INTEGER(I4B), ALLOCATABLE :: LEVS(:)
  !! Fill levels of ILUK
END TYPE MatrixFieldPrecondition_

!----------------------------------------------------------------------------
!                                               MatrixFieldPreconditionCopy
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-16
! summary: Copy a preconditioner
!
! This routine copies all components of `obj2` into `obj`.
! It copies the scalar components and the allocated arrays.
! `obj` gets its own arrays, so later changes to `obj2` do not affect it.
!
! Examples
!
! - [test 1](|classes|MatrixField/examples/MatrixFieldPreconditionCopy_test_1.F90)
!
! See also: [[MatrixFieldPrecondition_]]

INTERFACE
  MODULE SUBROUTINE MatrixFieldPreconditionCopy(obj, obj2)
    TYPE(MatrixFieldPrecondition_), INTENT(INOUT) :: obj
    !! preconditioner to copy into
    TYPE(MatrixFieldPrecondition_), INTENT(IN) :: obj2
    !! preconditioner to copy from
  END SUBROUTINE MatrixFieldPreconditionCopy
END INTERFACE

!----------------------------------------------------------------------------
!                                                              MatrixField_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-15
! summary: Native serial finite element matrix
!
! [[MatrixField_]] stores a global finite element matrix in the CSR
! matrix `mat`. Its rows and columns are the degrees of freedom of a
! node field, stored in `DOF_FMT`. The index of node `i` and degree of
! freedom `j` is `(j - 1) * tNodes + i`.
!
! An instance is created by [[obj_Initiate1]] from a [[ScalarField_]],
! a [[VectorField_]] or another [[MatrixField_]].
!
! Dirichlet boundary conditions are applied by [[obj_ApplyDirichletBC1]].
! It stores the Dirichlet degrees of freedom in `dbcPtrs` and the
! columns of `mat` for these degrees of freedom in `submat`. Then
! [[obj_ApplyDirichletBCToRHS]] uses `submat` to correct the rhs.
!
! Changes:
!   - 2026-12-05: Removed `GetDirichletBCSubMat` and `SetFromSTMatrix`
!     (easifem/classes#710).
!
! See also: [[AbstractMatrixField_]], [[CSRMatrix_]]

TYPE, EXTENDS(AbstractMatrixField_) :: MatrixField_
  LOGICAL(LGT) :: isRectangle = math%no
  !! True if the matrix is a rectangle matrix
  LOGICAL(LGT) :: isSubmatInit = math%no
  !! True if the submatrix is initiated
  INTEGER(I4B) :: tdbcPtrs = math%zero_i
  !! Number of Dirichlet degrees of freedom in `dbcPtrs`
  INTEGER(I4B) :: tsubIndices = math%zero_i
  !! Number of entries in `subIndices`
  TYPE(CSRMatrix_) :: mat
  !! Main csr sparse matrix which is formed internally
  TYPE(MatrixFieldPrecondition_) :: pmat
  !! Preconditioner, formed internallly
  TYPE(CSRMatrix_) :: submat
  !! Columns of `mat` for the Dirichlet degrees of freedom, used to
  !! apply the Dirichlet boundary condition to the rhs
  INTEGER(I4B), ALLOCATABLE :: dbcPtrs(:)
  !! Dirichlet degrees of freedom (columns of `mat`)
  INTEGER(I4B), ALLOCATABLE :: subIndices(:)
  !! Indices of the entries of `submat` in `mat`

CONTAINS
  ! @ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate1 => obj_Initiate1
  !! Initiate matrix from a node field or another matrix field
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate2 => obj_Initiate2
  !! Initiate matrix from a row and a column node field
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Deallocate the field
  FINAL :: obj_Final
  !! Deallocate the field

  !@IOMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the field
  PROCEDURE, PUBLIC, PASS(obj) :: IMPORT => obj_Import
  !! Import from an HDF5 file
  PROCEDURE, PUBLIC, PASS(obj) :: ImportPmat => obj_ImportPmat
  !! Import the preconditioner from an HDF5 file
  PROCEDURE, PUBLIC, PASS(obj) :: Export => obj_Export
  !! Export to an HDF5 file
  PROCEDURE, PUBLIC, PASS(obj) :: ExportPmat => obj_ExportPmat
  !! Export the preconditioner to an HDF5 file
  PROCEDURE, PUBLIC, PASS(obj) :: SPY => obj_SPY
  !! Plot the sparsity pattern in various file formats

  ! Deferred methods from AbstractMatrixField and AbstractField
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalPhysicalVars => &
    obj_GetTotalPhysicalVars
  !! Get the number of physical variables
  PROCEDURE, PUBLIC, PASS(obj) :: GetPhysicalNames => &
    obj_GetPhysicalNames
  !! Get the names of the physical variables
  PROCEDURE, PUBLIC, PASS(obj) :: GetSpaceCompo => obj_GetSpaceCompo
  !! Get the space components of the physical variables
  PROCEDURE, PUBLIC, PASS(obj) :: GetTimeCompo => obj_GetTimeCompo
  !! Get the time components of the physical variables
  PROCEDURE, PUBLIC, PASS(obj) :: GetStorageFMT => obj_GetStorageFMT
  !! Get the storage format of the matrix field

  !@GetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: IsSubmatInitiated => &
    obj_IsSubmatInitiated
  !! True if the Dirichlet submatrix is initiated
  PROCEDURE, PUBLIC, PASS(obj) :: Size => obj_Size
  !! Get the size of the matrix
  PROCEDURE, PUBLIC, PASS(obj) :: Shape => obj_Shape
  !! Get the shape of the matrix
  PROCEDURE, PUBLIC, PASS(obj) :: Get1 => obj_Get1
  !! Get an element matrix
  PROCEDURE, PUBLIC, PASS(obj) :: Get2 => obj_Get2
  !! Get a single entry by node and dof
  PROCEDURE, PUBLIC, PASS(obj) :: Get3 => obj_Get3
  !! Get the block of two physical variables
  PROCEDURE, PUBLIC, PASS(obj) :: Get4 => obj_Get4
  !! Get the block of two degrees of freedom
  PROCEDURE, PUBLIC, PASS(obj) :: Get5 => obj_Get5
  !! Get a single entry by physical variable and dof
  PROCEDURE, PUBLIC, PASS(obj) :: Get6 => obj_Get6
  !! Get a single entry by space and time components
  PROCEDURE, PUBLIC, PASS(obj) :: Get7 => obj_Get7
  !! Get a block of nodes and components

  ! @GetRowMethods
  PROCEDURE, PUBLIC, PASS(obj) :: GetRow1 => obj_GetRow1
  !! Get a row given by node and dof
  PROCEDURE, PUBLIC, NON_OVERRIDABLE, PASS(obj) :: GetRow2 => obj_GetRow2
  !! Get a row given by node, physical variable and dof
  PROCEDURE, PUBLIC, NON_OVERRIDABLE, PASS(obj) :: GetRow3 => obj_GetRow3
  !! Get a row given by node and components
  PROCEDURE, PUBLIC, PASS(obj) :: GetRow4 => obj_GetRow4
  !! Get the sum of the rows of a node for several time components
  PROCEDURE, PUBLIC, PASS(obj) :: GetRow5 => obj_GetRow5
  !! Get the sum of the rows of a node for several space components
  PROCEDURE, PUBLIC, PASS(obj) :: GetRow6 => obj_GetRow6
  !! Get the sum of the rows of several nodes and time components
  PROCEDURE, PUBLIC, PASS(obj) :: GetRow7 => obj_GetRow7
  !! Get the sum of the rows of several nodes and space components

  ! @GetColMethods
  PROCEDURE, PUBLIC, PASS(obj) :: GetColumn1 => obj_GetColumn1
  !! Get a column given by node and dof
  PROCEDURE, PUBLIC, PASS(obj) :: GetColumn2 => obj_GetColumn2
  !! Get a column given by node, physical variable and dof
  PROCEDURE, PUBLIC, PASS(obj) :: GetColumn3 => obj_GetColumn3
  !! Get a column given by node and components
  PROCEDURE, PUBLIC, PASS(obj) :: GetColumn4 => obj_GetColumn4
  !! Get the sum of the columns of a node for several time components
  PROCEDURE, PUBLIC, PASS(obj) :: GetColumn5 => obj_GetColumn5
  !! Get the sum of the columns of a node for several space components
  PROCEDURE, PUBLIC, PASS(obj) :: GetColumn6 => obj_GetColumn6
  !! Get the sum of the columns of several nodes and time components
  PROCEDURE, PUBLIC, PASS(obj) :: GetColumn7 => obj_GetColumn7
  !! Get the sum of the columns of several nodes and space components

  ! @SetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Set1 => obj_Set1
  !! Set an element matrix
  PROCEDURE, PUBLIC, PASS(obj) :: Set2 => obj_Set2
  !! Set all entries, or a block of nodes, to a scalar
  PROCEDURE, PUBLIC, PASS(obj) :: Set3 => obj_Set3
  !! Set a single entry by node and dof
  PROCEDURE, PUBLIC, PASS(obj) :: Set4 => obj_Set4
  !! Set the block of two physical variables
  PROCEDURE, PUBLIC, PASS(obj) :: Set5 => obj_Set5
  !! Set the block of two degrees of freedom
  PROCEDURE, PUBLIC, PASS(obj) :: Set6 => obj_Set6
  !! Set a single entry by physical variable and dof
  PROCEDURE, PUBLIC, PASS(obj) :: Set7 => obj_Set7
  !! Set a single entry by space and time components
  PROCEDURE, PUBLIC, PASS(obj) :: Set8 => obj_Set8
  !! Set a block of nodes and components to a scalar
  PROCEDURE, PUBLIC, PASS(obj) :: Set9 => obj_Set9
  !! Set a block of nodes and time components to a scalar
  PROCEDURE, PUBLIC, PASS(obj) :: Set10 => obj_Set10
  !! Set a block of nodes and space components to a scalar
  PROCEDURE, PUBLIC, PASS(obj) :: Set11 => obj_Set11
  !! Set or add another matrix field
  PROCEDURE, PUBLIC, PASS(obj) :: SetToSTMatrix => obj_SetToSTMatrix
  !! Set a space matrix into a time block of `obj`

  ! SET:
  ! @SetRowMethods
  PROCEDURE, PUBLIC, PASS(obj) :: SetRow1 => obj_SetRow1
  !! Set a row given by node and dof
  PROCEDURE, PUBLIC, NON_OVERRIDABLE, PASS(obj) :: SetRow2 => obj_SetRow2
  !! Set a row given by node, physical variable and dof
  PROCEDURE, PUBLIC, NON_OVERRIDABLE, PASS(obj) :: SetRow3 => obj_SetRow3
  !! Set a row given by node and components
  PROCEDURE, PUBLIC, PASS(obj) :: SetRow4 => obj_SetRow4
  !! Set rows of a node for several time components
  PROCEDURE, PUBLIC, PASS(obj) :: SetRow5 => obj_SetRow5
  !! Set rows of a node for several space components
  PROCEDURE, PUBLIC, PASS(obj) :: SetRow6 => obj_SetRow6
  !! Set rows of several nodes and time components
  PROCEDURE, PUBLIC, PASS(obj) :: SetRow7 => obj_SetRow7
  !! Set rows of several nodes and space components

  ! @SetColMethods
  PROCEDURE, PUBLIC, PASS(obj) :: SetColumn1 => obj_SetColumn1
  !! Set a column given by node and dof
  PROCEDURE, PUBLIC, NON_OVERRIDABLE, PASS(obj) :: SetColumn2 => &
    obj_SetColumn2
  !! Set a column given by node, physical variable and dof
  PROCEDURE, PUBLIC, NON_OVERRIDABLE, PASS(obj) :: SetColumn3 => &
    obj_SetColumn3
  !! Set a column given by node and components
  PROCEDURE, PUBLIC, PASS(obj) :: SetColumn4 => obj_SetColumn4
  !! Set columns of a node for several time components
  PROCEDURE, PUBLIC, PASS(obj) :: SetColumn5 => obj_SetColumn5
  !! Set columns of a node for several space components
  PROCEDURE, PUBLIC, PASS(obj) :: SetColumn6 => obj_SetColumn6
  !! Set columns of several nodes and time components
  PROCEDURE, PUBLIC, PASS(obj) :: SetColumn7 => obj_SetColumn7
  !! Set columns of several nodes and space components

  ! @MatvecMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Matvec1 => obj_Matvec1
  !! Matrix vector multiplication with Fortran arrays
  PROCEDURE, PUBLIC, PASS(obj) :: Matvec2 => obj_Matvec2
  !! Matrix vector multiplication with node fields

  ! @LUSolveMethods
  PROCEDURE, PUBLIC, PASS(obj) :: ILUSOLVE1 => obj_ILUSOLVE1
  !! Solve (LU) sol = rhs with Fortran arrays
  PROCEDURE, PUBLIC, PASS(obj) :: ILUSOLVE2 => obj_ILUSOLVE2
  !! Solve (LU) sol = rhs with node fields

  ! @PreconditionMethods
  PROCEDURE, PUBLIC, PASS(obj) :: SetPrecondition => obj_SetPrecondition
  !! Build the incomplete LU preconditioner of the matrix
  PROCEDURE, PUBLIC, PASS(obj) :: GetPrecondition => obj_GetPrecondition
  !! Get the factors L and U in one matrix field
  PROCEDURE, PUBLIC, PASS(obj) :: ReversePermutation => &
    obj_ReversePermutation
  !! Undo the column permutation of the preconditioner

  ! @DiagonalMethods
  PROCEDURE, PUBLIC, PASS(obj) :: GetDiagonal => obj_GetDiagonal
  !! Get the diagonal of the matrix

  ! @DiagonalScalingMethods
  PROCEDURE, PUBLIC, PASS(obj) :: DiagonalScaling => obj_DiagonalScaling
  !! Scale the matrix by a diagonal

  ! @SpectralMethods
  PROCEDURE, PUBLIC, PASS(obj) :: SymSchurLargestEigenVal => &
    obj_SymSchurLargestEigenVal
  !! Largest eigenvalues of a symmetric Schur complement
  PROCEDURE, PUBLIC, PASS(obj) :: SymLargestEigenVal => &
    obj_SymLargestEigenVal
  !! Largest eigenvalues of a symmetric matrix

  ! @DBCMethods
  PROCEDURE, PUBLIC, PASS(obj) :: ApplyDirichletBC1 => obj_ApplyDirichletBC1
  !! Apply the Dirichlet boundary condition to the matrix
  GENERIC, PUBLIC :: ApplyDirichletBC => ApplyDirichletBC1
  !! Generic method to apply the Dirichlet boundary condition
  PROCEDURE, PUBLIC, PASS(obj) :: ApplyDirichletBCtoRHS => &
    obj_ApplyDirichletBCToRHS
  !! Apply the Dirichlet boundary condition to a rhs

  ! @UnaryMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Scal => obj_Scal
  !! Scale the matrix, `obj` = a * `obj`

END TYPE MatrixField_

!----------------------------------------------------------------------------
!                                                     MatrixFieldPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-15
! summary: Pointer to a matrix field
!
! This type holds a pointer to a [[MatrixField_]], so that arrays of
! matrix fields of different child classes can be built.

TYPE :: MatrixFieldPointer_
  CLASS(MatrixField_), POINTER :: ptr => NULL()
  !! pointer to a matrix field
END TYPE MatrixFieldPointer_

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-09
! summary: Deallocate a preconditioner
!
! This routine deallocates the arrays of [[MatrixFieldPrecondition_]]
! and resets its scalar components to their default values.
!
! Examples
!
! - [test 2](|classes|MatrixField/examples/Deallocate_test_2.F90)
!
! See also: [[obj_Deallocate]]

INTERFACE MatrixFieldDeallocate
  MODULE SUBROUTINE Pmat_Deallocate(obj)
    TYPE(MatrixFieldPrecondition_), INTENT(INOUT) :: obj
    !! preconditioner
  END SUBROUTINE Pmat_Deallocate
END INTERFACE MatrixFieldDeallocate

!----------------------------------------------------------------------------
!                                                   Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-16
! summary: Finalizer of a matrix field
!
! The compiler calls this finalizer when a `MatrixField_` object is
! destroyed. It calls `obj%DEALLOCATE()`, so you need not call it.
!
! See also: [[obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-16
! summary: Initiate a matrix field from a node field or a matrix field
!
! This routine deallocates `obj` and initiates it from `obj2`. First it
! copies the data of [[AbstractField_]] (name, engine, FEDOF pointers)
! from `obj2`. Then:
!
!- If `obj2` is a node field, for example a [[ScalarField_]] or a
!  [[VectorField_]], it creates a square CSR matrix. The matrix has one
!  row per degree of freedom of `obj2`, in `DOF_FMT`. The matrix
!  property is `"UNSYM"`, and the sparsity pattern comes from the FEDOF
!  of `obj2`. All entries are zero.
!- If `obj2` is a [[MatrixField_]], it copies `mat`, `submat`, `pmat`,
!  `dbcPtrs` and `subIndices` from `obj2`. It also copies the Dirichlet
!  state `tdbcPtrs`, `tsubIndices` and `isSubmatInit`.
!  `ApplyDirichletBC()` on the copy then uses the stored `dbcPtrs`.
!
! `obj2` must be initiated.
!
! Changes:
!   - 2026-11-09: The CSR matrix is created with `matrixProp` "UNSYM".
!   - 2026-11-11: Set `rowFedof` and `colFedof` (square matrix) from `obj2`.
!   - 2026-12-04: Copy `tdbcPtrs`, `tsubIndices` and `isSubmatInit`
!     from a [[MatrixField_]] (easifem/classes#703).
!
! Examples
!
! - [test 1](|classes|MatrixField/examples/Initiate_test_1.F90)
!   from a scalar field
! - [test 2](|classes|MatrixField/examples/Initiate_test_2.F90)
!   from a vector field, and by copying
! - [test 3](|classes|MatrixField/examples/Initiate_test_3.F90)
!   twice, from different node fields
! - [test 5](|classes|MatrixField/examples/Initiate_test_5.F90)
!   by copying after the Dirichlet boundary condition
!
! See also: [[obj_Deallocate]], [[AbstractNodeField_]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate1( &
    obj, obj2, copyFull, copyStructure, usePointer)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field to initiate
    CLASS(AbstractField_), INTENT(INOUT) :: obj2
    !! node field or matrix field, it must be initiated
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: copyFull
    !! passed to AbstractFieldInitiate
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: copyStructure
    !! passed to AbstractFieldInitiate
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: usePointer
    !! passed to AbstractFieldInitiate
  END SUBROUTINE obj_Initiate1
END INTERFACE

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-11
! summary: Initiate a matrix field from a row and a column node field
!
! This routine makes the matrix `A` of `y = A x`.
! `y = rowObj` and `x = colObj` are node fields.
! `A` has `rowObj%SIZE()` rows and `colObj%SIZE()` columns.
! Its storage is `"UNSYM"`.
!
! The steps are:
!
! 1. Deallocate `obj` if it is initiated.
! 2. Copy the common data, for example the name and the engine, from
!    `colObj`.
! 3. Initiate the CSR matrix with the DOF of `rowObj` for the rows and
!    the DOF of `colObj` for the columns.
! 4. Set `isRectangle` to true if the number of rows and columns differ.
! 5. Take `local_n` and `global_n` from `rowObj`.
!    If they are zero, use the number of rows.
! 6. Point `rowFedof` and `rowGeoFedof` to the FEDOF of `rowObj`.
!    Point `colFedof` and `colGeoFedof` to the FEDOF of `colObj`.
! 7. Set the sparsity pattern from the two FEDOF on the same mesh.
!
! `rowObj` and `colObj` must be initiated.
! They must have the same engine and the same mesh.
! They must not be a [[BlockNodeField_]].
!
! Changes:
!   - 2026-12-04: Set `isRectangle`. Take `local_n` and `global_n` from
!     `rowObj` instead of `colObj`.
!
! Examples
!
! - [test 4](|classes|MatrixField/examples/Initiate_test_4.F90)
!
! See also: [[obj_Initiate1]], [[FEDOF_]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate2(obj, rowObj, colObj)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field A of y = A * x
    CLASS(AbstractNodeField_), INTENT(INOUT) :: rowObj
    !! node field y; gives the rows of `obj`
    CLASS(AbstractNodeField_), INTENT(INOUT) :: colObj
    !! node field x; gives the columns, and the name and engine, of `obj`
  END SUBROUTINE obj_Initiate2
END INTERFACE

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-16
! summary: Deallocate a matrix field
!
! This routine deallocates `mat`, `submat`, `pmat`, `dbcPtrs` and
! `subIndices`, and resets the other components to their default values.
!
! Examples
!
! - [test 1](|classes|MatrixField/examples/Deallocate_test_1.F90)
! - [test 2](|classes|MatrixField/examples/Deallocate_test_2.F90)
!
! See also: [[obj_Initiate1]]

INTERFACE MatrixFieldDeallocate
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
  END SUBROUTINE obj_Deallocate
END INTERFACE MatrixFieldDeallocate

!----------------------------------------------------------------------------
!                                             Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-16
! summary: Deallocate a vector of matrix field pointers
!
! This routine deallocates the matrix field of every pointer and then
! the vector `obj`.
!
! Examples
!
! - [test 2](|classes|MatrixField/examples/Deallocate_test_2.F90)
!
! See also: [[obj_MatrixFieldAllocate1]]

INTERFACE MatrixFieldDeallocate
  MODULE SUBROUTINE obj_Deallocate_ptr_vector(obj)
    TYPE(MatrixFieldPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! vector of matrix field pointers
  END SUBROUTINE obj_Deallocate_ptr_vector
END INTERFACE MatrixFieldDeallocate

!----------------------------------------------------------------------------
!                                MatrixFieldSafeAllocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-09-25
! summary: Safely allocate a vector of matrix field pointers
!
! This routine allocates `obj` with `newsize` entries if it is not
! allocated. If it has fewer than `newsize` entries, it grows to
! `newsize` entries. The old pointers are kept and the new ones are null.
! Otherwise it is left unchanged.
!
! The routine never changes the matrix fields of the pointers.
!
! Changes:
!   - 2026-12-20: Keep the pointers when `obj` grows. Before, the
!     routine deallocated their matrix fields (easifem/classes#1523).
!
! Examples
!
! - [test 1](|classes|MatrixField/examples/MatrixFieldAllocate_test_1.F90)
!
! See also: [[obj_Deallocate_ptr_vector]]

INTERFACE MatrixFieldAllocate
  MODULE SUBROUTINE obj_MatrixFieldAllocate1(obj, newsize)
    TYPE(MatrixFieldPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! vector of matrix field pointers
    INTEGER(I4B), INTENT(IN) :: newsize
    !! minimum size of `obj`
  END SUBROUTINE obj_MatrixFieldAllocate1
END INTERFACE MatrixFieldAllocate

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-16
! summary: Display the content of a matrix field
!
! This routine displays the content of [[AbstractMatrixField_]], the
! Dirichlet data (`dbcPtrs`, `subIndices`), the matrix `mat` and, if it is
! initiated, the submatrix `submat`.
!
! Examples
!
! - [test 1](|classes|MatrixField/examples/Display_test_1.F90)

INTERFACE MatrixFieldDisplay
  MODULE SUBROUTINE obj_Display(obj, msg, unitNo)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before the content
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit number, default is stdout
  END SUBROUTINE obj_Display
END INTERFACE MatrixFieldDisplay

!----------------------------------------------------------------------------
!                                                          Import@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-16
! summary: Import a matrix field from an HDF5 file
!
! This routine reads a matrix field written by [[obj_Export]] from the
! group `group` of an HDF5 file open in read mode. `obj` must not be
! initiated.
!
!- The data of [[AbstractField_]] (name, engine, `fieldType`, comm and
!  sizes) is read by AbstractFieldImport.
!- The row and column FEDOF pointers are set by
!  [[AbstractMatrixFieldSetFEDOF]]. An absent column argument takes the
!  row value (square matrix).
!- `matrixProp` and `isRectangle` are read from `group`.
!- The CSR matrix is read from `group/mat`.
!- If `group/IntR1/dbcPtrs` is present, the Dirichlet state is
!  restored. The structure of `submat` and `subIndices` comes from the
!  imported `mat`. The values of `submat` come from
!  `group/RealR1/submatA`. `ApplyDirichletBC()` and
!  `ApplyDirichletBCToRHS` then work as before the export.
!- The preconditioner is read from `group/pmat` if it is present.
!
! Changes:
!   - 2026-11-10: Read the header with `AbstractFieldImport`, the
!     layout written by [[obj_Export]]. Restore dof. Do not raise an
!     error when `group/pmat` is absent.
!   - 2026-11-11: The arguments are `rowFedof(s)`, `rowGeoFedof(s)`,
!     `colFedof(s)` and `colGeoFedof(s)` instead of `fedof(s)`,
!     `geofedof(s)` and `timefedof(s)`. The DOF of the matrix is read
!     with `group/mat`; an old `group/DofR0/dof` entry is ignored.
!   - 2026-12-05: Restore the Dirichlet state (easifem/classes#708).
!
! Examples
!
! - [test 1](|classes|MatrixField/examples/Export_test_1.F90)
! - [test 2](|classes|MatrixField/examples/Export_test_2.F90)
!   after the Dirichlet boundary condition
!
! See also: [[obj_Export]], [[obj_ImportPmat]]

INTERFACE
  MODULE SUBROUTINE obj_Import(obj, hdf5, group, rowFedof, rowFedofs, &
                               rowGeoFedof, rowGeoFedofs, colFedof, &
                               colFedofs, colGeoFedof, colGeoFedofs)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field, not initiated
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file open in read mode
    CHARACTER(*), INTENT(IN) :: group
    !! group of the matrix field in the HDF5 file
    CLASS(FEDOF_), OPTIONAL, TARGET, INTENT(IN) :: rowFedof
    !! FEDOF of the rows
    TYPE(FEDOFPointer_), OPTIONAL, INTENT(IN) :: rowFedofs(:)
    !! FEDOF of the rows, one for each physical variable
    CLASS(FEDOF_), OPTIONAL, TARGET, INTENT(IN) :: rowGeoFedof
    !! geometric FEDOF of the rows
    TYPE(FEDOFPointer_), OPTIONAL, INTENT(IN) :: rowGeoFedofs(:)
    !! geometric FEDOF of the rows, one for each physical variable
    CLASS(FEDOF_), OPTIONAL, TARGET, INTENT(IN) :: colFedof
    !! FEDOF of the columns, default is `rowFedof`
    TYPE(FEDOFPointer_), OPTIONAL, INTENT(IN) :: colFedofs(:)
    !! FEDOF of the columns, default is `rowFedofs`
    CLASS(FEDOF_), OPTIONAL, TARGET, INTENT(IN) :: colGeoFedof
    !! geometric FEDOF of the columns, default is `rowGeoFedof`
    TYPE(FEDOFPointer_), OPTIONAL, INTENT(IN) :: colGeoFedofs(:)
    !! geometric FEDOF of the columns, default is `rowGeoFedofs`
  END SUBROUTINE obj_Import
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Import@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-16
! summary: Import the preconditioner from an HDF5 file
!
! This routine reads the preconditioner `pmat` from the group `group`.
! The group is usually `<field group>/pmat`.
! It sets `isPmatInitiated` to true.
! It reads each component that exists in the group and skips the others.
! [[obj_Import]] calls it when `<field group>/pmat` is present.
!
! Changes:
!   - 2026-12-20: Remove the arguments `fedof`, `fedofs`, `timefedof` and
!     `timefedofs`, which were not used (easifem/classes#1525).
!
! Examples
!
! - [test 1](|classes|MatrixField/examples/ExportPmat_test_1.F90)
!   exports and imports `pmat`, then calls `ImportPmat` directly
!
! See also: [[obj_ExportPmat]], [[obj_Import]]

INTERFACE
  MODULE SUBROUTINE obj_ImportPmat(obj, hdf5, group)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file open in read mode
    CHARACTER(*), INTENT(IN) :: group
    !! group of the preconditioner in the HDF5 file
  END SUBROUTINE obj_ImportPmat
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Export@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-16
! summary: Export a matrix field to an HDF5 file
!
! This routine writes the matrix field to the group `group` of an HDF5
! file open in write mode.
!
!- AbstractFieldExport writes the data of [[AbstractField_]], for
!  example `group/StringR0/name`.
!- `group/isPmatInitiated`, `group/isRectangle` and `group/matrixProp`
!  are written next.
!- The names and components of the physical variables are written to
!  `group`. For a rectangle matrix, those of the rows are written to
!  `group/ivar` and those of the columns to `group/jvar`.
!- The CSR matrix is written to `group/mat`.
!- If the Dirichlet submatrix is initiated, the Dirichlet DOFs are
!  written to `group/IntR1/dbcPtrs`, and the values of `submat` to
!  `group/RealR1/submatA`.
!- The preconditioner is written to `group/pmat` if it is initiated.
!
! Changes:
!   - 2026-11-11: `group/DofR0/dof` is not written; the DOF of the
!     matrix is written with `group/mat`.
!   - 2026-12-05: Write the Dirichlet DOFs and the values of `submat`
!     (easifem/classes#708).
!   - 2026-12-20: Write the physical variables of the columns of a
!     rectangle matrix. Check `obj` and the file in debug mode
!     (easifem/classes#1524).
!
! Examples
!
! - [test 1](|classes|MatrixField/examples/Export_test_1.F90)
! - [test 2](|classes|MatrixField/examples/Export_test_2.F90)
!   after the Dirichlet boundary condition
!
! See also: [[obj_Import]], [[obj_ExportPmat]]

INTERFACE
  MODULE SUBROUTINE obj_Export(obj, hdf5, group)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file open in write mode
    CHARACTER(*), INTENT(IN) :: group
    !! group of the matrix field in the HDF5 file
  END SUBROUTINE obj_Export
END INTERFACE

!----------------------------------------------------------------------------
!                                                       ExportPmat@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-16
! summary: Export the preconditioner to an HDF5 file
!
! This routine writes the preconditioner `pmat` to `group/pmat`.
! It writes nothing if `isPmatInitiated` is false.
! The arrays of `pmat` are written only when they are allocated.
! [[obj_Export]] calls this routine.
!
! Examples
!
! - [test 1](|classes|MatrixField/examples/ExportPmat_test_1.F90)
!
! See also: [[obj_ImportPmat]], [[obj_Export]]

INTERFACE
  MODULE SUBROUTINE obj_ExportPmat(obj, hdf5, group)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file open in write mode
    CHARACTER(*), INTENT(IN) :: group
    !! group of the matrix field in the HDF5 file
  END SUBROUTINE obj_ExportPmat
END INTERFACE

!----------------------------------------------------------------------------
!                                                              SPY@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-16
! summary: Plot the sparsity pattern of the matrix
!
! This routine writes the sparsity pattern of `mat` to the file
! filename.ext by calling SPY of [[CSRMatrix_]].
!
! Examples
!
! - [test 1](|classes|MatrixField/examples/SPY_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SPY(obj, filename, ext)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    CHARACTER(*), INTENT(IN) :: filename
    !! file name without extension
    CHARACTER(*), INTENT(IN) :: ext
    !! file extension, it selects the file format
  END SUBROUTINE obj_SPY
END INTERFACE

!----------------------------------------------------------------------------
!                                            GetTotalPhysicalVars@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-07
! summary: Get the number of physical variables
!
! This function returns the number of physical variables.
!
! The physical variables of a matrix field are those of its rows, that
! is of the row DOF `mat%csr%idof`. For a rectangle matrix they belong
! to the row field.
!
! Changes:
!   - 2026-12-05: Implemented; the routine no longer raises a WIP error
!     (easifem/classes#710).
!
! Returns:
!   ans : INTEGER(I4B) - number of physical variables
!
! Examples
!
! - [test 1](|classes|MatrixField/examples/GetTotalPhysicalVars_test_1.F90)
!
! See also: [[obj_GetPhysicalNames]]

INTERFACE
  MODULE FUNCTION obj_GetTotalPhysicalVars(obj) RESULT(ans)
    CLASS(MatrixField_), INTENT(IN) :: obj
    !! matrix field
    INTEGER(I4B) :: ans
    !! number of physical variables
  END FUNCTION obj_GetTotalPhysicalVars
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetPhysicalNames@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-07
! summary: Get the names of the physical variables
!
! This routine returns the names of the physical variables in `ans`.
! Each name is one character.
!
! The physical variables of a matrix field are those of its rows, that
! is of the row DOF `mat%csr%idof`. For a rectangle matrix they belong
! to the row field.
!
! `ans` must have one entry per physical variable, see
! [[obj_GetTotalPhysicalVars]].
!
! Changes:
!   - 2026-12-05: Implemented; the routine no longer raises a WIP error
!     (easifem/classes#710).
!
! Examples
!
! - [test 1](|classes|MatrixField/examples/GetTotalPhysicalVars_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_GetPhysicalNames(obj, ans)
    CLASS(MatrixField_), INTENT(IN) :: obj
    !! matrix field
    CHARACTER(*), INTENT(INOUT) :: ans(:)
    !! names of the physical variables
  END SUBROUTINE obj_GetPhysicalNames
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetSpaceCompo@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-07
! summary: Get the space components of the physical variables
!
! This function returns the number of space components of each
! physical variable.
!
! The physical variables of a matrix field are those of its rows, that
! is of the row DOF `mat%csr%idof`. For a rectangle matrix they belong
! to the row field.
!
! Changes:
!   - 2026-12-05: Implemented; the routine no longer raises a WIP error
!     (easifem/classes#710).
!
! Returns:
!   ans : INTEGER(I4B)(tPhysicalVars) - number of space components
!
! Examples
!
! - [test 1](|classes|MatrixField/examples/GetTotalPhysicalVars_test_1.F90)
!
! See also: [[obj_GetTimeCompo]]

INTERFACE
  MODULE FUNCTION obj_GetSpaceCompo(obj, tPhysicalVars) RESULT(ans)
    CLASS(MatrixField_), INTENT(IN) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: tPhysicalVars
    !! number of physical variables, see GetTotalPhysicalVars
    INTEGER(I4B) :: ans(tPhysicalVars)
    !! number of space components of each physical variable
  END FUNCTION obj_GetSpaceCompo
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GetTimeCompo@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-07
! summary: Get the time components of the physical variables
!
! This function returns the number of time components of each
! physical variable.
!
! The physical variables of a matrix field are those of its rows, that
! is of the row DOF `mat%csr%idof`. For a rectangle matrix they belong
! to the row field.
!
! Changes:
!   - 2026-12-05: Implemented; the routine no longer raises a WIP error
!     (easifem/classes#710).
!
! Returns:
!   ans : INTEGER(I4B)(tPhysicalVars) - number of time components
!
! Examples
!
! - [test 1](|classes|MatrixField/examples/GetTotalPhysicalVars_test_1.F90)
!
! See also: [[obj_GetSpaceCompo]]

INTERFACE
  MODULE FUNCTION obj_GetTimeCompo(obj, tPhysicalVars) RESULT(ans)
    CLASS(MatrixField_), INTENT(IN) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: tPhysicalVars
    !! number of physical variables, see GetTotalPhysicalVars
    INTEGER(I4B) :: ans(tPhysicalVars)
    !! number of time components of each physical variable
  END FUNCTION obj_GetTimeCompo
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetStorageFMT@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-07
! summary: Get the storage format of the matrix field
!
! This function implements the deferred method of [[AbstractField_]].
! [[MatrixField_]] always uses `DOF_FMT`
! (`TypeFieldOpt%storageFormatDOF`).
!
! Returns:
!   ans : INTEGER(I4B) - storage format, `DOF_FMT`
!
! Examples
!
! - [test 1](|classes|MatrixField/examples/Initiate_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetStorageFMT(obj) RESULT(ans)
    CLASS(MatrixField_), INTENT(IN) :: obj
    !! matrix field
    INTEGER(I4B) :: ans
    !! storage format
  END FUNCTION obj_GetStorageFMT
END INTERFACE

!----------------------------------------------------------------------------
!                                               IsSubmatInitiated@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-06
! summary: True if the Dirichlet submatrix is initiated
!
! This function returns `isSubmatInit`. The submatrix is initiated by
! [[obj_ApplyDirichletBC1]] when `dbcPtrs` is given.
!
! Returns:
!   ans : LOGICAL(LGT) - true if `submat` is initiated
!
! Examples
!
! - [test 1](|classes|MatrixField/examples/ApplyDirichletBC_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_IsSubmatInitiated(obj) RESULT(ans)
    CLASS(MatrixField_), INTENT(IN) :: obj
    !! matrix field
    LOGICAL(LGT) :: ans
    !! true if `submat` is initiated
  END FUNCTION obj_IsSubmatInitiated
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Size@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-16
! summary: Size of the matrix
!
! This function returns a size of the matrix.
!
! - `dim = 1` gives the number of rows.
! - `dim = 2` gives the number of columns.
! - Without `dim` it gives the number of rows times the number of
!   columns.
!
! Returns:
!   ans : INTEGER(I4B) - size of the matrix
!
! Examples
!
! - [test 1](|classes|MatrixField/examples/Initiate_test_1.F90)
!
! See also: [[obj_Shape]]

INTERFACE
  MODULE FUNCTION obj_Size(obj, dim) RESULT(ans)
    CLASS(MatrixField_), INTENT(IN) :: obj
    !! matrix field
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: dim
    !! 1 for rows, 2 for columns; absent for the total size
    INTEGER(I4B) :: ans
    !! size of the matrix
  END FUNCTION obj_Size
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Shape@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-16
! summary: Shape of the matrix
!
! This function returns the number of rows and the number of columns of
! the matrix.
!
! Returns:
!   ans : INTEGER(I4B)(2) - [number of rows, number of columns]
!
! Examples
!
! - [test 1](|classes|MatrixField/examples/Initiate_test_1.F90)
!
! See also: [[obj_Size]]

INTERFACE
  MODULE FUNCTION obj_Shape(obj) RESULT(ans)
    CLASS(MatrixField_), INTENT(IN) :: obj
    !! matrix field
    INTEGER(I4B) :: ans(2)
    !! number of rows and columns
  END FUNCTION obj_Shape
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Matvec@MatVecMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-18
! summary: Matrix vector multiplication with Fortran arrays
!
! This routine computes y = scale * A x, or y = scale * A^T x when
! `isTranspose` is true. When `addContribution` is true the result is added
! to y: y = y + scale * A x. The vectors x and y are REAL(DFP) arrays;
! y must be allocated by the caller.
!
! Changes:
!   - 2026-12-05: The debug size check accepts `A^T x` for a rectangle
!     matrix (easifem/classes#705).
!
! Formula:
!   $$ y = \alpha y + s \, \mathrm{op}(A) x $$
!   where alpha is 1 when `addContribution` is true and 0 otherwise.
!
! Examples
!
! - [test 1](|classes|MatrixField/examples/Matvec_test_1.F90)
! - [test 2](|classes|MatrixField/examples/Matvec_test_2.F90)
!   with a rectangle matrix
!
! See also: [[obj_Matvec2]]

INTERFACE
  MODULE SUBROUTINE obj_Matvec1( &
    obj, x, y, isTranspose, addContribution, scale)
    CLASS(MatrixField_), INTENT(IN) :: obj
    !! matrix field A
    REAL(DFP), INTENT(IN) :: x(:)
    !! input vector, SIZE(x) = number of columns of op(A)
    REAL(DFP), INTENT(INOUT) :: y(:)
    !! output vector, SIZE(y) = number of rows of op(A)
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isTranspose
    !! if true, use the transpose of A; default .FALSE.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, y = y + scale * op(A) x; default .FALSE.
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale of op(A) x; default 1
  END SUBROUTINE obj_Matvec1
END INTERFACE

!----------------------------------------------------------------------------
!                                                     Matvec@MatVecMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-18
! summary: Matrix vector multiplication with node fields
!
! This routine computes y = scale * op(A) x, like [[obj_Matvec1]], but x
! and y are node fields, for example [[ScalarField_]] or
! [[VectorField_]]. Both fields must use the degrees of freedom of the
! matrix field.
!
! @note
! `x` and `y` must use the `NATIVE_SERIAL` engine. The routine reads
! their values directly, and LIS node fields do not give this access.
! For LIS node fields use [[MatrixFieldLis_]].
! @endnote
!
! Examples
!
! - [test 1](|classes|MatrixField/examples/Matvec_test_1.F90)
!
! See also: [[obj_Matvec1]]

INTERFACE
  MODULE SUBROUTINE obj_Matvec2( &
    obj, x, y, isTranspose, addContribution, scale)
    CLASS(MatrixField_), INTENT(IN) :: obj
    !! matrix field A
    CLASS(AbstractNodeField_), INTENT(IN) :: x
    !! input node field
    CLASS(AbstractNodeField_), INTENT(INOUT) :: y
    !! output node field
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isTranspose
    !! if true, use the transpose of A; default .FALSE.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, y = y + scale * op(A) x; default .FALSE.
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale of op(A) x; default 1
  END SUBROUTINE obj_Matvec2
END INTERFACE

!----------------------------------------------------------------------------
!                                                     LUSOLVE@MatVecMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-18
! summary: Solve (LU) sol = rhs with Fortran arrays
!
! This routine solves `(LU) sol = rhs` for `sol`.
! If `isTranspose` is true, it solves `(LU)^T sol = rhs` instead.
!
! The factors `L` and `U` are the incomplete LU preconditioner `pmat`.
! They are stored in the Modified Sparse Row format, see
! [[MatrixFieldPrecondition_]]. Call [[obj_SetPrecondition]] first.
!
! ILUTP and ILUDP permute the columns, so `A P` is close to `LU`. Then
! the routine solves `(L U P^T) sol = rhs`, or its transpose. The
! entries of `sol` and `rhs` are always in the order of the matrix, so
! the caller does not call [[obj_ReversePermutation]].
!
! The caller allocates `sol`. Its size must equal the size of `rhs` and
! the number of rows of the matrix.
!
! Changes:
!   - 2026-12-20: Check in debug mode that the preconditioner is set
!     (easifem/classes#1521).
!   - 2026-12-20: Apply the column permutation of ILUTP and ILUDP
!     (easifem/classes#713).
!
! @note
! This routine works only with the `NATIVE_SERIAL` engine.
! @endnote
!
! Examples
!
! - [test 1](|classes|MatrixField/examples/ILUSOLVE_test_1.F90)
!   uses factors written by hand
! - [test 2](|classes|MatrixField/examples/SetPrecondition_test_1.F90)
!   uses factors without a column permutation
! - [test 3](|classes|MatrixField/examples/SetPrecondition_test_2.F90)
!   uses factors with a column permutation
!
! See also: [[obj_ILUSOLVE2]], [[obj_SetPrecondition]]

INTERFACE
  MODULE SUBROUTINE obj_ILUSOLVE1(obj, sol, rhs, isTranspose)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field with the LU preconditioner
    REAL(DFP), INTENT(INOUT) :: sol(:)
    !! solution, SIZE(sol) = SIZE(rhs)
    REAL(DFP), INTENT(IN) :: rhs(:)
    !! right hand side
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isTranspose
    !! if true, solve (LU)^T sol = rhs; default .FALSE.
  END SUBROUTINE obj_ILUSOLVE1
END INTERFACE

!----------------------------------------------------------------------------
!                                                      LUSOLVE@MatVecMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-18
! summary: Solve (LU) sol = rhs with node fields
!
! This routine solves `(LU) sol = rhs` with node fields for `sol` and
! `rhs`. If `isTranspose` is true, it solves `(LU)^T sol = rhs`.
! It works like [[obj_ILUSOLVE1]].
!
! @note
! `obj`, `sol` and `rhs` must use the `NATIVE_SERIAL` engine. The
! routine reads their values directly, and LIS node fields do not give
! this access.
! @endnote
!
! Examples
!
! - [test 1](|classes|MatrixField/examples/ILUSOLVE_test_1.F90)
! - [test 2](|classes|MatrixField/examples/SetPrecondition_test_1.F90)
!
! See also: [[obj_ILUSOLVE1]], [[obj_SetPrecondition]]

INTERFACE
  MODULE SUBROUTINE obj_ILUSOLVE2(obj, sol, rhs, isTranspose)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field with the LU preconditioner
    CLASS(AbstractNodeField_), INTENT(INOUT) :: sol
    !! solution node field
    CLASS(AbstractNodeField_), INTENT(IN) :: rhs
    !! right hand side node field
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isTranspose
    !! if true, solve (LU)^T sol = rhs; default .FALSE.
  END SUBROUTINE obj_ILUSOLVE2
END INTERFACE

!----------------------------------------------------------------------------
!                                       SetPrecondition@PreconditionMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Build the incomplete LU preconditioner of the matrix
!
! This routine computes the incomplete factors `L` and `U` of the matrix
! and stores them in `pmat`. Then `ILUSOLVE` can use them.
!
! `name` selects the method. It is a code of `TypePrecondOpt`:
!
!- `ilut`: drops entries by size and by number per row (`lfil`,
!  `droptol`).
!- `ilutp`: like `ilut`, with column pivoting (`lfil`, `droptol`,
!  `permtol`, `mbloc`).
!- `ilud`: drops entries by size (`alpha`, `droptol`).
!- `iludp`: like `ilud`, with column pivoting (`alpha`, `droptol`,
!  `permtol`, `mbloc`).
!- `iluk`: keeps entries up to the fill level `lfil`.
!
! The text after each code names the options that it uses. The other
! options are stored but have no effect. The default values are those of
! [[LinSolverOpt_]].
!
! The matrix itself does not change. Call the routine again after a
! change of the matrix: it replaces the old factors.
!
! @note
! The matrix must be square and the engine must be `NATIVE_SERIAL`.
! The base library stops the program when a row of the matrix is zero.
! @endnote
!
! Examples
!
! - [test 1](|classes|MatrixField/examples/SetPrecondition_test_1.F90)
!   builds ILUT, ILUD and ILUK
! - [test 2](|classes|MatrixField/examples/SetPrecondition_test_2.F90)
!   builds ILUTP and ILUDP
!
! See also: [[obj_ILUSOLVE1]], [[obj_GetPrecondition]],
! [[MatrixFieldPrecondition_]]

INTERFACE
  MODULE SUBROUTINE obj_SetPrecondition(obj, name, lfil, droptol, permtol, &
                                        mbloc, alpha)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field, its values must be set
    INTEGER(I4B), INTENT(IN) :: name
    !! method, one of TypePrecondOpt%ilut, ilutp, ilud, iludp, iluk
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: lfil
    !! ILUT, ILUTP: largest number of entries kept in each row of L and
    !! of U; ILUK: fill level; default 5
    REAL(DFP), OPTIONAL, INTENT(IN) :: droptol
    !! drop tolerance; default 0.005
    REAL(DFP), OPTIONAL, INTENT(IN) :: permtol
    !! columns i and j are swapped when |a(i, j)| permtol > |a(i, i)|,
    !! 0 means never; default 0.1
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: mbloc
    !! columns are swapped only inside diagonal blocks of this size;
    !! default 10
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! share of the dropped entries that is added to the diagonal, from
    !! 0 to 1; default 1
  END SUBROUTINE obj_SetPrecondition
END INTERFACE

!----------------------------------------------------------------------------
!                                       GetPrecondition@PreconditionMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-18
! summary: Get the factors L and U in one matrix field
!
! This routine writes the factors of the incomplete LU preconditioner
! into `pmat`. The matrix of `pmat` is `L + U` without the unit diagonal
! of `L`:
!
!- the entries below the diagonal are those of `L`,
!- the diagonal and the entries above it are those of `U`.
!
! `pmat` is initiated from `obj`, so its old content is lost. It has the
! FEDOF of `obj`, but its own sparsity pattern. It has no
! preconditioner and no Dirichlet data.
!
! @note
! ILUTP and ILUDP permute the columns. Then `LU` is close to `A P`, and
! column `j` of the factors is column `IPERM(j)` of the matrix.
! @endnote
!
! @note
! `pmat` must be a [[MatrixField_]]. The preconditioner must be set
! first, see [[obj_SetPrecondition]].
! @endnote
!
! Changes:
!   - 2026-12-20: The routine works. Before, it only raised an error
!     (easifem/classes#713).
!
! Examples
!
! - [test 1](|classes|MatrixField/examples/GetPrecondition_test_1.F90)
!
! See also: [[obj_SetPrecondition]], [[obj_ReversePermutation]]

INTERFACE
  MODULE SUBROUTINE obj_GetPrecondition(obj, pmat)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field with the LU preconditioner
    CLASS(AbstractMatrixField_), INTENT(INOUT) :: pmat
    !! L + U, of type MatrixField_
  END SUBROUTINE obj_GetPrecondition
END INTERFACE

!----------------------------------------------------------------------------
!                                    ReversePermutation@PreconditionMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-20
! summary: Undo the column permutation of the preconditioner
!
! ILUTP and ILUDP permute the columns of the matrix: `A P` is close to
! `LU`. If `rhs` solves `(LU) rhs = b`, then `sol = P rhs` solves
! `A sol = b`. This routine computes `sol = P rhs`, that is,
! `sol(IPERM(j)) = rhs(j)`.
!
! Without a permutation, it copies `rhs` into `sol`. `rhs` does not
! change. `sol` and `rhs` must be different fields.
!
! @note
! `ILUSOLVE` already undoes the permutation. Use this routine only when
! you solve with the factors yourself, for example with those of
! [[obj_GetPrecondition]].
! @endnote
!
! Changes:
!   - 2026-12-20: The routine works. Before, it only raised an error
!     (easifem/classes#713).
!
! Examples
!
! - [test 1](|classes|MatrixField/examples/GetPrecondition_test_1.F90)
!
! See also: [[obj_SetPrecondition]], [[obj_ILUSOLVE2]]

INTERFACE
  MODULE SUBROUTINE obj_ReversePermutation(obj, rhs, sol)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field with the preconditioner
    CLASS(AbstractNodeField_), TARGET, INTENT(INOUT) :: rhs
    !! node field in the order of the factors
    CLASS(AbstractNodeField_), TARGET, INTENT(INOUT) :: sol
    !! node field in the order of the matrix
  END SUBROUTINE obj_ReversePermutation
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetDiagonal@DiagonalMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Get the diagonal of the matrix
!
! This routine returns the diagonal entries of `mat` in diag. The array
! diag is reallocated to the number of rows.
!
! Examples
!
! - [test 1](|classes|MatrixField/examples/GetDiagonal_test_1.F90)
!
! See also: [[obj_DiagonalScaling]]

INTERFACE
  MODULE SUBROUTINE obj_GetDiagonal(obj, diag)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: diag(:)
    !! diagonal entries, SIZE(diag) = number of rows
  END SUBROUTINE obj_GetDiagonal
END INTERFACE

!----------------------------------------------------------------------------
!                                       DiagonalScaling@DiagonalScalingMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Scale the matrix by a diagonal
!
! This routine scales `mat` by a diagonal d from the left, from the right,
! or from both sides. If diag is absent, d is the diagonal of `mat`. The
! operator is applied to d before scaling: "SQRT" uses SQRT(|d|) and
! "NONE" uses d.
!
! Formula:
!   $$ A_{ij} \leftarrow A_{ij} / d_i $$ (LEFT),
!   $$ A_{ij} \leftarrow A_{ij} / d_j $$ (RIGHT),
!   $$ A_{ij} \leftarrow A_{ij} / (d_i d_j) $$ (BOTH)
!
! Examples
!
! - [test 1](|classes|MatrixField/examples/GetDiagonal_test_1.F90)
!
! See also: [[obj_GetDiagonal]]

INTERFACE
  MODULE SUBROUTINE obj_DiagonalScaling(obj, side, diag, OPERATOR)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    CHARACTER(*), INTENT(IN) :: side
    !! "LEFT", "RIGHT" or "BOTH"
    REAL(DFP), OPTIONAL, INTENT(IN) :: diag(:)
    !! diagonal d, SIZE(diag) = number of rows; default is the
    !! diagonal of `mat`
    CHARACTER(*), OPTIONAL, INTENT(IN) :: OPERATOR
    !! "SQRT" or "NONE"; default "SQRT"
  END SUBROUTINE obj_DiagonalScaling
END INTERFACE

!----------------------------------------------------------------------------
!                                  SymSchurLargestEigenVal@SpectralMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-01-30
! summary: Largest eigenvalues of a symmetric Schur complement
!
! This function returns the `nev` largest eigenvalues of a symmetric
! Schur complement. The complement is built from `obj` and `B`.
! It uses the Lanczos method of ARPACK.
!
! Formula:
!   $$ S = B^{T} A^{-1} B $$
!   where A is `obj`.
!
! `B` must be a [[MatrixField_]].
!
! @warning
! Factor `obj%mat` before the call. The routine solves with the stored
! SuperLU factors of `obj%mat` and does not compute them. To compute
! them, call `LinSolve` of `CSRMatrix_Method` with `A=obj%mat` and
! `isFactored=.FALSE.`, see the example.
! @endwarning
!
! Returns:
!   ans : REAL(DFP)(nev) - largest eigenvalues
!
! Examples
!
! - [test 1](|classes|MatrixField/examples/SymSchurLargestEigenVal_test_1.F90)
!
! See also: [[obj_SymLargestEigenVal]]

INTERFACE
  MODULE FUNCTION obj_SymSchurLargestEigenVal( &
    obj, B, nev, which, NCV, maxIter, tol) RESULT(ans)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! symmetric matrix field
    CLASS(AbstractMatrixField_), INTENT(INOUT) :: B
    !! B matrix, a `MatrixField_`, possibly rectangle
    INTEGER(I4B), INTENT(IN) :: nev
    !! number of eigenvalues requested
    CHARACTER(*), OPTIONAL, INTENT(IN) :: which
    !! "LM" for the largest absolute value, "LA" for the
    !! largest algebraic value; default "LA"
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: NCV
    !! number of Lanczos vectors, 1 < `NCV` < n;
    !! default MIN(n, MAX(2*nev+1, 20))
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: maxIter
    !! maximum number of iterations; default n*10
    REAL(DFP), OPTIONAL, INTENT(IN) :: tol
    !! tolerance; default 0
    REAL(DFP) :: ans(nev)
    !! largest eigenvalues
  END FUNCTION obj_SymSchurLargestEigenVal
END INTERFACE

!----------------------------------------------------------------------------
!                                       SymLargestEigenVal@SpectralMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-01-30
! summary: Largest eigenvalues of a symmetric matrix
!
! This function returns the nev largest eigenvalues of the symmetric
! matrix `mat`. It calls SymLargestEigenVal of [[CSRMatrix_]], which uses
! the Lanczos method (ARPACK).
!
! Returns:
!   ans : REAL(DFP)(nev) - largest eigenvalues
!
! Examples
!
! - [test 1](|classes|MatrixField/examples/SymLargestEigenVal_test_1.F90)
!
! See also: [[obj_SymSchurLargestEigenVal]]

INTERFACE
  MODULE FUNCTION obj_SymLargestEigenVal( &
    obj, nev, which, NCV, maxIter, tol) RESULT(ans)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! symmetric matrix field
    INTEGER(I4B), INTENT(IN) :: nev
    !! number of eigenvalues requested
    CHARACTER(*), OPTIONAL, INTENT(IN) :: which
    !! "LM" for the largest absolute value, "LA" for the
    !! largest algebraic value; default "LA"
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: NCV
    !! number of Lanczos vectors, 1 < `NCV` < n;
    !! default MIN(n, MAX(2*nev+1, 20))
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: maxIter
    !! maximum number of iterations; default n*10
    REAL(DFP), OPTIONAL, INTENT(IN) :: tol
    !! tolerance; default 0
    REAL(DFP) :: ans(nev)
    !! largest eigenvalues
  END FUNCTION obj_SymLargestEigenVal
END INTERFACE

!----------------------------------------------------------------------------
!                                                 ApplyDirichletBC@DBCMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-14
! summary: Apply the Dirichlet boundary condition to the matrix
!
! If `dbcPtrs` is present, the routine does three steps:
!
! 1. It stores `dbcPtrs` in `obj`.
! 2. It copies the columns `dbcPtrs` of `mat` into `submat`.
! 3. It sets the rows and columns `dbcPtrs` of `mat` to zero, and their
!    diagonal entries to one.
!
! If `dbcPtrs` is absent, the routine uses the stored `dbcPtrs`. It
! copies the columns into `submat` again and repeats step 3. Use this
! after you assemble `mat` again.
!
! `dbcPtrs` are row (column) numbers of `mat`, that is degree of freedom
! indices in `DOF_FMT`.
!
! @note
! Use this routine only for a square matrix. The rows and columns of a
! rectangle matrix belong to different fields. In debug mode the
! routine raises an error for a rectangle matrix.
! @endnote
!
! Changes:
!   - 2026-12-05: Raise an error in debug mode for a rectangle matrix
!     (easifem/classes#706).
!
! Examples
!
! - [test 1](|classes|MatrixField/examples/ApplyDirichletBC_test_1.F90)
!
! See also: [[obj_ApplyDirichletBCToRHS]], [[obj_IsSubmatInitiated]]

INTERFACE
  MODULE SUBROUTINE obj_ApplyDirichletBC1(obj, dbcPtrs)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: dbcPtrs(:)
    !! Dirichlet degrees of freedom (columns of `mat`);
    !! default the stored `dbcPtrs`
  END SUBROUTINE obj_ApplyDirichletBC1
END INTERFACE

!----------------------------------------------------------------------------
!                                            ApplyDirichletBCtoRHS@DBCMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-14
! summary: Apply the Dirichlet boundary condition to a rhs
!
! This routine computes y = scale * S x, or y = y + scale * S x when
! `addContribution` is true. S is `submat`, the Dirichlet columns of `mat`
! stored by [[obj_ApplyDirichletBC1]]. With x the field of prescribed
! values and scale = -1, this is the rhs correction -A(:, dbc) `u_dbc`.
!
! @note
! Use this routine only for a square matrix, see
! [[obj_ApplyDirichletBC1]].
! @endnote
!
! @note
! `x` and `y` must use the `NATIVE_SERIAL` engine. The routine reads
! their values directly, and LIS node fields do not give this access.
! For LIS node fields use [[MatrixFieldLis_]].
! @endnote
!
! Changes:
!   - 2026-12-20: Check in debug mode that `submat` is initiated and that
!     the matrix is square (easifem/classes#1526).
!
! Examples
!
! - [test 1](|classes|MatrixField/examples/ApplyDirichletBC_test_1.F90)
!
! See also: [[obj_ApplyDirichletBC1]]

INTERFACE
  MODULE SUBROUTINE obj_ApplyDirichletBCToRHS( &
    obj, x, y, isTranspose, scale, addContribution)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field with the Dirichlet submatrix
    CLASS(AbstractNodeField_), INTENT(IN) :: x
    !! node field of prescribed values
    CLASS(AbstractNodeField_), INTENT(INOUT) :: y
    !! rhs node field
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isTranspose
    !! if true, use the transpose of `submat`; default .FALSE.
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale of S x; default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, y = y + scale * S x; default .FALSE.
  END SUBROUTINE obj_ApplyDirichletBCToRHS
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-25
! summary: Set an element matrix
!
! This routine sets the block `obj(globalNode, globalNode)` to `VALUE`.
! If `addContribution` is true, it adds `scale * VALUE` instead. Use it
! to assemble element matrices.
!
! `VALUE` is an element matrix with `tdof * SIZE(globalNode)` rows and
! columns. Here `tdof` is the number of degrees of freedom per node.
! `storageFMT` is the storage format of `VALUE`, `DOF_FMT` or
! `NODES_FMT`. The routine converts `VALUE` to the storage format of
! `obj`. This routine is not for a rectangle matrix.
!
! @note
! `islocal` must be `.TRUE.`. The node numbers are local node numbers.
! Global node numbers are not supported. In debug mode the routine
! raises an error for `islocal = .FALSE.`.
! @endnote
!
! Changes:
!   - 2026-12-05: Document that `islocal` must be true
!     (easifem/classes#707).
!
! Examples
!
! - [test 2](|classes|MatrixField/examples/Set_test_2.F90)
!
! See also: [[obj_Get1]], [[obj_Set2]]

INTERFACE
  MODULE SUBROUTINE obj_Set1( &
    obj, globalNode, islocal, VALUE, storageFMT, scale, addContribution)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! local node numbers of the element
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true: `globalNode` are local node numbers;
    !! global node numbers are not supported
    REAL(DFP), INTENT(IN) :: VALUE(:, :)
    !! element matrix, tdof * `SIZE(globalNode)` square
    INTEGER(I4B), INTENT(IN) :: storageFMT
    !! storage format of `VALUE`, `DOF_FMT` or `NODES_FMT`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale of `VALUE`, used only when `addContribution` is true
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add scale * `VALUE`; default .FALSE.
  END SUBROUTINE obj_Set1
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-25
! summary: Set all entries, or a block of nodes, to a scalar
!
! If `globalNode` is absent, this routine sets all nonzero entries of `mat`
! to `VALUE`: `obj` = `VALUE`. If `globalNode` is present, it sets only the
! block `obj(globalNode, globalNode)`. When `addContribution` is true the
! routine adds scale * `VALUE` instead. A block of nodes cannot be used
! for a rectangle matrix.
!
! Examples
!
! - [test 1](|classes|MatrixField/examples/Set_test_1.F90)
!
! See also: [[obj_Set3]], [[obj_Set1]]

INTERFACE
  MODULE SUBROUTINE obj_Set2( &
    obj, VALUE, globalNode, islocal, scale, addContribution)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar value
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: globalNode(:)
    !! local node numbers; default all nodes
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: islocal
    !! if present, must be true: `globalNode` are local node numbers;
    !! global node numbers are not supported
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale of `VALUE`, used only when `addContribution` is true
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add scale * `VALUE`; default .FALSE.
  END SUBROUTINE obj_Set2
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-25
! summary: Set a single entry by node and dof
!
! This routine sets the entry in the row of (`iNodeNum`, `idof`) and the
! column of (`jNodeNum`, `jdof`) to `VALUE`, or adds scale * `VALUE` when
! `addContribution` is true. The entry must be in the sparsity pattern.
!
! Examples
!
! - [test 1](|classes|MatrixField/examples/Set_test_1.F90)
!
! See also: [[obj_Get2]], [[obj_Set2]]

INTERFACE
  MODULE SUBROUTINE obj_Set3( &
    obj, iNodeNum, jNodeNum, islocal, idof, jdof, VALUE, scale, &
    addContribution)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: iNodeNum
    !! local node number of the row
    INTEGER(I4B), INTENT(IN) :: jNodeNum
    !! local node number of the column
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true: the node numbers are local;
    !! global node numbers are not supported
    INTEGER(I4B), INTENT(IN) :: idof
    !! degree of freedom of the row
    INTEGER(I4B), INTENT(IN) :: jdof
    !! degree of freedom of the column
    REAL(DFP), INTENT(IN) :: VALUE
    !! value of the entry
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale of `VALUE`, used only when `addContribution` is true
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add scale * `VALUE`; default .FALSE.
  END SUBROUTINE obj_Set3
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-25
! summary: Set the block of two physical variables
!
! This routine sets a block of the matrix to `VALUE`.
! The rows of the block are physical variable `ivar` at nodes `iNodeNum`.
! The columns are physical variable `jvar` at nodes `jNodeNum`.
!
! `VALUE` is in `DOF_FMT`. Its rows run over the nodes of the first
! degree of freedom. Then they run over the nodes of the second one,
! and so on.
! For `iNodeNum = [1, 5]` and two components, the row order is
! (1, c1), (5, c1), (1, c2), (5, c2).
!
! Examples
!
! - [test 3](|classes|MatrixField/examples/Set_test_3.F90)
!
! See also: [[obj_Get3]], [[obj_Set5]]

INTERFACE
  MODULE SUBROUTINE obj_Set4( &
    obj, iNodeNum, jNodeNum, islocal, ivar, jvar, VALUE, scale, &
    addContribution)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: iNodeNum(:)
    !! local node numbers of the rows
    INTEGER(I4B), INTENT(IN) :: jNodeNum(:)
    !! local node numbers of the columns
    LOGICAL(LGT), INTENT(in) :: islocal
    !! must be true: the node numbers are local;
    !! global node numbers are not supported
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the columns
    REAL(DFP), INTENT(IN) :: VALUE(:, :)
    !! block in `DOF_FMT`, (idofs * `SIZE(iNodeNum)`) by
    !! (jdofs * `SIZE(jNodeNum)`)
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale of `VALUE`, used only when `addContribution` is true
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add scale * `VALUE`; default .FALSE.
  END SUBROUTINE obj_Set4
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-25
! summary: Set the block of two degrees of freedom
!
! This routine sets a block of the matrix to `VALUE`.
! The rows of the block are degree of freedom `idof` of physical
! variable `ivar` at nodes `iNodeNum`. The columns are degree of
! freedom `jdof` of physical variable `jvar` at nodes `jNodeNum`.
!
! Examples
!
! - [test 3](|classes|MatrixField/examples/Set_test_3.F90)
!
! See also: [[obj_Get4]], [[obj_Set4]]

INTERFACE
  MODULE SUBROUTINE obj_Set5( &
    obj, iNodeNum, jNodeNum, islocal, ivar, jvar, idof, jdof, VALUE, &
    scale, addContribution)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: iNodeNum(:)
    !! local node numbers of the rows
    INTEGER(I4B), INTENT(IN) :: jNodeNum(:)
    !! local node numbers of the columns
    LOGICAL(LGT), INTENT(in) :: islocal
    !! must be true: the node numbers are local;
    !! global node numbers are not supported
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the columns
    INTEGER(I4B), INTENT(IN) :: idof
    !! degree of freedom of `ivar` for the rows, see
    !! `GetIDOF(ispacecompo, itimecompo, tspacecompo)`
    INTEGER(I4B), INTENT(IN) :: jdof
    !! degree of freedom of `jvar` for the columns, see
    !! `GetIDOF(jspacecompo, jtimecompo, tspacecompo)`
    REAL(DFP), INTENT(IN) :: VALUE(:, :)
    !! block, `SIZE(iNodeNum)` by `SIZE(jNodeNum)`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale of `VALUE`, used only when `addContribution` is true
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add scale * `VALUE`; default .FALSE.
  END SUBROUTINE obj_Set5
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-25
! summary: Set a single entry by physical variable and dof
!
! This routine is [[obj_Set3]] with the degrees of freedom `idof` and
! `jdof` counted inside the physical variables `ivar` and `jvar`.
!
! Examples
!
! - [test 3](|classes|MatrixField/examples/Set_test_3.F90)
!
! See also: [[obj_Get5]], [[obj_Set3]]

INTERFACE
  MODULE SUBROUTINE obj_Set6( &
    obj, iNodeNum, jNodeNum, islocal, ivar, jvar, idof, jdof, VALUE, scale, &
    addContribution)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: iNodeNum
    !! local node number of the row
    INTEGER(I4B), INTENT(IN) :: jNodeNum
    !! local node number of the column
    LOGICAL(LGT), INTENT(in) :: islocal
    !! must be true: the node numbers are local;
    !! global node numbers are not supported
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the row
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the column
    INTEGER(I4B), INTENT(IN) :: idof
    !! degree of freedom of `ivar` for the row, see
    !! `GetIDOF(ispacecompo, itimecompo, tspacecompo)`
    INTEGER(I4B), INTENT(IN) :: jdof
    !! degree of freedom of `jvar` for the column, see
    !! `GetIDOF(jspacecompo, jtimecompo, tspacecompo)`
    REAL(DFP), INTENT(IN) :: VALUE
    !! value of the entry
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale of `VALUE`, used only when `addContribution` is true
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add scale * `VALUE`; default .FALSE.
  END SUBROUTINE obj_Set6
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-25
! summary: Set a single entry by space and time components
!
! This routine is [[obj_Set6]] with the degrees of freedom given by
! their space and time components.
!
! Examples
!
! - [test 3](|classes|MatrixField/examples/Set_test_3.F90)
!
! See also: [[obj_Get6]], [[obj_Set6]]

INTERFACE
  MODULE SUBROUTINE obj_Set7( &
    obj, iNodeNum, jNodeNum, islocal, ivar, jvar, ispacecompo, itimecompo, &
    jspacecompo, jtimecompo, VALUE, scale, addContribution)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: iNodeNum
    !! local node number of the row
    INTEGER(I4B), INTENT(IN) :: jNodeNum
    !! local node number of the column
    LOGICAL(LGT), INTENT(in) :: islocal
    !! must be true: the node numbers are local;
    !! global node numbers are not supported
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the row
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the column
    INTEGER(I4B), INTENT(IN) :: ispacecompo
    !! space component of the row
    INTEGER(I4B), INTENT(IN) :: itimecompo
    !! time component of the row
    INTEGER(I4B), INTENT(IN) :: jspacecompo
    !! space component of the column
    INTEGER(I4B), INTENT(IN) :: jtimecompo
    !! time component of the column
    REAL(DFP), INTENT(IN) :: VALUE
    !! value of the entry
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale of `VALUE`, used only when `addContribution` is true
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add scale * `VALUE`; default .FALSE.
  END SUBROUTINE obj_Set7
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-25
! summary: Set a block of nodes and components to a scalar
!
! This routine sets a block of the matrix to the scalar `VALUE`.
! The rows of the block are given by `iNodeNum`, `ispacecompo` and
! `itimecompo`. The columns are given by `jNodeNum`, `jspacecompo` and
! `jtimecompo`. If `addContribution` is true, the routine adds
! `scale * VALUE` instead.
!
! Examples
!
! - [test 3](|classes|MatrixField/examples/Set_test_3.F90)
!
! See also: [[obj_Get7]], [[obj_Set9]], [[obj_Set10]]

INTERFACE
  MODULE SUBROUTINE obj_Set8( &
    obj, iNodeNum, jNodeNum, islocal, ivar, jvar, ispacecompo, itimecompo, &
    jspacecompo, jtimecompo, VALUE, scale, addContribution)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: iNodeNum(:)
    !! local node numbers of the rows
    INTEGER(I4B), INTENT(IN) :: jNodeNum(:)
    !! local node numbers of the columns
    LOGICAL(LGT), INTENT(in) :: islocal
    !! must be true: the node numbers are local;
    !! global node numbers are not supported
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the columns
    INTEGER(I4B), INTENT(IN) :: ispacecompo
    !! space component of the rows
    INTEGER(I4B), INTENT(IN) :: itimecompo
    !! time component of the rows
    INTEGER(I4B), INTENT(IN) :: jspacecompo
    !! space component of the columns
    INTEGER(I4B), INTENT(IN) :: jtimecompo
    !! time component of the columns
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar value
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale of `VALUE`, used only when `addContribution` is true
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add scale * `VALUE`; default .FALSE.
  END SUBROUTINE obj_Set8
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-25
! summary: Set a block of nodes and time components to a scalar
!
! This routine is [[obj_Set8]] with several time components for the
! rows (`itimecompo`) and the columns (`jtimecompo`).
!
! Examples
!
! - [test 3](|classes|MatrixField/examples/Set_test_3.F90)
!
! See also: [[obj_Set8]]

INTERFACE
  MODULE SUBROUTINE obj_Set9( &
    obj, iNodeNum, jNodeNum, islocal, ivar, jvar, ispacecompo, itimecompo, &
    jspacecompo, jtimecompo, VALUE, scale, addContribution)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: iNodeNum(:)
    !! local node numbers of the rows
    INTEGER(I4B), INTENT(IN) :: jNodeNum(:)
    !! local node numbers of the columns
    LOGICAL(LGT), INTENT(in) :: islocal
    !! must be true: the node numbers are local;
    !! global node numbers are not supported
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the columns
    INTEGER(I4B), INTENT(IN) :: ispacecompo
    !! space component of the rows
    INTEGER(I4B), INTENT(IN) :: itimecompo(:)
    !! time components of the rows
    INTEGER(I4B), INTENT(IN) :: jspacecompo
    !! space component of the columns
    INTEGER(I4B), INTENT(IN) :: jtimecompo(:)
    !! time components of the columns
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar value
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale of `VALUE`, used only when `addContribution` is true
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add scale * `VALUE`; default .FALSE.
  END SUBROUTINE obj_Set9
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-25
! summary: Set a block of nodes and space components to a scalar
!
! This routine is [[obj_Set8]] with several space components for the
! rows (`ispacecompo`) and the columns (`jspacecompo`).
!
! Examples
!
! - [test 3](|classes|MatrixField/examples/Set_test_3.F90)
!
! See also: [[obj_Set8]]

INTERFACE
  MODULE SUBROUTINE obj_Set10( &
    obj, iNodeNum, jNodeNum, islocal, ivar, jvar, ispacecompo, itimecompo, &
    jspacecompo, jtimecompo, VALUE, scale, addContribution)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: iNodeNum(:)
    !! local node numbers of the rows
    INTEGER(I4B), INTENT(IN) :: jNodeNum(:)
    !! local node numbers of the columns
    LOGICAL(LGT), INTENT(in) :: islocal
    !! must be true: the node numbers are local;
    !! global node numbers are not supported
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the columns
    INTEGER(I4B), INTENT(IN) :: ispacecompo(:)
    !! space components of the rows
    INTEGER(I4B), INTENT(IN) :: itimecompo
    !! time component of the rows
    INTEGER(I4B), INTENT(IN) :: jspacecompo(:)
    !! space components of the columns
    INTEGER(I4B), INTENT(IN) :: jtimecompo
    !! time component of the columns
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar value
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale of `VALUE`, used only when `addContribution` is true
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add scale * `VALUE`; default .FALSE.
  END SUBROUTINE obj_Set10
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-16
! summary: Set or add another matrix field
!
! This routine sets `obj%mat` = scale * `VALUE%mat`, or `obj%mat` = `obj%mat`
! + scale * `VALUE%mat` when `addContribution` is true. `VALUE` must be a
! [[MatrixField_]] with the same sparsity as `obj`.
!
! Changes:
!   - 2026-11-09: scale is applied in set mode too; default scale is 1.
!
! Examples
!
! - [test 4](|classes|MatrixField/examples/Set_test_4.F90)
!
! See also: [[obj_Set2]]

INTERFACE
  MODULE SUBROUTINE obj_Set11(obj, VALUE, scale, addContribution)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    CLASS(AbstractMatrixField_), INTENT(INOUT) :: VALUE
    !! `MatrixField_` with the same sparsity as `obj`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale of `VALUE`; default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, `obj` = `obj` + scale * `VALUE`; default .FALSE.
  END SUBROUTINE obj_Set11
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-16
! summary: Set a space matrix into a time block of obj
!
! `obj` is a space-time matrix. `VALUE` is a space matrix with the same
! space components.
!
! This routine sets the block (`itimecompo`, `jtimecompo`) of `obj` to
! `scale * VALUE`. If `addContribution` is true, it adds
! `scale * VALUE` to the block instead.
!
! Both matrices must use `DOF_FMT`. `obj` must not be a rectangle matrix.
!
! Examples
!
! - [test 1](|classes|MatrixField/examples/SetToSTMatrix_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetToSTMatrix( &
    obj, VALUE, itimecompo, jtimecompo, scale, addContribution)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! space-time matrix field
    CLASS(MatrixField_), INTENT(INOUT) :: VALUE
    !! space matrix field
    INTEGER(I4B), INTENT(IN) :: itimecompo
    !! time component of the rows of the block in `obj`
    INTEGER(I4B), INTENT(IN) :: jtimecompo
    !! time component of the columns of the block in `obj`
    REAL(DFP), INTENT(IN) :: scale
    !! scale of `VALUE`
    LOGICAL(LGT), INTENT(IN) :: addContribution
    !! if true, add scale * `VALUE` to the block
  END SUBROUTINE obj_SetToSTMatrix
END INTERFACE

!----------------------------------------------------------------------------
!                                                          SetRow@SetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Set a row given by node and dof
!
! This routine sets the row of (`globalNode`, `idof`). Give exactly one of
! the following values.
!
!- `scalarVal` sets every nonzero entry of the row to `scalarVal`.
!- `vecVal` is a dense row of length equal to the number of columns. Only
!  the entries in the sparsity pattern are written.
!- `nodeFieldVal` is a node field, used like `vecVal`.
!
! @note
! `islocal` must be `.TRUE.`. The node numbers are local node numbers.
! Global node numbers are not supported. In debug mode the routine
! raises an error for `islocal = .FALSE.`.
! @endnote
!
! Changes:
!   - 2026-12-05: Document that `islocal` must be true
!     (easifem/classes#707).
!
! Examples
!
! - [test 1](|classes|MatrixField/examples/SetRow_test_1.F90)
! - [test 3](|classes|MatrixField/examples/SetRow_test_3.F90)
!   with a LIS node field
!
! See also: [[obj_GetRow1]], [[obj_SetColumn1]]

INTERFACE
  MODULE SUBROUTINE obj_SetRow1( &
    obj, globalNode, islocal, idof, scalarVal, vecVal, nodeFieldVal)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! local node number of the row
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true: `globalNode` is a local node number;
    !! global node numbers are not supported
    INTEGER(I4B), INTENT(IN) :: idof
    !! degree of freedom of the row
    REAL(DFP), OPTIONAL, INTENT(IN) :: scalarVal
    !! scalar value for all nonzero entries of the row
    REAL(DFP), OPTIONAL, INTENT(IN) :: vecVal(:)
    !! dense row, `SIZE(vecVal)` = number of columns
    CLASS(AbstractNodeField_), OPTIONAL, INTENT(INOUT) :: nodeFieldVal
    !! node field with the values of the row
  END SUBROUTINE obj_SetRow1
END INTERFACE

!----------------------------------------------------------------------------
!                                                          SetRow@SetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Set a row given by node, physical variable and dof
!
! This routine is [[obj_SetRow1]] with `idof` counted inside the physical
! variable `ivar`.
!
! Examples
!
! - [test 2](|classes|MatrixField/examples/SetRow_test_2.F90)
!
! See also: [[obj_SetRow1]], [[obj_GetRow2]]

INTERFACE
  MODULE SUBROUTINE obj_SetRow2( &
    obj, globalNode, islocal, ivar, idof, scalarVal, vecVal, nodeFieldVal)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! local node number of the row
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true: `globalNode` is a local node number;
    !! global node numbers are not supported
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the row
    INTEGER(I4B), INTENT(IN) :: idof
    !! degree of freedom of `ivar`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scalarVal
    !! scalar value for all nonzero entries of the row
    REAL(DFP), OPTIONAL, INTENT(IN) :: vecVal(:)
    !! dense row, `SIZE(vecVal)` = number of columns
    CLASS(AbstractNodeField_), OPTIONAL, INTENT(INOUT) :: nodeFieldVal
    !! node field with the values of the row
  END SUBROUTINE obj_SetRow2
END INTERFACE

!----------------------------------------------------------------------------
!                                                          SetRow@SetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Set a row given by node and components
!
! This routine is [[obj_SetRow1]] with the degree of freedom given by
! the physical variable `ivar` and its space and time components.
!
! Examples
!
! - [test 2](|classes|MatrixField/examples/SetRow_test_2.F90)
!
! See also: [[obj_SetRow1]], [[obj_GetRow3]]

INTERFACE
  MODULE SUBROUTINE obj_SetRow3( &
    obj, globalNode, islocal, ivar, spacecompo, timecompo, scalarVal, &
    vecVal, nodeFieldVal)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! local node number of the row
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true: `globalNode` is a local node number;
    !! global node numbers are not supported
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the row
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component of the row
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component of the row
    REAL(DFP), OPTIONAL, INTENT(IN) :: scalarVal
    !! scalar value for all nonzero entries of the row
    REAL(DFP), OPTIONAL, INTENT(IN) :: vecVal(:)
    !! dense row, `SIZE(vecVal)` = number of columns
    CLASS(AbstractNodeField_), OPTIONAL, INTENT(INOUT) :: nodeFieldVal
    !! node field with the values of the row
  END SUBROUTINE obj_SetRow3
END INTERFACE

!----------------------------------------------------------------------------
!                                                          SetRow@SetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Set rows of a node for several time components
!
! This routine sets several rows of the physical variable `ivar`.
! The rows belong to node `globalNode`,
! space component `spaceCompo`, and
! each time component in `timeCompo(:)`.
! Every selected row gets the same value.
!
! Examples
!
! - [test 2](|classes|MatrixField/examples/SetRow_test_2.F90)
!
! See also: [[obj_SetRow3]], [[obj_GetRow4]]

INTERFACE
  MODULE SUBROUTINE obj_SetRow4( &
    obj, globalNode, islocal, ivar, spacecompo, timecompo, scalarVal, &
    vecVal, nodeFieldVal)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! local node number of the rows
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true: `globalNode` is a local node number;
    !! global node numbers are not supported
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the rows
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component of the rows
    INTEGER(I4B), INTENT(IN) :: timecompo(:)
    !! time components of the rows
    REAL(DFP), OPTIONAL, INTENT(IN) :: scalarVal
    !! scalar value for all nonzero entries of the rows
    REAL(DFP), OPTIONAL, INTENT(IN) :: vecVal(:)
    !! dense row, `SIZE(vecVal)` = number of columns
    CLASS(AbstractNodeField_), OPTIONAL, INTENT(INOUT) :: nodeFieldVal
    !! node field with the values of the rows
  END SUBROUTINE obj_SetRow4
END INTERFACE

!----------------------------------------------------------------------------
!                                                          SetRow@SetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Set rows of a node for several space components
!
! This routine sets several rows of the physical variable `ivar`.
! The rows belong to node `globalNode`,
! each space component in `spaceCompo(:)`, and
! time component `timeCompo`.
! Every selected row gets the same value.
!
! Examples
!
! - [test 2](|classes|MatrixField/examples/SetRow_test_2.F90)
!
! See also: [[obj_SetRow3]], [[obj_GetRow5]]

INTERFACE
  MODULE SUBROUTINE obj_SetRow5( &
    obj, globalNode, islocal, ivar, spacecompo, timecompo, scalarVal, &
    vecVal, nodeFieldVal)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! local node number of the rows
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true: `globalNode` is a local node number;
    !! global node numbers are not supported
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the rows
    INTEGER(I4B), INTENT(IN) :: spacecompo(:)
    !! space components of the rows
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component of the rows
    REAL(DFP), OPTIONAL, INTENT(IN) :: scalarVal
    !! scalar value for all nonzero entries of the rows
    REAL(DFP), OPTIONAL, INTENT(IN) :: vecVal(:)
    !! dense row, `SIZE(vecVal)` = number of columns
    CLASS(AbstractNodeField_), OPTIONAL, INTENT(INOUT) :: nodeFieldVal
    !! node field with the values of the rows
  END SUBROUTINE obj_SetRow5
END INTERFACE

!----------------------------------------------------------------------------
!                                                          SetRow@SetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Set rows of several nodes and time components
!
! This routine sets several rows of the physical variable `ivar`.
! The rows belong to each node in `globalNode(:)`,
! space component `spaceCompo`, and
! each time component in `timeCompo(:)`.
! Every selected row gets the same value.
!
! Examples
!
! - [test 2](|classes|MatrixField/examples/SetRow_test_2.F90)
!
! See also: [[obj_SetRow4]], [[obj_GetRow6]]

INTERFACE
  MODULE SUBROUTINE obj_SetRow6( &
    obj, globalNode, islocal, ivar, spacecompo, timecompo, scalarVal, &
    vecVal, nodeFieldVal)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! local node numbers of the rows
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true: `globalNode` are local node numbers;
    !! global node numbers are not supported
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the rows
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component of the rows
    INTEGER(I4B), INTENT(IN) :: timecompo(:)
    !! time components of the rows
    REAL(DFP), OPTIONAL, INTENT(IN) :: scalarVal
    !! scalar value for all nonzero entries of the rows
    REAL(DFP), OPTIONAL, INTENT(IN) :: vecVal(:)
    !! dense row, `SIZE(vecVal)` = number of columns
    CLASS(AbstractNodeField_), OPTIONAL, INTENT(INOUT) :: nodeFieldVal
    !! node field with the values of the rows
  END SUBROUTINE obj_SetRow6
END INTERFACE

!----------------------------------------------------------------------------
!                                                          SetRow@SetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Set rows of several nodes and space components
!
! This routine sets several rows of the physical variable `ivar`.
! The rows belong to each node in `globalNode(:)`,
! each space component in `spaceCompo(:)`, and
! time component `timeCompo`.
! Every selected row gets the same value.
!
! Examples
!
! - [test 2](|classes|MatrixField/examples/SetRow_test_2.F90)
!
! See also: [[obj_SetRow5]], [[obj_GetRow7]]

INTERFACE
  MODULE SUBROUTINE obj_SetRow7( &
    obj, globalNode, islocal, ivar, spacecompo, timecompo, scalarVal, &
    vecVal, nodeFieldVal)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! local node numbers of the rows
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true: `globalNode` are local node numbers;
    !! global node numbers are not supported
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the rows
    INTEGER(I4B), INTENT(IN) :: spacecompo(:)
    !! space components of the rows
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component of the rows
    REAL(DFP), OPTIONAL, INTENT(IN) :: scalarVal
    !! scalar value for all nonzero entries of the rows
    REAL(DFP), OPTIONAL, INTENT(IN) :: vecVal(:)
    !! dense row, `SIZE(vecVal)` = number of columns
    CLASS(AbstractNodeField_), OPTIONAL, INTENT(INOUT) :: nodeFieldVal
    !! node field with the values of the rows
  END SUBROUTINE obj_SetRow7
END INTERFACE

!----------------------------------------------------------------------------
!                                                       SetColumn@SetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Set a column given by node and dof
!
! This routine sets the column of (`globalNode`, `idof`). Give exactly one
! of the following values.
!
!- `scalarVal` sets every nonzero entry of the column to `scalarVal`.
!- `vecVal` is a dense column of length equal to the number of rows. Only
!  the entries in the sparsity pattern are written.
!- `nodeFieldVal` is a node field, used like `vecVal`.
!
! @note
! `islocal` must be `.TRUE.`. The node numbers are local node numbers.
! Global node numbers are not supported. In debug mode the routine
! raises an error for `islocal = .FALSE.`.
! @endnote
!
! Changes:
!   - 2026-12-05: Document that `islocal` must be true
!     (easifem/classes#707).
!
! Examples
!
! - [test 1](|classes|MatrixField/examples/SetColumn_test_1.F90)
! - [test 3](|classes|MatrixField/examples/SetColumn_test_3.F90)
!   with a LIS node field
!
! See also: [[obj_GetColumn1]], [[obj_SetRow1]]

INTERFACE
  MODULE SUBROUTINE obj_SetColumn1( &
    obj, globalNode, islocal, idof, scalarVal, vecVal, nodeFieldVal)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! local node number of the column
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true: `globalNode` is a local node number;
    !! global node numbers are not supported
    INTEGER(I4B), INTENT(IN) :: idof
    !! degree of freedom of the column
    REAL(DFP), OPTIONAL, INTENT(IN) :: scalarVal
    !! scalar value for all nonzero entries of the column
    REAL(DFP), OPTIONAL, INTENT(IN) :: vecVal(:)
    !! dense column, `SIZE(vecVal)` = number of rows
    CLASS(AbstractNodeField_), OPTIONAL, INTENT(INOUT) :: nodeFieldVal
    !! node field with the values of the column
  END SUBROUTINE obj_SetColumn1
END INTERFACE

!----------------------------------------------------------------------------
!                                                       SetColumn@SetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Set a column given by node, physical variable and dof
!
! This routine is [[obj_SetColumn1]] with `idof` counted inside the
! physical variable `ivar`.
!
! Examples
!
! - [test 2](|classes|MatrixField/examples/SetColumn_test_2.F90)
!
! See also: [[obj_SetColumn1]], [[obj_GetColumn2]]

INTERFACE
  MODULE SUBROUTINE obj_SetColumn2( &
    obj, globalNode, islocal, ivar, idof, scalarVal, vecVal, nodeFieldVal)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! local node number of the column
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true: `globalNode` is a local node number;
    !! global node numbers are not supported
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the column
    INTEGER(I4B), INTENT(IN) :: idof
    !! degree of freedom of `ivar`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scalarVal
    !! scalar value for all nonzero entries of the column
    REAL(DFP), OPTIONAL, INTENT(IN) :: vecVal(:)
    !! dense column, `SIZE(vecVal)` = number of rows
    CLASS(AbstractNodeField_), OPTIONAL, INTENT(INOUT) :: nodeFieldVal
    !! node field with the values of the column
  END SUBROUTINE obj_SetColumn2
END INTERFACE

!----------------------------------------------------------------------------
!                                                       SetColumn@SetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Set a column given by node and components
!
! This routine is [[obj_SetColumn1]] with the degree of freedom given by
! the physical variable `ivar` and its space and time components.
!
! Examples
!
! - [test 2](|classes|MatrixField/examples/SetColumn_test_2.F90)
!
! See also: [[obj_SetColumn1]], [[obj_GetColumn3]]

INTERFACE
  MODULE SUBROUTINE obj_SetColumn3( &
    obj, globalNode, islocal, ivar, spacecompo, timecompo, scalarVal, &
    vecVal, nodeFieldVal)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! local node number of the column
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true: `globalNode` is a local node number;
    !! global node numbers are not supported
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the column
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component of the column
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component of the column
    REAL(DFP), OPTIONAL, INTENT(IN) :: scalarVal
    !! scalar value for all nonzero entries of the column
    REAL(DFP), OPTIONAL, INTENT(IN) :: vecVal(:)
    !! dense column, `SIZE(vecVal)` = number of rows
    CLASS(AbstractNodeField_), OPTIONAL, INTENT(INOUT) :: nodeFieldVal
    !! node field with the values of the column
  END SUBROUTINE obj_SetColumn3
END INTERFACE

!----------------------------------------------------------------------------
!                                                       SetColumn@SetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Set columns of a node for several time components
!
! This routine sets several columns of the physical variable `ivar`.
! The columns belong to node `globalNode`,
! space component `spaceCompo`, and
! each time component in `timeCompo(:)`.
! Every selected column gets the same value.
!
! Examples
!
! - [test 2](|classes|MatrixField/examples/SetColumn_test_2.F90)
!
! See also: [[obj_SetColumn3]], [[obj_GetColumn4]]

INTERFACE
  MODULE SUBROUTINE obj_SetColumn4( &
    obj, globalNode, islocal, ivar, spacecompo, timecompo, scalarVal, &
    vecVal, nodeFieldVal)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! local node number of the columns
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true: `globalNode` is a local node number;
    !! global node numbers are not supported
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the columns
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component of the columns
    INTEGER(I4B), INTENT(IN) :: timecompo(:)
    !! time components of the columns
    REAL(DFP), OPTIONAL, INTENT(IN) :: scalarVal
    !! scalar value for all nonzero entries of the columns
    REAL(DFP), OPTIONAL, INTENT(IN) :: vecVal(:)
    !! dense column, `SIZE(vecVal)` = number of rows
    CLASS(AbstractNodeField_), OPTIONAL, INTENT(INOUT) :: nodeFieldVal
    !! node field with the values of the columns
  END SUBROUTINE obj_SetColumn4
END INTERFACE

!----------------------------------------------------------------------------
!                                                       SetColumn@SetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Set columns of a node for several space components
!
! This routine sets several columns of the physical variable `ivar`.
! The columns belong to node `globalNode`,
! each space component in `spaceCompo(:)`, and
! time component `timeCompo`.
! Every selected column gets the same value.
!
! Examples
!
! - [test 2](|classes|MatrixField/examples/SetColumn_test_2.F90)
!
! See also: [[obj_SetColumn3]], [[obj_GetColumn5]]

INTERFACE
  MODULE SUBROUTINE obj_SetColumn5( &
    obj, globalNode, islocal, ivar, spacecompo, timecompo, scalarVal, &
    vecVal, nodeFieldVal)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! local node number of the columns
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true: `globalNode` is a local node number;
    !! global node numbers are not supported
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the columns
    INTEGER(I4B), INTENT(IN) :: spacecompo(:)
    !! space components of the columns
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component of the columns
    REAL(DFP), OPTIONAL, INTENT(IN) :: scalarVal
    !! scalar value for all nonzero entries of the columns
    REAL(DFP), OPTIONAL, INTENT(IN) :: vecVal(:)
    !! dense column, `SIZE(vecVal)` = number of rows
    CLASS(AbstractNodeField_), OPTIONAL, INTENT(INOUT) :: nodeFieldVal
    !! node field with the values of the columns
  END SUBROUTINE obj_SetColumn5
END INTERFACE

!----------------------------------------------------------------------------
!                                                       SetColumn@SetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Set columns of several nodes and time components
!
! This routine sets several columns of the physical variable `ivar`.
! The columns belong to each node in `globalNode(:)`,
! space component `spaceCompo`, and
! each time component in `timeCompo(:)`.
! Every selected column gets the same value.
!
! Examples
!
! - [test 2](|classes|MatrixField/examples/SetColumn_test_2.F90)
!
! See also: [[obj_SetColumn4]], [[obj_GetColumn6]]

INTERFACE
  MODULE SUBROUTINE obj_SetColumn6( &
    obj, globalNode, islocal, ivar, spacecompo, timecompo, scalarVal, &
    vecVal, nodeFieldVal)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! local node numbers of the columns
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true: `globalNode` are local node numbers;
    !! global node numbers are not supported
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the columns
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component of the columns
    INTEGER(I4B), INTENT(IN) :: timecompo(:)
    !! time components of the columns
    REAL(DFP), OPTIONAL, INTENT(IN) :: scalarVal
    !! scalar value for all nonzero entries of the columns
    REAL(DFP), OPTIONAL, INTENT(IN) :: vecVal(:)
    !! dense column, `SIZE(vecVal)` = number of rows
    CLASS(AbstractNodeField_), OPTIONAL, INTENT(INOUT) :: nodeFieldVal
    !! node field with the values of the columns
  END SUBROUTINE obj_SetColumn6
END INTERFACE

!----------------------------------------------------------------------------
!                                                       SetColumn@SetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Set columns of several nodes and space components
!
! This routine sets several columns of the physical variable `ivar`.
! The columns belong to each node in `globalNode(:)`,
! each space component in `spaceCompo(:)`, and
! time component `timeCompo`.
! Every selected column gets the same value.
!
! Examples
!
! - [test 2](|classes|MatrixField/examples/SetColumn_test_2.F90)
!
! See also: [[obj_SetColumn5]], [[obj_GetColumn7]]

INTERFACE
  MODULE SUBROUTINE obj_SetColumn7( &
    obj, globalNode, islocal, ivar, spacecompo, timecompo, scalarVal, &
    vecVal, nodeFieldVal)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! local node numbers of the columns
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true: `globalNode` are local node numbers;
    !! global node numbers are not supported
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the columns
    INTEGER(I4B), INTENT(IN) :: spacecompo(:)
    !! space components of the columns
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component of the columns
    REAL(DFP), OPTIONAL, INTENT(IN) :: scalarVal
    !! scalar value for all nonzero entries of the columns
    REAL(DFP), OPTIONAL, INTENT(IN) :: vecVal(:)
    !! dense column, `SIZE(vecVal)` = number of rows
    CLASS(AbstractNodeField_), OPTIONAL, INTENT(INOUT) :: nodeFieldVal
    !! node field with the values of the columns
  END SUBROUTINE obj_SetColumn7
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-25
! summary: Get an element matrix
!
! This routine returns the block `obj(globalNode, globalNode)` in `VALUE`,
! in the storage format `storageFMT`. `nrow` and `ncol` are the numbers of
! rows and columns written in `VALUE`.
!
! @note
! `islocal` must be `.TRUE.`. The node numbers are local node numbers.
! Global node numbers are not supported. In debug mode the routine
! raises an error for `islocal = .FALSE.`.
! @endnote
!
! Changes:
!   - 2026-12-05: Document that `islocal` must be true
!     (easifem/classes#707).
!
! Examples
!
! - [test 2](|classes|MatrixField/examples/Set_test_2.F90)
!
! See also: [[obj_Set1]]

INTERFACE
  MODULE SUBROUTINE obj_Get1( &
    obj, globalNode, islocal, VALUE, nrow, ncol, storageFMT)
    CLASS(MatrixField_), INTENT(IN) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! local node numbers of the element
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true: `globalNode` are local node numbers;
    !! global node numbers are not supported
    REAL(DFP), INTENT(INOUT) :: VALUE(:, :)
    !! element matrix, at least `nrow` by `ncol`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `VALUE`
    INTEGER(I4B), INTENT(IN) :: storageFMT
    !! storage format of `VALUE`, `DOF_FMT` or `NODES_FMT`
  END SUBROUTINE obj_Get1
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-25
! summary: Get a single entry by node and dof
!
! This routine returns the entry in the row of (`iNodeNum`, `idof`) and the
! column of (`jNodeNum`, `jdof`). An entry outside the sparsity pattern is
! zero.
!
! Examples
!
! - [test 1](|classes|MatrixField/examples/Set_test_1.F90)
!
! See also: [[obj_Set3]]

INTERFACE
  MODULE SUBROUTINE obj_Get2( &
    obj, iNodeNum, jNodeNum, islocal, idof, jdof, VALUE)
    CLASS(MatrixField_), INTENT(IN) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: iNodeNum
    !! local node number of the row
    INTEGER(I4B), INTENT(IN) :: jNodeNum
    !! local node number of the column
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true: the node numbers are local;
    !! global node numbers are not supported
    INTEGER(I4B), INTENT(IN) :: idof
    !! degree of freedom of the row
    INTEGER(I4B), INTENT(IN) :: jdof
    !! degree of freedom of the column
    REAL(DFP), INTENT(INOUT) :: VALUE
    !! value of the entry
  END SUBROUTINE obj_Get2
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-25
! summary: Get the block of two physical variables
!
! This routine returns the block of [[obj_Set4]] in `VALUE`, in `DOF_FMT`.
!
! Examples
!
! - [test 3](|classes|MatrixField/examples/Set_test_3.F90)
!
! See also: [[obj_Set4]]

INTERFACE
  MODULE SUBROUTINE obj_Get3( &
    obj, iNodeNum, jNodeNum, islocal, ivar, jvar, VALUE, nrow, ncol)
    CLASS(MatrixField_), INTENT(IN) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: iNodeNum(:)
    !! local node numbers of the rows
    INTEGER(I4B), INTENT(IN) :: jNodeNum(:)
    !! local node numbers of the columns
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true: the node numbers are local;
    !! global node numbers are not supported
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the columns
    REAL(DFP), INTENT(INOUT) :: VALUE(:, :)
    !! block in `DOF_FMT`, at least `nrow` by `ncol`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `VALUE`
  END SUBROUTINE obj_Get3
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-25
! summary: Get the block of two degrees of freedom
!
! This routine returns the block of [[obj_Set5]] in `VALUE`.
!
! Examples
!
! - [test 3](|classes|MatrixField/examples/Set_test_3.F90)
!
! See also: [[obj_Set5]]

INTERFACE
  MODULE SUBROUTINE obj_Get4( &
    obj, iNodeNum, jNodeNum, islocal, ivar, jvar, idof, jdof, VALUE, &
    nrow, ncol)
    CLASS(MatrixField_), INTENT(IN) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: iNodeNum(:)
    !! local node numbers of the rows
    INTEGER(I4B), INTENT(IN) :: jNodeNum(:)
    !! local node numbers of the columns
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true: the node numbers are local;
    !! global node numbers are not supported
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the columns
    INTEGER(I4B), INTENT(IN) :: idof
    !! degree of freedom of `ivar` for the rows
    INTEGER(I4B), INTENT(IN) :: jdof
    !! degree of freedom of `jvar` for the columns
    REAL(DFP), INTENT(INOUT) :: VALUE(:, :)
    !! block, at least `SIZE(iNodeNum)` by `SIZE(jNodeNum)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `VALUE`
  END SUBROUTINE obj_Get4
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-25
! summary: Get a single entry by physical variable and dof
!
! This routine returns the entry of [[obj_Set6]].
!
! Examples
!
! - [test 3](|classes|MatrixField/examples/Set_test_3.F90)
!
! See also: [[obj_Set6]]

INTERFACE
  MODULE SUBROUTINE obj_Get5( &
    obj, iNodeNum, jNodeNum, islocal, ivar, jvar, idof, jdof, VALUE)
    CLASS(MatrixField_), INTENT(IN) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: iNodeNum
    !! local node number of the row
    INTEGER(I4B), INTENT(IN) :: jNodeNum
    !! local node number of the column
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true: the node numbers are local;
    !! global node numbers are not supported
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the row
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the column
    INTEGER(I4B), INTENT(IN) :: idof
    !! degree of freedom of `ivar` for the row
    INTEGER(I4B), INTENT(IN) :: jdof
    !! degree of freedom of `jvar` for the column
    REAL(DFP), INTENT(INOUT) :: VALUE
    !! value of the entry
  END SUBROUTINE obj_Get5
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-25
! summary: Get a single entry by space and time components
!
! This routine returns the entry of [[obj_Set7]].
!
! Examples
!
! - [test 3](|classes|MatrixField/examples/Set_test_3.F90)
!
! See also: [[obj_Set7]]

INTERFACE
  MODULE SUBROUTINE obj_Get6( &
    obj, iNodeNum, jNodeNum, islocal, ivar, jvar, ispacecompo, itimecompo, &
    jspacecompo, jtimecompo, VALUE)
    CLASS(MatrixField_), INTENT(IN) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: iNodeNum
    !! local node number of the row
    INTEGER(I4B), INTENT(IN) :: jNodeNum
    !! local node number of the column
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true: the node numbers are local;
    !! global node numbers are not supported
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the row
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the column
    INTEGER(I4B), INTENT(IN) :: ispacecompo
    !! space component of the row
    INTEGER(I4B), INTENT(IN) :: itimecompo
    !! time component of the row
    INTEGER(I4B), INTENT(IN) :: jspacecompo
    !! space component of the column
    INTEGER(I4B), INTENT(IN) :: jtimecompo
    !! time component of the column
    REAL(DFP), INTENT(INOUT) :: VALUE
    !! value of the entry
  END SUBROUTINE obj_Get6
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-25
! summary: Get a block of nodes and components
!
! This routine returns the block of the rows of (`iNodeNum`, `ispacecompo`,
! `itimecompo`) and the columns of (`jNodeNum`, `jspacecompo`, `jtimecompo`).
!
! Examples
!
! - [test 3](|classes|MatrixField/examples/Set_test_3.F90)
!
! See also: [[obj_Set8]]

INTERFACE
  MODULE SUBROUTINE obj_Get7( &
    obj, iNodeNum, jNodeNum, islocal, ivar, jvar, ispacecompo, itimecompo, &
    jspacecompo, jtimecompo, VALUE, nrow, ncol)
    CLASS(MatrixField_), INTENT(IN) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: iNodeNum(:)
    !! local node numbers of the rows
    INTEGER(I4B), INTENT(IN) :: jNodeNum(:)
    !! local node numbers of the columns
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true: the node numbers are local;
    !! global node numbers are not supported
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the columns
    INTEGER(I4B), INTENT(IN) :: ispacecompo
    !! space component of the rows
    INTEGER(I4B), INTENT(IN) :: itimecompo
    !! time component of the rows
    INTEGER(I4B), INTENT(IN) :: jspacecompo
    !! space component of the columns
    INTEGER(I4B), INTENT(IN) :: jtimecompo
    !! time component of the columns
    REAL(DFP), INTENT(INOUT) :: VALUE(:, :)
    !! block, at least `SIZE(iNodeNum)` by `SIZE(jNodeNum)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `VALUE`
  END SUBROUTINE obj_Get7
END INTERFACE

!----------------------------------------------------------------------------
!                                                          GetRow@getMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Get a row given by node and dof
!
! This routine returns the row of node `globalNode` and degree of
! freedom `idof` as a dense vector. The vector has one entry per column.
! The routine writes it to `VALUE` or to `nodeFieldVal`. Entries outside
! the sparsity pattern are zero.
!
! Without `addContribution` the output is overwritten. With
! `addContribution` = .TRUE. the routine adds scale times the row to the
! output.
!
! Changes:
!   - 2026-12-05: `obj` is `INTENT(INOUT)`, because the routine may use
!     its workspace `tempVec` (easifem/classes#704).
!
! Examples
!
! - [test 1](|classes|MatrixField/examples/SetRow_test_1.F90)
! - [test 3](|classes|MatrixField/examples/SetRow_test_3.F90)
!   with a LIS node field
!
! See also: [[obj_SetRow1]], [[obj_GetColumn1]]

INTERFACE
  MODULE SUBROUTINE obj_GetRow1( &
    obj, globalNode, islocal, idof, VALUE, nodeFieldVal, scale, &
    addContribution)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! local node number of the row
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true: `globalNode` is a local node number;
    !! global node numbers are not supported
    INTEGER(I4B), INTENT(IN) :: idof
    !! degree of freedom of the row
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: VALUE(:)
    !! dense row, `SIZE(VALUE)` = number of columns
    CLASS(AbstractNodeField_), OPTIONAL, INTENT(INOUT) :: nodeFieldVal
    !! node field for the row
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale of the row, used only when `addContribution` is true
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add scale times the row to the output
  END SUBROUTINE obj_GetRow1
END INTERFACE

!----------------------------------------------------------------------------
!                                                          GetRow@getMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Get a row given by node, physical variable and dof
!
! This routine is [[obj_GetRow1]] with `idof` counted inside the physical
! variable `ivar`.
!
! Changes:
!   - 2026-12-05: `obj` is `INTENT(INOUT)`, because the routine may use
!     its workspace `tempVec` (easifem/classes#704).
!
! Examples
!
! - [test 2](|classes|MatrixField/examples/SetRow_test_2.F90)
!
! See also: [[obj_GetRow1]], [[obj_SetRow2]]

INTERFACE
  MODULE SUBROUTINE obj_GetRow2( &
    obj, globalNode, islocal, ivar, idof, VALUE, nodeFieldVal, scale, &
    addContribution)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! local node number of the row
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true: `globalNode` is a local node number;
    !! global node numbers are not supported
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the row
    INTEGER(I4B), INTENT(IN) :: idof
    !! degree of freedom of `ivar`
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: VALUE(:)
    !! dense row, `SIZE(VALUE)` = number of columns
    CLASS(AbstractNodeField_), OPTIONAL, INTENT(INOUT) :: nodeFieldVal
    !! node field for the row
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale of the row, used only when `addContribution` is true
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add scale times the row to the output
  END SUBROUTINE obj_GetRow2
END INTERFACE

!----------------------------------------------------------------------------
!                                                          GetRow@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Get a row given by node and components
!
! This routine is [[obj_GetRow1]] with the degree of freedom given by
! the physical variable `ivar` and its space and time components.
!
! Changes:
!   - 2026-12-05: `obj` is `INTENT(INOUT)`, because the routine may use
!     its workspace `tempVec` (easifem/classes#704).
!
! Examples
!
! - [test 2](|classes|MatrixField/examples/SetRow_test_2.F90)
!
! See also: [[obj_GetRow1]], [[obj_SetRow3]]

INTERFACE
  MODULE SUBROUTINE obj_GetRow3( &
    obj, globalNode, islocal, ivar, spacecompo, timecompo, VALUE, &
    nodeFieldVal, scale, addContribution)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! local node number of the row
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true: `globalNode` is a local node number;
    !! global node numbers are not supported
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the row
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component of the row
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component of the row
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: VALUE(:)
    !! dense row, `SIZE(VALUE)` = number of columns
    CLASS(AbstractNodeField_), OPTIONAL, INTENT(INOUT) :: nodeFieldVal
    !! node field for the row
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale of the row, used only when `addContribution` is true
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add scale times the row to the output
  END SUBROUTINE obj_GetRow3
END INTERFACE

!----------------------------------------------------------------------------
!                                                          GetRow@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Get the sum of the rows of a node for several time components
!
! This routine gets several rows of the physical variable `ivar`.
! The rows belong to node `globalNode`,
! space component `spaceCompo`, and
! each time component in `timeCompo(:)`.
!
! With `addContribution = .TRUE.`, the routine adds every selected row
! to the output. Without it, the routine sets the output to the sum
! of the selected rows.
!
! Changes:
!   - 2026-12-05: `obj` is `INTENT(INOUT)`, because the routine may use
!     its workspace `tempVec` (easifem/classes#704).
!
! Examples
!
! - [test 2](|classes|MatrixField/examples/SetRow_test_2.F90)
!
! See also: [[obj_GetRow3]], [[obj_SetRow4]]

INTERFACE
  MODULE SUBROUTINE obj_GetRow4( &
    obj, globalNode, islocal, ivar, spacecompo, timecompo, VALUE, &
    nodeFieldVal, scale, addContribution)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! local node number of the rows
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true: `globalNode` is a local node number;
    !! global node numbers are not supported
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the rows
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component of the rows
    INTEGER(I4B), INTENT(IN) :: timecompo(:)
    !! time components of the rows
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: VALUE(:)
    !! dense row, `SIZE(VALUE)` = number of columns
    CLASS(AbstractNodeField_), OPTIONAL, INTENT(INOUT) :: nodeFieldVal
    !! node field for the rows
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale of the rows, used only when `addContribution` is true
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add scale times the rows to the output
  END SUBROUTINE obj_GetRow4
END INTERFACE

!----------------------------------------------------------------------------
!                                                          GetRow@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Get the sum of the rows of a node for several space components
!
! This routine gets several rows of the physical variable `ivar`.
! The rows belong to node `globalNode`,
! each space component in `spaceCompo(:)`, and
! time component `timeCompo`.
!
! With `addContribution = .TRUE.`, the routine adds every selected row
! to the output. Without it, the routine sets the output to the sum
! of the selected rows.
!
! Changes:
!   - 2026-12-05: `obj` is `INTENT(INOUT)`, because the routine may use
!     its workspace `tempVec` (easifem/classes#704).
!
! Examples
!
! - [test 2](|classes|MatrixField/examples/SetRow_test_2.F90)
!
! See also: [[obj_GetRow3]], [[obj_SetRow5]]

INTERFACE
  MODULE SUBROUTINE obj_GetRow5( &
    obj, globalNode, islocal, ivar, spacecompo, timecompo, VALUE, &
    nodeFieldVal, scale, addContribution)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! local node number of the rows
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true: `globalNode` is a local node number;
    !! global node numbers are not supported
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the rows
    INTEGER(I4B), INTENT(IN) :: spacecompo(:)
    !! space components of the rows
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component of the rows
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: VALUE(:)
    !! dense row, `SIZE(VALUE)` = number of columns
    CLASS(AbstractNodeField_), OPTIONAL, INTENT(INOUT) :: nodeFieldVal
    !! node field for the rows
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale of the rows, used only when `addContribution` is true
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add scale times the rows to the output
  END SUBROUTINE obj_GetRow5
END INTERFACE

!----------------------------------------------------------------------------
!                                                          GetRow@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Get the sum of the rows of several nodes and time components
!
! This routine gets several rows of the physical variable `ivar`.
! The rows belong to each node in `globalNode(:)`,
! space component `spaceCompo`, and
! each time component in `timeCompo(:)`.
!
! With `addContribution = .TRUE.`, the routine adds every selected row
! to the output. Without it, the routine sets the output to the sum
! of the selected rows.
!
! Changes:
!   - 2026-12-05: `obj` is `INTENT(INOUT)`, because the routine may use
!     its workspace `tempVec` (easifem/classes#704).
!
! Examples
!
! - [test 2](|classes|MatrixField/examples/SetRow_test_2.F90)
!
! See also: [[obj_GetRow4]], [[obj_SetRow6]]

INTERFACE
  MODULE SUBROUTINE obj_GetRow6( &
    obj, globalNode, islocal, ivar, spacecompo, timecompo, VALUE, &
    nodeFieldVal, scale, addContribution)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! local node numbers of the rows
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true: `globalNode` are local node numbers;
    !! global node numbers are not supported
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the rows
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component of the rows
    INTEGER(I4B), INTENT(IN) :: timecompo(:)
    !! time components of the rows
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: VALUE(:)
    !! dense row, `SIZE(VALUE)` = number of columns
    CLASS(AbstractNodeField_), OPTIONAL, INTENT(INOUT) :: nodeFieldVal
    !! node field for the rows
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale of the rows, used only when `addContribution` is true
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add scale times the rows to the output
  END SUBROUTINE obj_GetRow6
END INTERFACE

!----------------------------------------------------------------------------
!                                                          GetRow@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Get the sum of the rows of several nodes and space components
!
! This routine gets several rows of the physical variable `ivar`.
! The rows belong to each node in `globalNode(:)`,
! each space component in `spaceCompo(:)`, and
! time component `timeCompo`.
!
! With `addContribution = .TRUE.`, the routine adds every selected row
! to the output. Without it, the routine sets the output to the sum
! of the selected rows.
!
! Changes:
!   - 2026-12-05: `obj` is `INTENT(INOUT)`, because the routine may use
!     its workspace `tempVec` (easifem/classes#704).
!
! Examples
!
! - [test 2](|classes|MatrixField/examples/SetRow_test_2.F90)
!
! See also: [[obj_GetRow5]], [[obj_SetRow7]]

INTERFACE
  MODULE SUBROUTINE obj_GetRow7( &
    obj, globalNode, islocal, ivar, spacecompo, timecompo, VALUE, &
    nodeFieldVal, scale, addContribution)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! local node numbers of the rows
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true: `globalNode` are local node numbers;
    !! global node numbers are not supported
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the rows
    INTEGER(I4B), INTENT(IN) :: spacecompo(:)
    !! space components of the rows
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component of the rows
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: VALUE(:)
    !! dense row, `SIZE(VALUE)` = number of columns
    CLASS(AbstractNodeField_), OPTIONAL, INTENT(INOUT) :: nodeFieldVal
    !! node field for the rows
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale of the rows, used only when `addContribution` is true
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add scale times the rows to the output
  END SUBROUTINE obj_GetRow7
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetColumn@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Get a column given by node and dof
!
! This routine returns the column of node `globalNode` and degree of
! freedom `idof` as a dense vector. The vector has one entry per row.
! The routine writes it to `VALUE` or to `nodeFieldVal`. Entries outside
! the sparsity pattern are zero.
!
! Without `addContribution` the output is overwritten. With
! `addContribution` = .TRUE. the routine adds scale times the column to
! the output.
!
! Changes:
!   - 2026-12-05: `obj` is `INTENT(INOUT)`, because the routine may use
!     its workspace `tempVec` (easifem/classes#704).
!
! Examples
!
! - [test 1](|classes|MatrixField/examples/SetColumn_test_1.F90)
! - [test 3](|classes|MatrixField/examples/SetColumn_test_3.F90)
!   with a LIS node field
!
! See also: [[obj_SetColumn1]], [[obj_GetRow1]]

INTERFACE
  MODULE SUBROUTINE obj_GetColumn1( &
    obj, globalNode, islocal, idof, VALUE, nodeFieldVal, scale, &
    addContribution)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! local node number of the column
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true: `globalNode` is a local node number;
    !! global node numbers are not supported
    INTEGER(I4B), INTENT(IN) :: idof
    !! degree of freedom of the column
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: VALUE(:)
    !! dense column, `SIZE(VALUE)` = number of rows
    CLASS(AbstractNodeField_), OPTIONAL, INTENT(INOUT) :: nodeFieldVal
    !! node field for the column
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale of the column, used only when `addContribution` is true
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add scale times the column to the output
  END SUBROUTINE obj_GetColumn1
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetColumn@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Get a column given by node, physical variable and dof
!
! This routine is [[obj_GetColumn1]] with `idof` counted inside the
! physical variable `ivar`.
!
! Changes:
!   - 2026-12-05: `obj` is `INTENT(INOUT)`, because the routine may use
!     its workspace `tempVec` (easifem/classes#704).
!
! Examples
!
! - [test 2](|classes|MatrixField/examples/SetColumn_test_2.F90)
!
! See also: [[obj_GetColumn1]], [[obj_SetColumn2]]

INTERFACE
  MODULE SUBROUTINE obj_GetColumn2( &
    obj, globalNode, islocal, ivar, idof, VALUE, nodeFieldVal, scale, &
    addContribution)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! local node number of the column
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true: `globalNode` is a local node number;
    !! global node numbers are not supported
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the column
    INTEGER(I4B), INTENT(IN) :: idof
    !! degree of freedom of `ivar`
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: VALUE(:)
    !! dense column, `SIZE(VALUE)` = number of rows
    CLASS(AbstractNodeField_), OPTIONAL, INTENT(INOUT) :: nodeFieldVal
    !! node field for the column
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale of the column, used only when `addContribution` is true
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add scale times the column to the output
  END SUBROUTINE obj_GetColumn2
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetColumn@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Get a column given by node and components
!
! This routine is [[obj_GetColumn1]] with the degree of freedom given by
! the physical variable `ivar` and its space and time components.
!
! Changes:
!   - 2026-12-05: `obj` is `INTENT(INOUT)`, because the routine may use
!     its workspace `tempVec` (easifem/classes#704).
!
! Examples
!
! - [test 2](|classes|MatrixField/examples/SetColumn_test_2.F90)
!
! See also: [[obj_GetColumn1]], [[obj_SetColumn3]]

INTERFACE
  MODULE SUBROUTINE obj_GetColumn3( &
    obj, globalNode, islocal, ivar, spaceCompo, timeCompo, VALUE, &
    nodeFieldVal, scale, addContribution)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! local node number of the column
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true: `globalNode` is a local node number;
    !! global node numbers are not supported
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the column
    INTEGER(I4B), INTENT(IN) :: spaceCompo
    !! space component of the column
    INTEGER(I4B), INTENT(IN) :: timeCompo
    !! time component of the column
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: VALUE(:)
    !! dense column, `SIZE(VALUE)` = number of rows
    CLASS(AbstractNodeField_), OPTIONAL, INTENT(INOUT) :: nodeFieldVal
    !! node field for the column
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale of the column, used only when `addContribution` is true
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add scale times the column to the output
  END SUBROUTINE obj_GetColumn3
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetColumn@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Get the sum of the columns of a node for several time components
!
! This routine gets several columns of the physical variable `ivar`.
! The columns belong to node `globalNode`,
! space component `spaceCompo`, and
! each time component in `timeCompo(:)`.
!
! With `addContribution = .TRUE.`, the routine adds every selected column
! to the output. Without it, the routine sets the output to the sum
! of the selected columns.
!
! Changes:
!   - 2026-12-05: `obj` is `INTENT(INOUT)`, because the routine may use
!     its workspace `tempVec` (easifem/classes#704).
!
! Examples
!
! - [test 2](|classes|MatrixField/examples/SetColumn_test_2.F90)
!
! See also: [[obj_GetColumn3]], [[obj_SetColumn4]]

INTERFACE
  MODULE SUBROUTINE obj_GetColumn4( &
    obj, globalNode, islocal, ivar, spaceCompo, timeCompo, VALUE, &
    nodeFieldVal, scale, addContribution)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! local node number of the columns
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true: `globalNode` is a local node number;
    !! global node numbers are not supported
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the columns
    INTEGER(I4B), INTENT(IN) :: spaceCompo
    !! space component of the columns
    INTEGER(I4B), INTENT(IN) :: timeCompo(:)
    !! time components of the columns
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: VALUE(:)
    !! dense column, `SIZE(VALUE)` = number of rows
    CLASS(AbstractNodeField_), OPTIONAL, INTENT(INOUT) :: nodeFieldVal
    !! node field for the columns
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale of the columns, used only when `addContribution` is true
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add scale times the columns to the output
  END SUBROUTINE obj_GetColumn4
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetColumn@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Get the sum of the columns of a node for several space components
!
! This routine gets several columns of the physical variable `ivar`.
! The columns belong to node `globalNode`,
! each space component in `spaceCompo(:)`, and
! time component `timeCompo`.
!
! With `addContribution = .TRUE.`, the routine adds every selected column
! to the output. Without it, the routine sets the output to the sum
! of the selected columns.
!
! Changes:
!   - 2026-12-05: `obj` is `INTENT(INOUT)`, because the routine may use
!     its workspace `tempVec` (easifem/classes#704).
!
! Examples
!
! - [test 2](|classes|MatrixField/examples/SetColumn_test_2.F90)
!
! See also: [[obj_GetColumn3]], [[obj_SetColumn5]]

INTERFACE
  MODULE SUBROUTINE obj_GetColumn5( &
    obj, globalNode, islocal, ivar, spaceCompo, timeCompo, VALUE, &
    nodeFieldVal, scale, addContribution)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! local node number of the columns
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true: `globalNode` is a local node number;
    !! global node numbers are not supported
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the columns
    INTEGER(I4B), INTENT(IN) :: spaceCompo(:)
    !! space components of the columns
    INTEGER(I4B), INTENT(IN) :: timeCompo
    !! time component of the columns
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: VALUE(:)
    !! dense column, `SIZE(VALUE)` = number of rows
    CLASS(AbstractNodeField_), OPTIONAL, INTENT(INOUT) :: nodeFieldVal
    !! node field for the columns
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale of the columns, used only when `addContribution` is true
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add scale times the columns to the output
  END SUBROUTINE obj_GetColumn5
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetColumn@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Get the sum of the columns of several nodes and time components
!
! This routine gets several columns of the physical variable `ivar`.
! The columns belong to each node in `globalNode(:)`,
! space component `spaceCompo`, and
! each time component in `timeCompo(:)`.
!
! With `addContribution = .TRUE.`, the routine adds every selected column
! to the output. Without it, the routine sets the output to the sum
! of the selected columns.
!
! Changes:
!   - 2026-12-05: `obj` is `INTENT(INOUT)`, because the routine may use
!     its workspace `tempVec` (easifem/classes#704).
!
! Examples
!
! - [test 2](|classes|MatrixField/examples/SetColumn_test_2.F90)
!
! See also: [[obj_GetColumn4]], [[obj_SetColumn6]]

INTERFACE
  MODULE SUBROUTINE obj_GetColumn6( &
    obj, globalNode, islocal, ivar, spaceCompo, timeCompo, VALUE, &
    nodeFieldVal, scale, addContribution)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! local node numbers of the columns
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true: `globalNode` are local node numbers;
    !! global node numbers are not supported
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the columns
    INTEGER(I4B), INTENT(IN) :: spaceCompo
    !! space component of the columns
    INTEGER(I4B), INTENT(IN) :: timeCompo(:)
    !! time components of the columns
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: VALUE(:)
    !! dense column, `SIZE(VALUE)` = number of rows
    CLASS(AbstractNodeField_), OPTIONAL, INTENT(INOUT) :: nodeFieldVal
    !! node field for the columns
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale of the columns, used only when `addContribution` is true
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add scale times the columns to the output
  END SUBROUTINE obj_GetColumn6
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetColumn@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Get the sum of the columns of several nodes and space components
!
! This routine gets several columns of the physical variable `ivar`.
! The columns belong to each node in `globalNode(:)`,
! each space component in `spaceCompo(:)`, and
! time component `timeCompo`.
!
! With `addContribution = .TRUE.`, the routine adds every selected column
! to the output. Without it, the routine sets the output to the sum
! of the selected columns.
!
! Changes:
!   - 2026-12-05: `obj` is `INTENT(INOUT)`, because the routine may use
!     its workspace `tempVec` (easifem/classes#704).
!
! Examples
!
! - [test 2](|classes|MatrixField/examples/SetColumn_test_2.F90)
!
! See also: [[obj_GetColumn5]], [[obj_SetColumn7]]

INTERFACE
  MODULE SUBROUTINE obj_GetColumn7( &
    obj, globalNode, islocal, ivar, spaceCompo, timeCompo, VALUE, &
    nodeFieldVal, scale, addContribution)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! local node numbers of the columns
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true: `globalNode` are local node numbers;
    !! global node numbers are not supported
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the columns
    INTEGER(I4B), INTENT(IN) :: spaceCompo(:)
    !! space components of the columns
    INTEGER(I4B), INTENT(IN) :: timeCompo
    !! time component of the columns
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: VALUE(:)
    !! dense column, `SIZE(VALUE)` = number of rows
    CLASS(AbstractNodeField_), OPTIONAL, INTENT(INOUT) :: nodeFieldVal
    !! node field for the columns
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale of the columns, used only when `addContribution` is true
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add scale times the columns to the output
  END SUBROUTINE obj_GetColumn7
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Scal@UnaryMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-17
! summary: Scale the matrix field
!
! This routine multiplies every nonzero entry of `mat` by a:
! `obj` = a * `obj`.
!
! Examples
!
! - [test 1](|classes|MatrixField/examples/Scal_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Scal(obj, a)
    CLASS(MatrixField_), INTENT(INOUT) :: obj
    !! matrix field
    REAL(DFP), INTENT(IN) :: a
    !! scale factor
  END SUBROUTINE obj_Scal
END INTERFACE

END MODULE MatrixField_Class

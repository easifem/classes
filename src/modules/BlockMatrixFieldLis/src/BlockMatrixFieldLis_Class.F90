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

MODULE BlockMatrixFieldLis_Class
USE AbstractField_Class, ONLY: AbstractField_
USE AbstractNodeField_Class, ONLY: AbstractNodeField_
USE BaseType, ONLY: CSRMatrix_
USE BlockMatrixField_Class, ONLY: BlockMatrixField_
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDOF_Class, ONLY: FEDOFPointer_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
IMPLICIT NONE
PRIVATE

PUBLIC :: BlockMatrixFieldLis_

!----------------------------------------------------------------------------
!                                                       BlockMatrixFieldLis_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-15
! summary: Block matrix field that also keeps a LIS matrix.
!
! This type extends [[BlockMatrixField_]]. The field stores its values in
! a CSR matrix. It also builds a LIS matrix on the same CSR values.
! The LIS library uses this matrix, for example in `Matvec`.
!
! The LIS matrix uses zero-based row pointers and column indices. The
! field keeps them in `lis_ia` and `lis_ja`.
!
! [[obj_ApplyDirichletBC1]] makes a second LIS matrix for the Dirichlet
! submatrix `submat`. Its arrays are `submat_lis_ia`, `submat_lis_ja` and
! `submat_lis_ptr`.
!
! @note
! Start LIS with `LisOmpEngine_%Initiate` before you create a LIS matrix.
! @endnote
!
! Examples
!
! - [test 1](|classes|BlockMatrixFieldLis/examples/Initiate_test_1.F90)
!   initiate and deallocate
! - [test 2](|classes|BlockMatrixFieldLis/examples/Matvec_test_1.F90)
!   matrix vector product
! - [test 3](|classes|BlockMatrixFieldLis/examples/Initiate_test_2.F90)
!   a rectangle matrix
! - [test 4](|classes|BlockMatrixFieldLis/examples/ApplyDirichletBC_test_1.F90)
!   Dirichlet boundary condition
!
! See also: [[BlockMatrixField_]], [[MatrixFieldLis_]]

TYPE, EXTENDS(BlockMatrixField_) :: BlockMatrixFieldLis_
  INTEGER(I4B), ALLOCATABLE :: lis_ia(:)
  !! zero-based CSR row pointers given to LIS
  INTEGER(I4B), ALLOCATABLE :: lis_ja(:)
  !! zero-based CSR column indices given to LIS
  INTEGER(I4B), ALLOCATABLE :: submat_lis_ia(:)
  !! zero-based CSR row pointers of `submat`
  INTEGER(I4B), ALLOCATABLE :: submat_lis_ja(:)
  !! zero-based CSR column indices of `submat`
  INTEGER(I4B) :: submat_is = 0_I4B
  !! first row of the LIS submatrix on this process (MPI)
  INTEGER(I4B) :: submat_ie = 0_I4B
  !! last row plus one of the LIS submatrix on this process (MPI)
  INTEGER(INT64) :: submat_lis_ptr = 0_INT64
  !! pointer to the LIS submatrix, returned by the LIS library

CONTAINS
  ! @ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate1 => obj_Initiate1
  !! Initiate from a node field or a matrix field
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate2 => obj_Initiate2
  !! Initiate from a row and a column node field
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Deallocate the LIS matrix and the field data
  FINAL :: obj_Final
  !! Finalizer

  ! @IOMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the field
  PROCEDURE, PUBLIC, PASS(obj) :: IMPORT => obj_Import
  !! Import from an HDF5 file
  PROCEDURE, PUBLIC, PASS(obj) :: Export => obj_Export
  !! Export to an HDF5 file

  ! @MatvecMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Matvec2 => obj_Matvec2
  !! Matrix vector multiplication

  ! @DBCMethods
  PROCEDURE, PUBLIC, PASS(obj) :: ApplyDirichletBC1 => obj_ApplyDirichletBC1
  !! Apply the Dirichlet boundary condition to the matrix
  PROCEDURE, PUBLIC, PASS(obj) :: ApplyDirichletBCtoRHS => &
    obj_ApplyDirichletBCToRHS
  !! Apply the Dirichlet boundary condition to a rhs
END TYPE BlockMatrixFieldLis_

!----------------------------------------------------------------------------
!                                                   Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Finalizer of the LIS block matrix field.
!
! The compiler calls this routine when `obj` goes out of scope.
! It calls `DEALLOCATE` to free the LIS matrix and the field data.
!
! See also: [[BlockMatrixFieldLis_:DEALLOCATE]]

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(BlockMatrixFieldLis_), INTENT(INOUT) :: obj
    !! the matrix field to finalize
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-30
! summary: Initiates the matrix field from a node or matrix field.
!
! This routine initiates `obj` from `obj2`. It does the following.
!
! 1. Initiate the [[BlockMatrixField_]] part of `obj` from `obj2`.
!    See [[MatrixField_:obj_Initiate1]] for the rules.
! 2. Create a LIS matrix of the same size.
! 3. Fill the LIS matrix with the CSR data of `obj`, using zero-based
!    indices stored in `lis_ia` and `lis_ja`.
! 4. Assemble the LIS matrix and read back its size and row range.
! 5. If `obj2` is a matrix field with the Dirichlet submatrix, also make
!    the LIS submatrix of `obj`.
!
! @note
! Start LIS with `LisOmpEngine_%Initiate` before you call this routine.
! @endnote
!
! @todo
! The routine works only for `copyFull`, `copyStructure` and
! `usePointer` all `.TRUE.`. Other values are not supported yet.
! @endtodo
!
! Changes:
!   - 2026-12-20: Make the LIS submatrix of a copy, and free the LIS
!     matrix of an earlier `Initiate` (easifem/classes#1308).
!
! Examples
!
! - [test 1](|classes|BlockMatrixFieldLis/examples/Initiate_test_1.F90)
!
! See also: [[BlockMatrixFieldLis_:DEALLOCATE]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate1( &
    obj, obj2, copyFull, copyStructure, usePointer)
    CLASS(BlockMatrixFieldLis_), INTENT(INOUT) :: obj
    !! the matrix field to initiate
    CLASS(AbstractField_), INTENT(INOUT) :: obj2
    !! initiated node field or matrix field
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: copyFull
    !! copy all data of `obj2`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: copyStructure
    !! copy the sparsity structure of `obj2`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: usePointer
    !! share the data of `obj2` instead of copying it
  END SUBROUTINE obj_Initiate1
END INTERFACE

!----------------------------------------------------------------------------
!                                                 Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Initiate a LIS block matrix field from two node fields
!
! This routine makes the matrix `A` of `y = A x`.
! `y = rowObj` and `x = colObj` are LIS node fields.
! `A` has `rowObj%SIZE()` rows and `colObj%SIZE()` columns.
! It can be a rectangle matrix.
!
! 1. It initiates the [[BlockMatrixField_]] part of `obj`.
!    See [[MatrixField_:obj_Initiate2]] for the rules.
! 2. It creates a LIS matrix with `local_n` rows on this process and
!    `global_n` rows in total.
!    These are the rows of `rowObj`.
! 3. It stores the zero-based CSR arrays in `lis_ia` and `lis_ja`.
! 4. It gives these arrays and `mat%A` to the LIS matrix and assembles
!    it.
! 5. It reads back the sizes and the row range `is`, `ie` from LIS.
!
! The LIS matrix shares `mat%A`. Later changes of the values by `Set`
! also apply to the LIS matrix.
!
! @note
! A LIS matrix stores one size, the number of rows.
! The column indices of a rectangle matrix go up to the number of
! columns.
! This works for the serial and OpenMP engines.
! @endnote
!
! Examples
!
! - [test 2](|classes|BlockMatrixFieldLis/examples/Initiate_test_2.F90)
!
! See also: [[obj_Initiate1]], [[obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate2(obj, rowObj, colObj)
    CLASS(BlockMatrixFieldLis_), INTENT(INOUT) :: obj
    !! LIS block matrix field A of y = A x
    CLASS(AbstractNodeField_), INTENT(INOUT) :: rowObj
    !! LIS node field y; gives the rows of obj
    CLASS(AbstractNodeField_), INTENT(INOUT) :: colObj
    !! LIS node field x; gives the columns, the name and the engine
  END SUBROUTINE obj_Initiate2
END INTERFACE

!----------------------------------------------------------------------------
!                                            MakeLisMatrix@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Make a LIS matrix from a CSR matrix
!
! This routine makes a LIS matrix that uses the value array of `mat`. It
! fills `ia` and `ja` with the zero-based CSR arrays and gives them to
! LIS. LIS does not copy the three arrays, so they must stay allocated
! while the LIS matrix exists.
!
! This routine is for internal use.
!
! See also: [[FreeLisMatrix]]

INTERFACE
  MODULE SUBROUTINE MakeLisMatrix(mat, comm, local_n, global_n, ia, ja, &
                                  lis_ptr, is, ie)
    TYPE(CSRMatrix_), INTENT(INOUT) :: mat
    !! CSR matrix
    INTEGER(I4B), INTENT(IN) :: comm
    !! communicator
    INTEGER(I4B), INTENT(INOUT) :: local_n
    !! number of rows on this process
    INTEGER(I4B), INTENT(INOUT) :: global_n
    !! total number of rows
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: ia(:)
    !! zero-based row pointers
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: ja(:)
    !! zero-based column indices
    INTEGER(INT64), INTENT(INOUT) :: lis_ptr
    !! pointer to the LIS matrix
    INTEGER(I4B), INTENT(INOUT) :: is
    !! first row on this process
    INTEGER(I4B), INTENT(INOUT) :: ie
    !! last row plus one on this process
  END SUBROUTINE MakeLisMatrix
END INTERFACE

!----------------------------------------------------------------------------
!                                            FreeLisMatrix@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Free a LIS matrix
!
! This routine frees the LIS matrix and sets `lis_ptr` to zero. It does
! nothing if `lis_ptr` is zero. It does not free the CSR arrays.
!
! This routine is for internal use.
!
! See also: [[MakeLisMatrix]]

INTERFACE
  MODULE SUBROUTINE FreeLisMatrix(lis_ptr)
    INTEGER(INT64), INTENT(INOUT) :: lis_ptr
    !! pointer to the LIS matrix, zero on return
  END SUBROUTINE FreeLisMatrix
END INTERFACE

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-30
! summary: Frees the LIS matrix and the data of the matrix field.
!
! This routine does the following.
!
! 1. Free the LIS matrix and the LIS submatrix, if they exist.
! 2. Deallocate `lis_ia`, `lis_ja`, `submat_lis_ia` and
!    `submat_lis_ja`.
! 3. Deallocate the data of the parent matrix field.
!
! You can call it for a field that is not initiated, and you can call it
! twice.
!
! Changes:
!   - 2026-12-20: Do not call LIS when there is no LIS matrix
!     (easifem/classes#1306).
!
! Examples
!
! - [test 1](|classes|BlockMatrixFieldLis/examples/Deallocate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(BlockMatrixFieldLis_), INTENT(INOUT) :: obj
    !! the matrix field to deallocate
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-30
! summary: Displays the matrix field.
!
! This routine first displays the parent matrix field.
! If the engine of the field is `"LIS_OMP"`, it then shows whether
! `lis_ia` and `lis_ja` are allocated.
!
! Examples
!
! - [test 1](|classes|BlockMatrixFieldLis/examples/Display_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitNo)
    CLASS(BlockMatrixFieldLis_), INTENT(INOUT) :: obj
    !! the matrix field to display
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before the content
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit number to write to, default is the screen
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Export@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-30
! summary: Exports the matrix field to an HDF5 file.
!
! This routine writes the parent matrix field to `group`.
! It then writes `lis_ia` to `group/lis_ia` and `lis_ja` to
! `group/lis_ja`. It skips an array that is not allocated.
!
! Examples
!
! - [test 1](|classes|BlockMatrixFieldLis/examples/Export_test_1.F90)
!   export and import back
! - [test 2](|classes|BlockMatrixFieldLis/examples/Export_test_2.F90)
!   after the Dirichlet boundary condition
!
! See also: [[BlockMatrixFieldLis_:IMPORT]]

INTERFACE
  MODULE SUBROUTINE obj_Export(obj, hdf5, group)
    CLASS(BlockMatrixFieldLis_), INTENT(INOUT) :: obj
    !! the matrix field to export
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file open in write mode
    CHARACTER(*), INTENT(IN) :: group
    !! group in the HDF5 file where the field is written
  END SUBROUTINE obj_Export
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Import@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-31
! summary: Imports the matrix field from an HDF5 file.
!
! This routine reads the parent matrix field from `group`.
! It then builds the LIS matrix from the CSR data, as
! [[BlockMatrixFieldLis_:Initiate1]] does.
!
! The FEDOF arguments tell the field which degrees of freedom to use.
! The column arguments default to the matching row arguments. See
! [[BlockMatrixField_:obj_Import]] for the rules.
!
! If the file holds the Dirichlet state, the routine also makes the LIS
! submatrix of `obj`.
!
! Changes:
!   - 2026-12-20: Call the `Import` method of [[BlockMatrixField_]],
!     which gives one FEDOF per physical variable. Make the LIS submatrix
!     (easifem/classes#1307).
!
! @note
! `obj` must not be initiated. Start LIS with `LisOmpEngine_%Initiate`
! before you call this routine.
! @endnote
!
! Examples
!
! - [test 1](|classes|BlockMatrixFieldLis/examples/Export_test_1.F90)
!   export and import back
! - [test 2](|classes|BlockMatrixFieldLis/examples/Export_test_2.F90)
!   after the Dirichlet boundary condition
!
! See also: [[BlockMatrixFieldLis_:Export]]

INTERFACE
  MODULE SUBROUTINE obj_Import(obj, hdf5, group, rowFedof, rowFedofs, &
                               rowGeoFedof, rowGeoFedofs, colFedof, &
                               colFedofs, colGeoFedof, colGeoFedofs)
    CLASS(BlockMatrixFieldLis_), INTENT(INOUT) :: obj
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
    !! FEDOF of the columns, default is rowFedof
    TYPE(FEDOFPointer_), OPTIONAL, INTENT(IN) :: colFedofs(:)
    !! FEDOF of the columns, default is rowFedofs
    CLASS(FEDOF_), OPTIONAL, TARGET, INTENT(IN) :: colGeoFedof
    !! geometric FEDOF of the columns, default is rowGeoFedof
    TYPE(FEDOFPointer_), OPTIONAL, INTENT(IN) :: colGeoFedofs(:)
    !! geometric FEDOF of the columns, default is rowGeoFedofs
  END SUBROUTINE obj_Import
END INTERFACE

!----------------------------------------------------------------------------
!                                                     Matvec@MatVecMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-18
! summary: Matrix vector multiplication with LIS node fields
!
! This routine computes `y = scale * A x` with the LIS matrix.
! If `isTranspose` is true, it uses `A^T` instead of `A`.
! If `addContribution` is true, it adds the product to `y`:
! `y = y + scale * A x`.
!
! `x` and `y` are node fields with a LIS engine. Initiate both before
! the call. The routine uses their LIS vectors.
!
! @warning
! Do not use `isTranspose` with a rectangle matrix.
! LIS treats the matrix as square in the transpose product.
! It writes `nrow` entries into `y`, which has `ncol` entries.
! This gives wrong values or overwrites memory.
! In debug mode the routine raises an error instead.
! The product `y = A x` works for a rectangle matrix.
! @endwarning
!
! Changes:
!   - 2026-12-20: Without `addContribution`, the routine now multiplies
!     the product by `scale` (easifem/classes#1305).
!   - 2026-12-20: Raise an error in debug mode for `isTranspose` with a
!     rectangle matrix.
!
! Formula:
!   $$ y = \alpha y + s \, \mathrm{op}(A) x $$
!   where alpha is 1 when `addContribution` is true and 0 otherwise.
!
! Examples
!
! - [test 1](|classes|BlockMatrixFieldLis/examples/Matvec_test_1.F90)
! - [test 2](|classes|BlockMatrixFieldLis/examples/Initiate_test_2.F90)
!   with a rectangle matrix
!
! See also: [[MatrixField_:obj_Matvec2]]

INTERFACE
  MODULE SUBROUTINE obj_Matvec2( &
    obj, x, y, isTranspose, addContribution, scale)
    CLASS(BlockMatrixFieldLis_), INTENT(IN) :: obj
    !! LIS block matrix field A
    CLASS(AbstractNodeField_), INTENT(IN) :: x
    !! input LIS node field in y = A x
    CLASS(AbstractNodeField_), INTENT(INOUT) :: y
    !! output LIS node field in y = A x, initiated by the caller
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isTranspose
    !! if true, use the transpose of A; default false;
    !! not allowed for a rectangle matrix
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add scale * A x to y; default false
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale of the product; default 1
  END SUBROUTINE obj_Matvec2
END INTERFACE

!----------------------------------------------------------------------------
!                                                 ApplyDirichletBC@DBCMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Apply the Dirichlet boundary condition to the matrix
!
! This routine applies the Dirichlet boundary condition to the
! [[BlockMatrixField_]] part of `obj`. See
! [[MatrixField_:obj_ApplyDirichletBC1]] for the rules.
!
! If `dbcPtrs` is present, the routine also makes a LIS matrix for the
! submatrix `submat`. It shares `submat%A` and uses the zero-based
! arrays `submat_lis_ia` and `submat_lis_ja`.
! The routine first frees the LIS submatrix of an earlier call.
! If `dbcPtrs` is absent, the routine keeps the current LIS submatrix.
! It still sees the new values, because the parent routine refills
! `submat%A` in place.
!
! @note
! Use this routine only for a square matrix. In debug mode the parent
! routine raises an error for a rectangle matrix.
! @endnote
!
! Examples
!
! - [test 1](|classes|BlockMatrixFieldLis/examples/ApplyDirichletBC_test_1.F90)
!
! See also: [[obj_ApplyDirichletBCToRHS]]

INTERFACE
  MODULE SUBROUTINE obj_ApplyDirichletBC1(obj, dbcPtrs)
    CLASS(BlockMatrixFieldLis_), INTENT(INOUT) :: obj
    !! LIS block matrix field
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: dbcPtrs(:)
    !! Dirichlet degrees of freedom, row (column) numbers of mat;
    !! default is the stored `dbcPtrs`
  END SUBROUTINE obj_ApplyDirichletBC1
END INTERFACE

!----------------------------------------------------------------------------
!                                            ApplyDirichletBCtoRHS@DBCMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Apply the Dirichlet boundary condition to a rhs
!
! This routine computes `y = scale * S x`.
! `S` is the LIS submatrix of the Dirichlet columns.
! [[obj_ApplyDirichletBC1]] makes it.
! If `isTranspose` is true, it uses `S^T` instead of `S`.
! If `addContribution` is true, it adds the product to `y`:
! `y = y + scale * S x`.
!
! With `x` the field of prescribed values and `scale = -1`, this is the
! rhs correction `-A(:, dbc) u_dbc`.
!
! `x` and `y` are node fields with a LIS engine. Initiate both before
! the call.
!
! @note
! Use this routine only for a square matrix, see
! [[obj_ApplyDirichletBC1]].
! @endnote
!
! Examples
!
! - [test 1](|classes|BlockMatrixFieldLis/examples/ApplyDirichletBC_test_1.F90)
!
! See also: [[obj_ApplyDirichletBC1]]

INTERFACE
  MODULE SUBROUTINE obj_ApplyDirichletBCToRHS( &
    obj, x, y, isTranspose, scale, addContribution)
    CLASS(BlockMatrixFieldLis_), INTENT(INOUT) :: obj
    !! LIS block matrix field
    CLASS(AbstractNodeField_), INTENT(IN) :: x
    !! LIS node field of the prescribed values
    CLASS(AbstractNodeField_), INTENT(INOUT) :: y
    !! LIS node field of the rhs
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isTranspose
    !! if true, use the transpose of S; default false
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale of the product S x; default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add scale * S x to y; default false
  END SUBROUTINE obj_ApplyDirichletBCToRHS
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE BlockMatrixFieldLis_Class

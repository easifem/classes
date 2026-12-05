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

MODULE MatrixFieldLis_Class
USE AbstractField_Class, ONLY: AbstractField_
USE AbstractMatrixField_Class, ONLY: AbstractMatrixField_
USE AbstractNodeField_Class, ONLY: AbstractNodeField_
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDOF_Class, ONLY: FEDOFPointer_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE MatrixField_Class, ONLY: MatrixField_
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
USE TimeFEDOF_Class, ONLY: TimeFEDOFPointer_
IMPLICIT NONE
PRIVATE

PUBLIC :: MatrixFieldLis_
PUBLIC :: MatrixFieldLisDeallocate

CHARACTER(*), PRIVATE, PARAMETER :: modName = "MatrixFieldLis_Class"

!----------------------------------------------------------------------------
!                                                           MatrixFieldLis_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-15
! summary: Finite element matrix field that uses the LIS library
!
! `MatrixFieldLis_` is a [[MatrixField_]] with a LIS matrix.
! It stores the matrix in the CSR format of [[MatrixField_]].
! The LIS matrix uses the same value array `mat%A`, without a copy.
! The `Set` methods of [[MatrixField_]] also change the LIS matrix.
!
! LIS uses zero-based indices.
! The components `lis_ia` and `lis_ja` hold the CSR row pointers and
! column indices minus one.
! The LIS pointer of the matrix is `lis_ptr` of [[AbstractField_]].
!
! [[obj_ApplyDirichletBC1]] makes a second LIS matrix for the Dirichlet
! submatrix `submat`.
! Its arrays are `submat_lis_ia`, `submat_lis_ja` and `submat_lis_ptr`.
!
! @note
! Start the LIS library with `LisOmpEngine_%Initiate` before you
! initiate a `MatrixFieldLis_`.
! Use node fields with a LIS engine, for example `ScalarFieldLis_`.
! @endnote
!
! See also: [[MatrixField_]], [[AbstractMatrixField_]]

TYPE, EXTENDS(MatrixField_) :: MatrixFieldLis_
  INTEGER(I4B), ALLOCATABLE :: lis_ia(:), submat_lis_ia(:)
  !! zero-based CSR row pointers of `mat` (`lis_ia`) and `submat`
  !! (`submat_lis_ia`)
  INTEGER(I4B), ALLOCATABLE :: lis_ja(:), submat_lis_ja(:)
  !! zero-based CSR column indices of `mat` (`lis_ja`) and `submat`
  !! (`submat_lis_ja`)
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
  !! Deallocate the field
  FINAL :: obj_Final
  !! Deallocate the field

  ! @IOMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the field
  PROCEDURE, PUBLIC, PASS(obj) :: IMPORT => obj_Import
  !! Import from an HDF5 file
  PROCEDURE, PUBLIC, PASS(obj) :: Export => obj_Export
  !! Export to an HDF5 file

  ! @MatvecMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Matvec2 => obj_Matvec2
  !! Matrix vector multiplication with LIS node fields

  ! @DBCMethods
  PROCEDURE, PUBLIC, PASS(obj) :: ApplyDirichletBC1 => obj_ApplyDirichletBC1
  !! Apply the Dirichlet boundary condition to the matrix
  PROCEDURE, PUBLIC, PASS(obj) :: ApplyDirichletBCtoRHS => &
    obj_ApplyDirichletBCToRHS
  !! Apply the Dirichlet boundary condition to a rhs
  PROCEDURE, PUBLIC, PASS(obj) :: GetDirichletBCSubMat => &
    obj_GetDirichletBCSubMat
  !! Get the submatrix of the Dirichlet columns
END TYPE MatrixFieldLis_

!----------------------------------------------------------------------------
!                                                   Final@ConstructorMethods
!----------------------------------------------------------------------------
!> author: Vikas Sharma, Ph. D.
! date: 2023-03-30
! summary: Finalizer of a LIS matrix field
!
! This finalizer calls [[obj_Deallocate]].
!
! See also: [[obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(MatrixFieldLis_), INTENT(INOUT) :: obj
    !! LIS matrix field
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-30
! summary: Initiate a LIS matrix field from a node field or a matrix field
!
! This routine initiates `obj` from `obj2`. Then it makes the LIS matrix.
!
! 1. It initiates the [[MatrixField_]] part of `obj` from `obj2`.
!    See [[MatrixField_:obj_Initiate1]] for the rules.
! 2. It creates a LIS matrix with `local_n` rows on this process and
!    `global_n` rows in total.
! 3. It stores the zero-based CSR arrays in `lis_ia` and `lis_ja`.
! 4. It gives these arrays and `mat%A` to the LIS matrix and assembles
!    it.
! 5. It reads back the sizes and the row range `is`, `ie` from LIS.
! 6. If `obj2` is a matrix field with the Dirichlet submatrix, it also
!    makes the LIS submatrix of `obj`.
!
! The LIS matrix shares `mat%A`. Later changes of the values by `Set`
! also apply to the LIS matrix.
!
! Changes:
!   - 2026-12-04: Make the LIS submatrix when the copy has the
!     Dirichlet submatrix (easifem/classes#703).
!
! Examples
!
! - [test 1](|classes|MatrixFieldLis/examples/Initiate_test_1.F90)
! - [test 3](|classes|MatrixFieldLis/examples/Initiate_test_3.F90)
!   by copying after the Dirichlet boundary condition
!
! See also: [[obj_Deallocate]], [[MatrixField_]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate1( &
    obj, obj2, copyFull, copyStructure, usePointer)
    CLASS(MatrixFieldLis_), INTENT(INOUT) :: obj
    !! LIS matrix field to initiate
    CLASS(AbstractField_), INTENT(INOUT) :: obj2
    !! initiated node field or matrix field
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: copyFull
    !! passed to the Initiate method of `MatrixField_`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: copyStructure
    !! passed to the Initiate method of `MatrixField_`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: usePointer
    !! passed to the Initiate method of `MatrixField_`
  END SUBROUTINE obj_Initiate1
END INTERFACE

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-04
! summary: Initiate a LIS matrix field from a row and a column node field
!
! This routine makes the matrix `A` of `y = A x`.
! `y = rowObj` and `x = colObj` are LIS node fields.
! `A` has `rowObj%SIZE()` rows and `colObj%SIZE()` columns.
! It can be a rectangle matrix.
!
! 1. It initiates the [[MatrixField_]] part of `obj`.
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
! - [test 2](|classes|MatrixFieldLis/examples/Initiate_test_2.F90)
!
! See also: [[obj_Initiate1]], [[obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate2(obj, rowObj, colObj)
    CLASS(MatrixFieldLis_), INTENT(INOUT) :: obj
    !! LIS matrix field A of y = A x
    CLASS(AbstractNodeField_), INTENT(INOUT) :: rowObj
    !! LIS node field y; gives the rows of obj
    CLASS(AbstractNodeField_), INTENT(INOUT) :: colObj
    !! LIS node field x; gives the columns, the name and the engine
  END SUBROUTINE obj_Initiate2
END INTERFACE

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-30
! summary: Deallocate a LIS matrix field
!
! This routine frees the LIS matrix and, if it exists, the LIS
! submatrix.
! It deallocates the zero-based index arrays and resets the submatrix
! data.
! Then it deallocates the [[MatrixField_]] part of `obj`.
!
! Examples
!
! - [test 1](|classes|MatrixFieldLis/examples/Initiate_test_1.F90)
!
! See also: [[obj_Initiate1]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(MatrixFieldLis_), INTENT(INOUT) :: obj
    !! LIS matrix field
  END SUBROUTINE obj_Deallocate
END INTERFACE

INTERFACE MatrixFieldLisDeallocate
  MODULE PROCEDURE obj_Deallocate
END INTERFACE MatrixFieldLisDeallocate

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-30
! summary: Display the content of a LIS matrix field
!
! This routine displays the content of the [[MatrixField_]] part.
! Then it displays `lis_ia` and `lis_ja` if they are allocated.
!
! See also: [[MatrixField_]]

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitNo)
    CLASS(MatrixFieldLis_), INTENT(INOUT) :: obj
    !! LIS matrix field
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before the content
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit number, default is stdout
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Import@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-30
! summary: Import a LIS matrix field from an HDF5 file
!
! This routine reads the [[MatrixField_]] part of `obj` from the group
! `group`. See [[MatrixField_:obj_Import]] for the layout.
! Then it makes the LIS matrix in the same way as [[obj_Initiate1]].
!
! If the file holds the Dirichlet state, the routine also makes the
! LIS submatrix of `obj`.
!
! The datasets `group/lis_ia` and `group/lis_ja` are not read.
! The routine computes these arrays again from the CSR matrix.
!
! Changes:
!   - 2026-12-05: Make the LIS submatrix when the Dirichlet state is
!     imported (easifem/classes#708).
!
! Examples
!
! - [test 1](|classes|MatrixFieldLis/examples/Export_test_1.F90)
! - [test 2](|classes|MatrixFieldLis/examples/Export_test_2.F90)
!   after the Dirichlet boundary condition
!
! See also: [[obj_Export]]

INTERFACE
  MODULE SUBROUTINE obj_Import(obj, hdf5, group, rowFedof, rowFedofs, &
                               rowGeoFedof, rowGeoFedofs, colFedof, &
                               colFedofs, colGeoFedof, colGeoFedofs)
    CLASS(MatrixFieldLis_), INTENT(INOUT) :: obj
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
!                                                            Export@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-30
! summary: Export a LIS matrix field to an HDF5 file
!
! This routine writes the [[MatrixField_]] part of `obj` to the group
! `group`. See [[MatrixField_:obj_Export]] for the layout.
! Then it writes `lis_ia` to `group/lis_ia` and `lis_ja` to
! `group/lis_ja`, if they are allocated.
!
! Examples
!
! - [test 1](|classes|MatrixFieldLis/examples/Export_test_1.F90)
! - [test 2](|classes|MatrixFieldLis/examples/Export_test_2.F90)
!   after the Dirichlet boundary condition
!
! See also: [[obj_Import]]

INTERFACE
  MODULE SUBROUTINE obj_Export(obj, hdf5, group)
    CLASS(MatrixFieldLis_), INTENT(INOUT) :: obj
    !! LIS matrix field
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file open in write mode
    CHARACTER(*), INTENT(IN) :: group
    !! group of the matrix field in the HDF5 file
  END SUBROUTINE obj_Export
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
!   - 2026-12-04: Without `addContribution`, the routine now multiplies
!     the product by `scale`, as in [[MatrixField_]].
!   - 2026-12-04: Raise an error in debug mode for `isTranspose` with a
!     rectangle matrix.
!
! Formula:
!   $$ y = \alpha y + s \, \mathrm{op}(A) x $$
!   where alpha is 1 when `addContribution` is true and 0 otherwise.
!
! Examples
!
! - [test 1](|classes|MatrixFieldLis/examples/Matvec_test_1.F90)
! - [test 2](|classes|MatrixFieldLis/examples/Initiate_test_2.F90)
!   with a rectangle matrix
!
! See also: [[MatrixField_:obj_Matvec2]]

INTERFACE
  MODULE SUBROUTINE obj_Matvec2( &
    obj, x, y, isTranspose, addContribution, scale)
    CLASS(MatrixFieldLis_), INTENT(IN) :: obj
    !! LIS matrix field A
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
! date: 2023-12-14
! summary: Apply the Dirichlet boundary condition to the matrix
!
! This routine applies the Dirichlet boundary condition to the
! [[MatrixField_]] part of `obj`. See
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
! Changes:
!   - 2026-12-04: Free the LIS submatrix of an earlier call before
!     making a new one.
!
! Examples
!
! - [test 1](|classes|MatrixFieldLis/examples/ApplyDirichletBC_test_1.F90)
!
! See also: [[obj_ApplyDirichletBCToRHS]]

INTERFACE
  MODULE SUBROUTINE obj_ApplyDirichletBC1(obj, dbcPtrs)
    CLASS(MatrixFieldLis_), INTENT(INOUT) :: obj
    !! LIS matrix field
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: dbcPtrs(:)
    !! Dirichlet degrees of freedom, row (column) numbers of mat;
    !! default is the stored `dbcPtrs`
  END SUBROUTINE obj_ApplyDirichletBC1
END INTERFACE

!----------------------------------------------------------------------------
!                                            ApplyDirichletBCtoRHS@DBCMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-14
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
! Changes:
!   - 2026-12-04: Without `addContribution`, the routine now uses `S`
!     instead of the full matrix, and multiplies by `scale`.
!     It now uses `isTranspose`.
!
! Examples
!
! - [test 1](|classes|MatrixFieldLis/examples/ApplyDirichletBC_test_1.F90)
!
! See also: [[obj_ApplyDirichletBC1]]

INTERFACE
  MODULE SUBROUTINE obj_ApplyDirichletBCToRHS( &
    obj, x, y, isTranspose, scale, addContribution)
    CLASS(MatrixFieldLis_), INTENT(INOUT) :: obj
    !! LIS matrix field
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
!                                            GetDirichletBCSubMat@DBCMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-14
! summary: Get the submatrix of the Dirichlet columns
!
! This routine is under development. It raises a "[WIP ERROR]" in
! debug mode.
!
! See also: [[obj_ApplyDirichletBC1]]

INTERFACE
  MODULE SUBROUTINE obj_GetDirichletBCSubMat(obj, submat)
    CLASS(MatrixFieldLis_), INTENT(INOUT) :: obj
    !! LIS matrix field
    CLASS(AbstractMatrixField_), INTENT(INOUT) :: submat
    !! submatrix of the Dirichlet columns
  END SUBROUTINE obj_GetDirichletBCSubMat
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE MatrixFieldLis_Class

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
USE AbstractMatrixField_Class, ONLY: AbstractMatrixField_
USE AbstractNodeField_Class, ONLY: AbstractNodeField_
USE BlockMatrixField_Class, ONLY: BlockMatrixField_
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDOF_Class, ONLY: FEDOFPointer_
USE FPL, ONLY: ParameterList_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
USE TimeFEDOF_Class, ONLY: TimeFEDOFPointer_
IMPLICIT NONE
PRIVATE

PUBLIC :: BlockMatrixFieldLis_

CHARACTER(*), PARAMETER :: modName = "BlockMatrixFieldLis_Class"

!----------------------------------------------------------------------------
!                                                          BlockMatrixField_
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
!
! See also: [[BlockMatrixField_]]

TYPE, EXTENDS(BlockMatrixField_) :: BlockMatrixFieldLis_
  INTEGER(I4B), ALLOCATABLE :: lis_ia(:)
  !! zero-based CSR row pointers given to LIS
  INTEGER(I4B), ALLOCATABLE :: lis_ja(:)
  !! zero-based CSR column indices given to LIS

CONTAINS
  ! @ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate1 => obj_Initiate1
  !! Initiate by copying another matrix field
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
! 1. Initiate the [[MatrixField_]] part of `obj` from `obj2`.
!    See [[MatrixField_:obj_Initiate1]] for the rules.
! 2. Create a LIS matrix of the same size.
! 3. Fill the LIS matrix with the CSR data of `obj`, using zero-based
!    indices stored in `lis_ia` and `lis_ja`.
! 4. Assemble the LIS matrix and read back its size and row range.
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
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-30
! summary: Frees the LIS matrix and the data of the matrix field.
!
! This routine does the following.
!
! 1. Unset and destroy the LIS matrix.
! 2. Deallocate `lis_ia` and `lis_ja`.
! 3. Deallocate the data of the parent matrix field.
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
! The column arguments default to the matching row arguments.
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
! summary: Multiplies the matrix field with a vector, `y = A x`.
!
! This routine uses the LIS matrix of `obj`. The vectors `x` and `y`
! must be LIS node fields, such as `ScalarFieldLis_`.
! The caller must initiate `y` before the call.
! It must have the same length as `x`.
!
! If `isTranspose` is `.TRUE.`, the routine computes `y = A^T x`.
!
! If `addContribution` is `.TRUE.`, it adds `scale * A x` to `y`.
! Otherwise it overwrites `y`.
!
! @note
! `scale` has an effect only when `addContribution` is `.TRUE.`.
! @endnote
!
! Examples
!
! - [test 1](|classes|BlockMatrixFieldLis/examples/Matvec_test_1.F90)
!   with transpose, `addContribution` and `scale`

INTERFACE
  MODULE SUBROUTINE obj_Matvec2(obj, x, y, isTranspose, &
                                addContribution, scale)
    CLASS(BlockMatrixFieldLis_), INTENT(IN) :: obj
    !! the matrix field `A`
    CLASS(AbstractNodeField_), INTENT(IN) :: x
    !! input vector
    CLASS(AbstractNodeField_), INTENT(INOUT) :: y
    !! output vector
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isTranspose
    !! use the transpose of `A`, default is `.FALSE.`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! add to `y` instead of overwriting it, default is `.FALSE.`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! factor for the added product, default is 1; used only when
    !! `addContribution` is `.TRUE.`
  END SUBROUTINE obj_Matvec2
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE BlockMatrixFieldLis_Class

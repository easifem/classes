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
! summary: Native serial block finite element matrix field
!
! This module defines [[BlockMatrixField_]].
! It is a [[MatrixField_]] whose rows and columns can belong to several
! physical variables, each with its own FEDOF.
! It uses the `NATIVE_SERIAL` engine.
! It stores the matrix in the `DOF_FMT` storage format.

MODULE BlockMatrixField_Class
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDOF_Class, ONLY: FEDOFPointer_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE MatrixField_Class, ONLY: MatrixField_
IMPLICIT NONE
PRIVATE

PUBLIC :: BlockMatrixField_

!----------------------------------------------------------------------------
!                                                          BlockMatrixField_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-15
! summary: Native serial block finite element matrix
!
! [[BlockMatrixField_]] extends [[MatrixField_]] and adds no components.
! It uses the components of [[AbstractMatrixField_]].
! These include `rowFedofs` and `colFedofs`, which hold one FEDOF pointer
! per physical variable.
!
! At present you create a [[BlockMatrixField_]] with the `Initiate`
! method of [[MatrixField_]].
! The input is a node field or another matrix field.
! This gives one physical variable.
! The constructors for several physical variables, which took a
! `ParameterList_`, are removed.
! Every method except `Import` comes from [[MatrixField_]].
!
! Examples
!
! - [test 1](|classes|BlockMatrixField/examples/Initiate_test_1.F90)
!
! See also: [[MatrixField_]], [[AbstractMatrixField_]]

TYPE, EXTENDS(MatrixField_) :: BlockMatrixField_
CONTAINS
  FINAL :: obj_Final
  !! Finalizer, deallocate the field

  !@IOMethods
  PROCEDURE, PUBLIC, PASS(obj) :: IMPORT => obj_Import
  !! Import from an HDF5 file
END TYPE BlockMatrixField_

!----------------------------------------------------------------------------
!                                                   Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-16
! summary: Finalizer of a block matrix field
!
! The compiler calls this finalizer when `obj` goes out of scope.
! It frees the field with the `DEALLOCATE` method of [[MatrixField_]].
!
! See also: [[MatrixField_:obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(BlockMatrixField_), INTENT(INOUT) :: obj
    !! block matrix field to free
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Import@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-16
! summary: Import a block matrix field from an HDF5 file
!
! This routine reads a matrix field from an HDF5 file.
! The field must have been written by the `Export` method of
! [[MatrixField_]].
! The file must be open in read mode.
!
! `obj` must not be initiated.
! You must give `rowFedof` or `rowFedofs`.
!
! The routine does the following steps.
!
! 1. It reads the number of physical variables of the rows and the
!    columns from `group/tPhysicalVarNames`. For a rectangle matrix it
!    reads them from `group/ivar` and `group/jvar`.
! 2. It makes one row and one column FEDOF pointer per physical
!    variable.
! 3. It calls the `Import` method of [[MatrixField_]]. This reads the
!    header, the CSR matrix, the Dirichlet state and the preconditioner.
!
! If you give `rowFedof`, the routine uses it for every physical
! variable. The same holds for `colFedof`.
! If you give an array such as `rowFedofs`, it needs one pointer per
! physical variable.
!
! A column argument that you leave out takes the value of the matching
! row argument. This gives a square matrix.
!
! @note
! `group/mat` must exist in the file. A file without it cannot be
! imported yet.
! @endnote
!
! Changes:
!   - 2026-11-10: Keep the name, engine and fieldType read by
!     AbstractFieldImport. Allocate fedofs only when fedofs is absent.
!     Remove the unused reads of spaceCompo and timeCompo.
!   - 2026-11-11: Set rowFedofs and colFedofs (square matrix), one
!     pointer per physical variable. The arguments are rowFedof(s),
!     rowGeoFedof(s), colFedof(s) and colGeoFedof(s) instead of
!     fedof(s), geofedof(s) and timefedof(s).
!   - 2026-12-20: Call the `Import` method of [[MatrixField_]], which
!     also reads the Dirichlet state (easifem/classes#1531).
!   - 2026-12-20: Import a rectangle matrix. The columns have their own
!     number of physical variables (easifem/classes#1532).
!
! Examples
!
! - [test 1](|classes|BlockMatrixField/examples/Import_test_1.F90)
!   with one FEDOF for all variables, and one pointer per variable
! - [test 2](|classes|BlockMatrixField/examples/Import_test_2.F90)
!   with explicit column FEDOFs, and an export and import round trip
! - [test 3](|classes|BlockMatrixField/examples/Import_test_3.F90)
!   after the Dirichlet boundary condition, and a rectangle matrix
!
! See also: [[MatrixField_:obj_Export]], [[MatrixField_:obj_Import]]

INTERFACE
  MODULE SUBROUTINE obj_Import(obj, hdf5, group, rowFedof, rowFedofs, &
                               rowGeoFedof, rowGeoFedofs, colFedof, &
                               colFedofs, colGeoFedof, colGeoFedofs)
    CLASS(BlockMatrixField_), INTENT(INOUT) :: obj
    !! matrix field, must not be initiated
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file open in read mode
    CHARACTER(*), INTENT(IN) :: group
    !! group of the matrix field in the HDF5 file
    CLASS(FEDOF_), OPTIONAL, TARGET, INTENT(IN) :: rowFedof
    !! FEDOF of the rows, used for every physical variable
    TYPE(FEDOFPointer_), OPTIONAL, INTENT(IN) :: rowFedofs(:)
    !! FEDOF of the rows, one pointer for each physical variable
    CLASS(FEDOF_), OPTIONAL, TARGET, INTENT(IN) :: rowGeoFedof
    !! geometric FEDOF of the rows
    TYPE(FEDOFPointer_), OPTIONAL, INTENT(IN) :: rowGeoFedofs(:)
    !! geometric FEDOF of the rows, one pointer for each physical variable
    CLASS(FEDOF_), OPTIONAL, TARGET, INTENT(IN) :: colFedof
    !! FEDOF of the columns, used for every physical variable.
    !! Default is `rowFedof`.
    TYPE(FEDOFPointer_), OPTIONAL, INTENT(IN) :: colFedofs(:)
    !! FEDOF of the columns, one pointer for each physical variable.
    !! Default is `rowFedofs`.
    CLASS(FEDOF_), OPTIONAL, TARGET, INTENT(IN) :: colGeoFedof
    !! geometric FEDOF of the columns. Default is `rowGeoFedof`.
    TYPE(FEDOFPointer_), OPTIONAL, INTENT(IN) :: colGeoFedofs(:)
    !! geometric FEDOF of the columns, one pointer for each physical
    !! variable. Default is `rowGeoFedofs`.
  END SUBROUTINE obj_Import
END INTERFACE

END MODULE BlockMatrixField_Class

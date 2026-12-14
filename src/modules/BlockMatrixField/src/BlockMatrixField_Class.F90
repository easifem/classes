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
USE AbstractField_Class, ONLY: AbstractField_
USE AbstractMatrixField_Class, ONLY: AbstractMatrixField_
USE AbstractNodeField_Class, ONLY: AbstractNodeField_
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDOF_Class, ONLY: FEDOFPointer_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DOF_FMT
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE MatrixField_Class, ONLY: MatrixField_
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
USE TimeFEDOF_Class, ONLY: TimeFEDOFPointer_
IMPLICIT NONE
PRIVATE

PUBLIC :: BlockMatrixField_

INTEGER(I4B), PARAMETER :: mystorageformat = DOF_FMT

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
!                                SetBlockMatrixFieldParam@ConstructorMethods
!----------------------------------------------------------------------------

! Removed API, kept for reference: SetBlockMatrixFieldParam set the
! parameters of a ParameterList_ for creating a BlockMatrixField_ with
! several physical variables. The sizes of physicalVarNames, spaceCompo
! and timeCompo were the same.

! INTERFACE
!   MODULE SUBROUTINE SetBlockMatrixFieldParam( &
!     param, name, matrixProp, physicalVarNames, spaceCompo, timeCompo, &
!     engine, fieldType, comm, local_n, global_n)
!     TYPE(ParameterList_), INTENT(INOUT) :: param
!     !! Options to create [[BlockMatrixField_]] will be stored in this
!     CHARACTER(*), INTENT(IN) :: name
!     !! Name of the matrix field
!     CHARACTER(*), INTENT(IN) :: matrixProp
!     !! Matrix property, "SYM" or "UNSYM"
!     CHARACTER(*), INTENT(IN) :: physicalVarNames(:)
!     !! Name of physical variables
!     INTEGER(I4B), INTENT(IN) :: spaceCompo(:)
!     !! Number of space-components in each physicalVarNames, see [[DOF_]]
!     INTEGER(I4B), INTENT(IN) :: timeCompo(:)
!     !! Number of time-components in each physicalVarNames, see [[DOF_]]
!     CHARACTER(*), INTENT(IN) :: engine
!     !! engine
!     INTEGER(I4B), OPTIONAL, INTENT(IN) :: fieldType
!     !! fieldType can be following
!     !! FIELD_TYPE_NORMAL <-- DEFAULT
!     !! FIELD_TYPE_CONSTANT
!     !! FIELD_TYPE_CONSTANT_SPACE
!     !! FIELD_TYPE_CONSTANT_TIME
!     INTEGER(I4B), OPTIONAL, INTENT(IN) :: comm
!     INTEGER(I4B), OPTIONAL, INTENT(IN) :: local_n
!     INTEGER(I4B), OPTIONAL, INTENT(IN) :: global_n
!   END SUBROUTINE SetBlockMatrixFieldParam
! END INTERFACE

!----------------------------------------------------------------------------
!                       SetBlockMatrixFieldPrecondParam@sConstructorMethods
!----------------------------------------------------------------------------

! Removed API, kept for reference: SetBlockMatrixFieldPrecondParam set
! the parameters of a ParameterList_ for the preconditioner.

! INTERFACE
!   MODULE SUBROUTINE SetBlockMatrixFieldPrecondParam( &
!     param, name, engine, lfil, mbloc, droptol, permtol, alpha, comm, &
!     local_n, global_n)
!     TYPE(ParameterList_), INTENT(INOUT) :: param
!     !! Options to create precondition of [[BlockMatrixField_]]
!     INTEGER(I4B), INTENT(IN) :: name
!     !! Name of precondition
!     CHARACTER(*), INTENT(IN) :: engine
!     !! engine
!     INTEGER(I4B), OPTIONAL, INTENT(IN) :: lfil
!     INTEGER(I4B), OPTIONAL, INTENT(IN) :: mbloc
!     REAL(DFP), OPTIONAL, INTENT(IN) :: droptol
!     !! Droptoleranace
!     REAL(DFP), OPTIONAL, INTENT(IN) :: permtol
!     !! permutation tolerance
!     REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
!     INTEGER(I4B), OPTIONAL, INTENT(IN) :: comm
!     INTEGER(I4B), OPTIONAL, INTENT(IN) :: local_n
!     INTEGER(I4B), OPTIONAL, INTENT(IN) :: global_n
!   END SUBROUTINE SetBlockMatrixFieldPrecondParam
! END INTERFACE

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
! 1. It reads the data of [[AbstractField_]] from `group`. This is the
!    name, engine, field type, communicator and sizes.
! 2. It reads the matrix property and the rectangle flag from `group`.
! 3. It reads the number of physical variables from
!    `group/tPhysicalVarNames`.
! 4. It sets the row and column FEDOF pointers of `obj`.
! 5. It reads the CSR matrix from `group/mat`.
! 6. It reads the preconditioner from `group/pmat`, if that dataset
!    exists.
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
! @warning
! The routine does not read the Dirichlet state `IntR1/dbcPtrs` and
! `RealR1/submatA`. After the import, `IsSubmatInitiated` is false.
! It also needs `group/tPhysicalVarNames`, which the export of a
! rectangle matrix does not write.
! @endwarning
!
! Changes:
!   - 2026-11-10: Keep the name, engine and fieldType read by
!     AbstractFieldImport. Allocate fedofs only when fedofs is absent.
!     Remove the unused reads of spaceCompo and timeCompo.
!   - 2026-11-11: Set rowFedofs and colFedofs (square matrix), one
!     pointer per physical variable. The arguments are rowFedof(s),
!     rowGeoFedof(s), colFedof(s) and colGeoFedof(s) instead of
!     fedof(s), geofedof(s) and timefedof(s).
!
! Examples
!
! - [test 1](|classes|BlockMatrixField/examples/Import_test_1.F90)
!   with one FEDOF for all variables, and one pointer per variable
! - [test 2](|classes|BlockMatrixField/examples/Import_test_2.F90)
!   with explicit column FEDOFs, and an export and import round trip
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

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
! date: 2021-06-28
! summary: Block node field with the LIS engine
!
! This module defines `BlockNodeFieldLis_`, a block node field that
! stores its values in a LIS vector.
!
! The build includes this module only with `USE_LIS`.
! Without it, the stub `NO_BlockNodeFieldLis_Class.F90` is used.
!
! Changes:
! - 2026-11-16: Documentation of the current state (issue #653)
! - 2026-11-16: Set18 added to the Set generic (issue #654); `modName`
!   moved to the submodules (issue #655)
! - 2026-11-16: Initiate1, Initiate2 and DEALLOCATE create and destroy
!   the LIS vector (issue #653, step 1)
! - 2026-11-16: SetSingle, SetAll and SetMultiple1-5 write to the LIS
!   vector (issue #653, step 2)
! - 2026-11-16: GetSingle and GetMultiple1-4 read the LIS vector;
!   GetPointer returns NULL (issue #653, step 3)
! - 2026-11-16: BLAS methods call the LIS vector routines
!   (issue #653, step 4)

MODULE BlockNodeFieldLis_Class
USE AbstractField_Class, ONLY: AbstractField_
USE AbstractNodeField_Class, ONLY: AbstractNodeField_
USE BlockNodeField_Class, ONLY: BlockNodeField_
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDOF_Class, ONLY: FEDOFPointer_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
USE TimeFEDOF_Class, ONLY: TimeFEDOFPointer_

IMPLICIT NONE

PRIVATE

PUBLIC :: BlockNodeFieldLis_
PUBLIC :: BlockNodeFieldLisPointer_

!----------------------------------------------------------------------------
!                                                         BlockNodeFieldLis_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-06
! summary: Block node field with the LIS engine
!
! `BlockNodeFieldLis_` is a [[BlockNodeField_]] that keeps its values in
! a LIS vector, as [[ScalarFieldLis_]] does.
! The DOF data, the FEDOFs and the layout are the same as in
! [[BlockNodeField_]].
!
! The `Set`, `Get` and Dirichlet boundary condition methods of the
! parent work on this class.
! They reach the values through `SetSingle`, `SetAll`, `SetMultiple`,
! `GetSingle` and `GetMultiple`, which this class overrides.
!
! The component `realVec` is allocated but it is not kept up to date.
! `Display` and `Export` fill it from the LIS vector first.
! `GetPointer` is not available.
!
! To use a field:
!
! 1. Start the LIS library with `LisOmpEngine_%Initiate`.
! 2. Call `Initiate`, from arguments or by copying another node field.
!    This creates the LIS vector and sets the engine to `LIS_OMP`.
! 3. Work with the field.
! 4. Call `DEALLOCATE`, which destroys the LIS vector.
! 5. Stop the LIS library with `LisOmpEngine_%DEALLOCATE`.
!
! @note
! The BLAS methods are `AXPY`, `SCAL`, `COPY`, `Swap`, the norms,
! `DOT_PRODUCT`, `PMUL` and `Reciprocal`.
! Their field arguments must also use the LIS engine.
! To move values between engines, use `Set` with a field or
! `SetMultiple` with a field.
! @endnote
!
! @note
! `Import` is not implemented; in debug builds it raises an error.
! `Export` calls the `Export` of [[BlockNodeField_]], which is under
! development.
! @endnote
!
! See also: [[BlockNodeField_]], [[ScalarFieldLis_]]

TYPE, EXTENDS(BlockNodeField_) :: BlockNodeFieldLis_

CONTAINS
  PRIVATE

  ! CONSTRUCTOR:
  ! @ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate1 => obj_Initiate1
  !! Initiate by copying another node field, create the LIS vector
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate2 => obj_Initiate2
  !! Initiate from arguments, create the LIS vector
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Destroy the LIS vector and deallocate the data
  PROCEDURE, PUBLIC, PASS(obj) :: Size => obj_Size
  !! Returns the local size of the field
  FINAL :: obj_Final
  !! Finalizer

  ! IO:
  ! @IOMethods
  PROCEDURE, PUBLIC, PASS(obj) :: IMPORT => obj_Import
  !! Import from `HDF5File_`; not implemented
  PROCEDURE, PUBLIC, PASS(obj) :: Export => obj_Export
  !! Gather the LIS vector and export to `HDF5File_`
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Gather the LIS vector and display the content

  ! BLAS:
  ! @BlasMethods
  PROCEDURE, PUBLIC, PASS(obj) :: AXPY1 => obj_AXPY1
  !! obj = obj + scale * x
  PROCEDURE, PUBLIC, PASS(obj) :: AXPY2 => obj_AXPY2
  !! obj = obj + a1 * x1 + a2 * x2
  PROCEDURE, PUBLIC, PASS(obj) :: AXPY3 => obj_AXPY3
  !! obj = obj + a1 * x1 + a2 * x2 + a3 * x3
  PROCEDURE, PUBLIC, PASS(obj) :: SCAL => obj_SCAL
  !! obj = scale * obj
  PROCEDURE, PUBLIC, PASS(obj) :: COPY => obj_Copy
  !! obj = obj2
  PROCEDURE, PUBLIC, PASS(obj) :: Swap => obj_Swap
  !! Swap the values of obj and obj2
  PROCEDURE, PUBLIC, PASS(obj) :: Norm2 => obj_Norm2
  !! Returns the L2 norm
  PROCEDURE, PUBLIC, PASS(obj) :: Norm1 => obj_Norm1
  !! Returns the L1 norm
  PROCEDURE, PUBLIC, PASS(obj) :: Normi => obj_Normi
  !! Returns the infinity norm
  PROCEDURE, PUBLIC, PASS(obj) :: DOT_PRODUCT => obj_DOT_PRODUCT
  !! Dot product of obj and obj2
  PROCEDURE, PUBLIC, PASS(obj) :: PMUL => obj_PMUL
  !! obj = obj1 * obj2, entry by entry
  PROCEDURE, PUBLIC, PASS(obj) :: Reciprocal => obj_Reciprocal
  !! obj = 1 / obj, entry by entry

  ! SET:
  ! @SetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: SetSingle => obj_SetSingle
  !! Set or add one entry of the LIS vector
  PROCEDURE, PUBLIC, PASS(obj) :: SetAll => obj_SetAll
  !! Set or add one value to all entries of the LIS vector
  PROCEDURE, PUBLIC, PASS(obj) :: SetMultiple1 => obj_SetMultiple1
  !! Set or add entries given by indices
  PROCEDURE, PUBLIC, PASS(obj) :: SetMultiple2 => obj_SetMultiple2
  !! Set or add entries in a range from a vector
  PROCEDURE, PUBLIC, PASS(obj) :: SetMultiple3 => obj_SetMultiple3
  !! Set or add entries in a range from a range of a vector
  PROCEDURE, PUBLIC, PASS(obj) :: SetMultiple4 => obj_SetMultiple4
  !! Set or add one value to entries in a range
  PROCEDURE, PUBLIC, PASS(obj) :: SetMultiple5 => obj_SetMultiple5
  !! Set or add entries in a range from a range of another node field
  PROCEDURE, PASS(obj) :: Set18 => obj_Set18
  !! Set one DOF of ivar from another node field
  GENERIC, PUBLIC :: Set => Set18
  !! Adds Set18 to the Set generic of `BlockNodeField_`

  ! GET:
  ! @GetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: GetPointer => obj_GetPointer
  !! Not available, returns NULL
  PROCEDURE, PUBLIC, PASS(obj) :: GetSingle => obj_GetSingle
  !! Get one entry of the LIS vector
  PROCEDURE, PUBLIC, PASS(obj) :: GetMultiple1 => obj_GetMultiple1
  !! Get entries given by indices
  PROCEDURE, PUBLIC, PASS(obj) :: GetMultiple2 => obj_GetMultiple2
  !! Get entries in a range
  PROCEDURE, PUBLIC, PASS(obj) :: GetMultiple3 => obj_GetMultiple3
  !! Get entries in a range into a range of VALUE
  PROCEDURE, PUBLIC, PASS(obj) :: GetMultiple4 => obj_GetMultiple4
  !! Set or add scaled entries in a range to a range of VALUE

END TYPE BlockNodeFieldLis_

!----------------------------------------------------------------------------
!                                                  BlockNodeFieldLisPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-06
! summary: Pointer to a block node field with the LIS engine
!
! Holds a pointer to a [[BlockNodeFieldLis_]].
! Use it to build arrays of such fields.
!
! See also: [[BlockNodeFieldLis_]]

TYPE :: BlockNodeFieldLisPointer_
  CLASS(BlockNodeFieldLis_), POINTER :: ptr => NULL()
  !! pointer to the block node field, `NULL()` by default
END TYPE BlockNodeFieldLisPointer_

!----------------------------------------------------------------------------
!                                                    Final@ConstructorMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-06
! summary: Finalizer, deallocates the field
!
! Deallocates the field when the compiler finalizes it.
! It calls `obj%DEALLOCATE()`, which destroys the LIS vector.
!
! See also: [[obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(BlockNodeFieldLis_), INTENT(INOUT) :: obj
    !! block node field with the LIS engine
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-16
! summary: Initiate a LIS block node field by copying another node field
!
! Makes `obj` a copy of the node field `obj2`.
! The new field has its own LIS vector. `obj2` is not changed.
!
! 1. If `obj` is already initiated, it is deallocated first.
! 2. The data of `obj2` are copied into `obj`, as in
!    [[BlockNodeField_:obj_Initiate1]].
! 3. The engine of `obj` is set to `"LIS_OMP"`.
! 4. A LIS vector of size `local_n` (global size `global_n`) is created.
! 5. The values of `obj2` are copied into the LIS vector.
!
! If `obj2` is a `BlockNodeFieldLis_`, the values come from its LIS
! vector. If `obj2` is a native node field, they come from its array of
! values.
!
! Examples
!
! - [test 1](|classes|BlockNodeFieldLis/examples/Initiate_test_1.F90)
! - [test 2](|classes|BlockNodeFieldLis/examples/Initiate_test_2.F90)
!
! See also: [[obj_Initiate2]], [[obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate1(obj, obj2, copyFull, copyStructure, &
                                  usePointer)
    CLASS(BlockNodeFieldLis_), INTENT(INOUT) :: obj
    !! LIS block node field to be initiated
    CLASS(AbstractField_), INTENT(INOUT) :: obj2
    !! field to copy, a child of `AbstractNodeField_`
    !! (`BlockNodeFieldLis_` or a native `BlockNodeField_`)
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: copyFull
    !! passed on when the data of `obj2` are copied
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: copyStructure
    !! passed on when the data of `obj2` are copied
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: usePointer
    !! passed on when the data of `obj2` are copied
  END SUBROUTINE obj_Initiate1
END INTERFACE

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-16
! summary: Initiate a LIS block node field from arguments
!
! Initiates a block node field from a list of arguments.
! The field has one physical variable per entry of the argument lists.
!
! 1. If `obj` is already initiated, it is deallocated first.
! 2. The DOF data, the DOF object and the FEDOF pointers are set, as in
!    [[BlockNodeField_:obj_Initiate2]].
! 3. The engine is set to `"LIS_OMP"`.
! 4. A LIS vector of size `local_n` (global size `global_n`) is created.
!
! The values of the field are not set.
!
! @note
! The `engine` argument is ignored. The engine is always `"LIS_OMP"`.
! @endnote
!
! Examples
!
! - [test 1](|classes|BlockNodeFieldLis/examples/Initiate_test_1.F90)
!
! See also: [[obj_Initiate1]], [[obj_Deallocate]],
! [[BlockNodeField_:obj_Initiate2]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate2( &
    obj, name, engine, storageFMT, spaceCompo, isSpaceCompo, &
    isSpaceCompoScalar, timeCompo, isTimeCompo, isTimeCompoScalar, &
    tPhysicalVarNames, physicalVarNames, isPhysicalVarNames, &
    isPhysicalVarNamesScalar, tNodes, isTNodes, isTNodesScalar, &
    tSize, fedof, geofedof, fieldType, comm, local_n, global_n, timefedof)
    CLASS(BlockNodeFieldLis_), INTENT(INOUT) :: obj
    !! LIS block node field
    CHARACTER(*), INTENT(IN) :: name
    !! name of the field defined in [[AbstractField_]]
    CHARACTER(*), INTENT(IN) :: engine
    !! name of the engine; ignored, the engine is set to `"LIS_OMP"`
    INTEGER(I4B), INTENT(IN) :: storageFMT
    !! storage format, see [[FieldOpt_Class:TypeFieldOpt]]
    INTEGER(I4B), INTENT(IN) :: spaceCompo(:)
    !! space components, size `tPhysicalVarNames`
    LOGICAL(LGT), INTENT(IN) :: isSpaceCompo
    !! if true, `spaceCompo` is read
    LOGICAL(LGT), INTENT(IN) :: isSpaceCompoScalar
    !! if true, `spaceCompo` is a scalar and `spaceCompo(1)` is read
    INTEGER(I4B), INTENT(IN) :: timeCompo(:)
    !! time components, size `tPhysicalVarNames`
    LOGICAL(LGT), INTENT(IN) :: isTimeCompo
    !! if true, `timeCompo` is read
    LOGICAL(LGT), INTENT(IN) :: isTimeCompoScalar
    !! if true, `timeCompo` is a scalar and `timeCompo(1)` is read
    INTEGER(I4B), INTENT(IN) :: tPhysicalVarNames
    !! total number of physical variables
    CHARACTER(*), INTENT(IN) :: physicalVarNames(:)
    !! names of the physical variables, size `tPhysicalVarNames`
    LOGICAL(LGT), INTENT(IN) :: isPhysicalVarNames
    !! if true, `physicalVarNames` is read
    LOGICAL(LGT), INTENT(IN) :: isPhysicalVarNamesScalar
    !! if true, `physicalVarNames` is a scalar
    INTEGER(I4B), INTENT(IN)  :: tNodes(:)
    !! total number of nodes in each physical variable
    LOGICAL(LGT), INTENT(IN) :: isTNodes
    !! if true, `tNodes` is read
    LOGICAL(LGT), INTENT(IN) :: isTNodesScalar
    !! if true, `tNodes` is a scalar
    INTEGER(I4B), INTENT(IN) :: tSize
    !! total size of node field
    TYPE(FEDOFPointer_), INTENT(IN) :: fedof(:)
    !! FEDOF of each physical variable, size 1 (same FEDOF for all)
    !! or `tPhysicalVarNames`
    TYPE(FEDOFPointer_), INTENT(IN) :: geofedof(:)
    !! geometry FEDOF of each physical variable, size 1 or
    !! `tPhysicalVarNames`
    INTEGER(I4B), INTENT(IN), OPTIONAL :: fieldType
    !! field type, see `TypeFieldOpt` for the names, default is
    !! `TypeFieldOpt%normal`, defined in [[AbstractField_]]
    INTEGER(I4B), INTENT(IN), OPTIONAL :: comm
    !! communication group
    !! Needed in a parallel environment, defined in [[AbstractField_]]
    INTEGER(I4B), INTENT(IN), OPTIONAL :: local_n
    !! local size of field on each processor, default `tSize`
    INTEGER(I4B), INTENT(IN), OPTIONAL :: global_n
    !! global size of field on distributed on processors, default `tSize`
    TYPE(TimeFEDOFPointer_), INTENT(IN), OPTIONAL :: timefedof(:)
    !! TimeFEDOF of each physical variable, size 1 or
    !! `tPhysicalVarNames`
  END SUBROUTINE obj_Initiate2
END INTERFACE

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-16
! summary: Destroy the LIS vector and deallocate the object
!
! Destroys the LIS vector and deallocates the data of the node field.
!
! @note
! Call it before `LisOmpEngine_%DEALLOCATE`, which finalizes the LIS
! library.
! @endnote
!
! Examples
!
! - [test 1](|classes|BlockNodeFieldLis/examples/Initiate_test_1.F90)
!
! See also: [[obj_Initiate2]], [[obj_Final]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(BlockNodeFieldLis_), INTENT(INOUT) :: obj
    !! LIS block node field
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                    Size@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-25
! summary: Returns the local size of the field
!
! Returns the number of values stored on this process.
! The argument `dims` is ignored.
!
! Returns:
!   ans : INTEGER(I4B) - the local size `obj%local_n`

INTERFACE
  MODULE FUNCTION obj_Size(obj, dims) RESULT(ans)
    CLASS(BlockNodeFieldLis_), INTENT(IN) :: obj
    !! block node field with the LIS engine
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dims
    !! ignored
    INTEGER(I4B) :: ans
    !! local size, `obj%local_n`
  END FUNCTION obj_Size
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-28
! summary: Display the content
!
! Prints the message `msg` and the content of the field.
! If the field is not initiated, nothing is printed.
!
! Examples
!
! - [test 1](|classes|BlockNodeFieldLis/examples/Display_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitNo)
    CLASS(BlockNodeFieldLis_), INTENT(INOUT) :: obj
    !! block node field with the LIS engine
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before the content
    INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
    !! unit number, default is stdout
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Import@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-28
! summary: Import the field from HDF5File_
!
! Imports the field from an HDF5 file. This routine is under
! construction and does nothing yet.
!
! @note
! In debug builds it raises an error.
! @endnote

INTERFACE
  MODULE SUBROUTINE obj_Import(obj, hdf5, group, fedof, fedofs, timefedof, &
                               timefedofs, geofedof, geofedofs)
    CLASS(BlockNodeFieldLis_), INTENT(INOUT) :: obj
    !! block node field with the LIS engine
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file
    CHARACTER(*), INTENT(IN) :: group
    !! group name in the file
    CLASS(FEDOF_), TARGET, INTENT(IN), OPTIONAL :: fedof, geofedof
    !! FEDOF of the field and of the geometry (not used)
    TYPE(FEDOFPointer_), INTENT(IN), OPTIONAL :: fedofs(:), geofedofs(:)
    !! FEDOF of each physical variable and of its geometry (not used)
    CLASS(TimeFEDOF_), TARGET, INTENT(IN), OPTIONAL :: timefedof
    !! FEDOF in time (not used)
    TYPE(TimeFEDOFPointer_), INTENT(IN), OPTIONAL :: timefedofs(:)
    !! FEDOF in time of each physical variable (not used)
  END SUBROUTINE obj_Import
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Export@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-28
! summary: Export data into HDF5File_
!
! Exports the field to an HDF5 file, using the `Export` of
! [[BlockNodeField_]]. That routine is under development and raises an
! error. If the field is not initiated, nothing is exported.

INTERFACE
  MODULE SUBROUTINE obj_Export(obj, hdf5, group)
    CLASS(BlockNodeFieldLis_), INTENT(INOUT) :: obj
    !! block node field with the LIS engine
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file
    CHARACTER(*), INTENT(IN) :: group
    !! group name in the file
  END SUBROUTINE obj_Export
END INTERFACE

!----------------------------------------------------------------------------
!                                                          AXPY@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-16
! summary: obj = obj + scale * x
!
! Adds `scale * x` to the values of `obj`.
!
! @note
! `x` must use the LIS engine and have the same size as `obj`.
! In debug builds the engine is checked.
! To combine fields of different engines, use `Set(VALUE=x)` first.
! @endnote
!
! Formula:
!   $$ obj = obj + s x $$
!
! Examples
!
! - [test 1](|classes|BlockNodeFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_AXPY2]], [[obj_AXPY3]], [[obj_SCAL]]

INTERFACE
  MODULE SUBROUTINE obj_AXPY1(obj, x, scale)
    CLASS(BlockNodeFieldLis_), INTENT(INOUT) :: obj
    !! LIS block node field, updated to `obj + scale * x`
    CLASS(AbstractNodeField_), INTENT(INOUT) :: x
    !! node field with the LIS engine, same size as `obj`
    REAL(DFP), INTENT(IN) :: scale
    !! factor that multiplies `x`
  END SUBROUTINE obj_AXPY1
END INTERFACE

!----------------------------------------------------------------------------
!                                                          AXPY@BlasMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-16
! summary: obj = obj + a1 * x1 + a2 * x2
!
! Adds `a1 * x1` and `a2 * x2` to the values of `obj`.
!
! @note
! `x1` and `x2` must use the LIS engine and have the same size as `obj`.
! In debug builds the engines are checked.
! @endnote
!
! Formula:
!   $$ obj = obj + a_1 x_1 + a_2 x_2 $$
!
! Examples
!
! - [test 1](|classes|BlockNodeFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_AXPY1]], [[obj_AXPY3]]

INTERFACE
  MODULE SUBROUTINE obj_AXPY2(obj, x1, x2, a1, a2)
    CLASS(BlockNodeFieldLis_), INTENT(INOUT) :: obj
    !! LIS block node field
    CLASS(AbstractNodeField_), INTENT(INOUT) :: x1
    !! first node field with the LIS engine
    CLASS(AbstractNodeField_), INTENT(INOUT) :: x2
    !! second node field with the LIS engine
    REAL(DFP), INTENT(IN) :: a1
    !! factor that multiplies `x1`
    REAL(DFP), INTENT(IN) :: a2
    !! factor that multiplies `x2`
  END SUBROUTINE obj_AXPY2
END INTERFACE

!----------------------------------------------------------------------------
!                                                          AXPY@BlasMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-16
! summary: obj = obj + a1 * x1 + a2 * x2 + a3 * x3
!
! Adds `a1 * x1`, `a2 * x2` and `a3 * x3` to the values of `obj`.
!
! @note
! `x1`, `x2` and `x3` must use the LIS engine and have the same size as
! `obj`. In debug builds the engines are checked.
! @endnote
!
! Formula:
!   $$ obj = obj + a_1 x_1 + a_2 x_2 + a_3 x_3 $$
!
! Examples
!
! - [test 1](|classes|BlockNodeFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_AXPY1]], [[obj_AXPY2]]

INTERFACE
  MODULE SUBROUTINE obj_AXPY3(obj, x1, x2, x3, a1, a2, a3)
    CLASS(BlockNodeFieldLis_), INTENT(INOUT) :: obj
    !! LIS block node field
    CLASS(AbstractNodeField_), INTENT(INOUT) :: x1
    !! first node field with the LIS engine
    CLASS(AbstractNodeField_), INTENT(INOUT) :: x2
    !! second node field with the LIS engine
    CLASS(AbstractNodeField_), INTENT(INOUT) :: x3
    !! third node field with the LIS engine
    REAL(DFP), INTENT(IN) :: a1
    !! factor that multiplies `x1`
    REAL(DFP), INTENT(IN) :: a2
    !! factor that multiplies `x2`
    REAL(DFP), INTENT(IN) :: a3
    !! factor that multiplies `x3`
  END SUBROUTINE obj_AXPY3
END INTERFACE

!----------------------------------------------------------------------------
!                                                          SCAL@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-16
! summary: Scaling, obj = scale * obj
!
! Multiplies every value of `obj` by `scale`.
!
! Formula:
!   $$ obj = s \, obj $$
!
! Examples
!
! - [test 1](|classes|BlockNodeFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_AXPY1]]

INTERFACE
  MODULE SUBROUTINE obj_SCAL(obj, scale)
    CLASS(BlockNodeFieldLis_), INTENT(INOUT) :: obj
    !! LIS block node field, updated to `scale * obj`
    REAL(DFP), INTENT(IN) :: scale
    !! factor that multiplies `obj`
  END SUBROUTINE obj_SCAL
END INTERFACE

!----------------------------------------------------------------------------
!                                                          COPY@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-16
! summary: Copy the values, obj = obj2
!
! Copies the values of `obj2` into `obj`.
!
! @note
! `obj2` must use the same engine as `obj` and have the same size.
! In debug builds the engine is checked.
! To copy a field of another engine, use `Set(VALUE=obj2)`.
! @endnote
!
! Examples
!
! - [test 1](|classes|BlockNodeFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_Swap]]

INTERFACE
  MODULE SUBROUTINE obj_Copy(obj, obj2)
    CLASS(BlockNodeFieldLis_), INTENT(INOUT) :: obj
    !! LIS block node field, receives the values of `obj2`
    CLASS(AbstractNodeField_), INTENT(IN) :: obj2
    !! node field with the same size and engine as `obj`
  END SUBROUTINE obj_Copy
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Swap@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-16
! summary: Swap the values of two node fields, obj <=> obj2
!
! Exchanges the values of `obj` and `obj2`.
! The other data of the two fields, such as name and DOF data, stay
! as they are.
! This method overrides `Swap` of `AbstractNodeField_`.
!
! @note
! Both fields must be initiated with the LIS engine and have the same
! size. In debug builds an error occurs if a LIS vector is null, the
! engines differ, or `obj%Size()` and `obj2%Size()` differ.
! @endnote
!
! Examples
!
! - [test 1](|classes|BlockNodeFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_Copy]]

INTERFACE
  MODULE SUBROUTINE obj_Swap(obj, obj2)
    CLASS(BlockNodeFieldLis_), INTENT(INOUT) :: obj
    !! first node field, holds the values of `obj2` on return
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj2
    !! second node field with the LIS engine, holds the values of `obj`
    !! on return
  END SUBROUTINE obj_Swap
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Norm2@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-16
! summary: Returns the L2 norm
!
! Returns the Euclidean norm of all values of the field.
!
! Returns:
!   ans : REAL(DFP) - L2 norm of the values
!
! Formula:
!   $$ ans = \sqrt{\sum_i x_i^2} $$
!
! Examples
!
! - [test 1](|classes|BlockNodeFieldLis/examples/Norm2_test_1.F90)
!
! See also: [[obj_Norm1]], [[obj_Normi]]

INTERFACE
  MODULE FUNCTION obj_Norm2(obj) RESULT(ans)
    CLASS(BlockNodeFieldLis_), INTENT(IN) :: obj
    !! LIS block node field
    REAL(DFP) :: ans
    !! L2 norm
  END FUNCTION obj_Norm2
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Norm1@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-16
! summary: Returns the L1 norm (sum of absolute values)
!
! Returns the sum of the absolute values of the field.
!
! Returns:
!   ans : REAL(DFP) - L1 norm of the values
!
! Formula:
!   $$ ans = \sum_i |x_i| $$
!
! Examples
!
! - [test 1](|classes|BlockNodeFieldLis/examples/Norm2_test_1.F90)
!
! See also: [[obj_Norm2]], [[obj_Normi]]

INTERFACE
  MODULE FUNCTION obj_Norm1(obj) RESULT(ans)
    CLASS(BlockNodeFieldLis_), INTENT(IN) :: obj
    !! LIS block node field
    REAL(DFP) :: ans
    !! L1 norm
  END FUNCTION obj_Norm1
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Normi@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-16
! summary: Returns the infinity norm (largest absolute value)
!
! Returns the largest absolute value of the field.
!
! @note
! With the OpenMP build of LIS, you need a LIS version with the fix of
! `lis_vector_nrmi`. The easifem fork of LIS (`lis-latest`) has it.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - infinity norm of the values
!
! Formula:
!   $$ ans = \max_i |x_i| $$
!
! Examples
!
! - [test 1](|classes|BlockNodeFieldLis/examples/Norm2_test_1.F90)
!
! See also: [[obj_Norm2]], [[obj_Norm1]]

INTERFACE
  MODULE FUNCTION obj_Normi(obj) RESULT(ans)
    CLASS(BlockNodeFieldLis_), INTENT(IN) :: obj
    !! LIS block node field
    REAL(DFP) :: ans
    !! infinity norm
  END FUNCTION obj_Normi
END INTERFACE

!----------------------------------------------------------------------------
!                                                   DOT_PRODUCT@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-16
! summary: Dot product of obj and obj2
!
! Returns the dot product of the values of `obj` and `obj2`.
!
! @note
! `obj2` must use the LIS engine and have the same size as `obj`.
! In debug builds the engine is checked.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - dot product
!
! Formula:
!   $$ ans = \sum_i x_i y_i $$
!
! Examples
!
! - [test 1](|classes|BlockNodeFieldLis/examples/Norm2_test_1.F90)
!
! See also: [[obj_Norm2]]

INTERFACE
  MODULE FUNCTION obj_DOT_PRODUCT(obj, obj2) RESULT(ans)
    CLASS(BlockNodeFieldLis_), INTENT(IN) :: obj
    !! LIS block node field
    CLASS(AbstractNodeField_), INTENT(IN) :: obj2
    !! node field with the LIS engine, same size as `obj`
    REAL(DFP) :: ans
    !! dot product
  END FUNCTION obj_DOT_PRODUCT
END INTERFACE

!----------------------------------------------------------------------------
!                                                          PMUL@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-16
! summary: Entry by entry product, obj = obj1 * obj2
!
! Multiplies `obj1` and `obj2` entry by entry and stores the result in
! `obj`.
!
! @note
! `obj1` and `obj2` must use the LIS engine and have the same size as
! `obj`. Debug builds check the engine.
! @endnote
!
! Formula:
!   $$ obj_i = (obj1)_i (obj2)_i $$
!
! Examples
!
! - [test 1](|classes|BlockNodeFieldLis/examples/Norm2_test_1.F90)
!   with `Reciprocal`
!
! See also: [[obj_Reciprocal]]

INTERFACE
  MODULE SUBROUTINE obj_PMUL(obj, obj1, obj2)
    CLASS(BlockNodeFieldLis_), INTENT(INOUT) :: obj
    !! LIS block node field, result
    CLASS(AbstractNodeField_), INTENT(IN) :: obj1
    !! first node field with the LIS engine
    CLASS(AbstractNodeField_), INTENT(IN) :: obj2
    !! second node field with the LIS engine
  END SUBROUTINE obj_PMUL
END INTERFACE

!----------------------------------------------------------------------------
!                                                    Reciprocal@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-16
! summary: Entry by entry reciprocal, obj = 1 / obj
!
! Replaces every entry of `obj` by its reciprocal.
!
! @warning
! No entry of `obj` may be zero.
! @endwarning
!
! Formula:
!   $$ obj_i = 1 / obj_i $$
!
! Examples
!
! - [test 1](|classes|BlockNodeFieldLis/examples/Norm2_test_1.F90)
!   with `PMUL`
!
! See also: [[obj_PMUL]]

INTERFACE
  MODULE SUBROUTINE obj_Reciprocal(obj)
    CLASS(BlockNodeFieldLis_), INTENT(INOUT) :: obj
    !! LIS block node field
  END SUBROUTINE obj_Reciprocal
END INTERFACE

!----------------------------------------------------------------------------
!                                                       SetSingle@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-16
! summary: Set single entry
!
! Sets the entry `indx` of the field to `scale * VALUE`.
!
! If `addContribution` is true, it adds `scale * VALUE` to the current
! entry instead.
!
! Examples
!
! - [test 1](|classes|BlockNodeFieldLis/examples/SetMultiple_test_1.F90)
!   sets and gets one entry
!
! See also: [[obj_GetSingle]], [[obj_SetAll]]

INTERFACE
  MODULE SUBROUTINE obj_SetSingle(obj, indx, VALUE, scale, addContribution)
    CLASS(BlockNodeFieldLis_), INTENT(INOUT) :: obj
    !! LIS block node field
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the entry, from 1 to `obj%Size()`
    REAL(DFP), INTENT(IN) :: VALUE
    !! value
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! scale, default 1
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! add (true) or set (false, default)
  END SUBROUTINE obj_SetSingle
END INTERFACE

!----------------------------------------------------------------------------
!                                                          SetAll@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-16
! summary: Set all the values
!
! Sets every entry of the field to `scale * VALUE`.
! This covers all components at all nodes.
!
! If `addContribution` is true, it adds `scale * VALUE` to each entry
! instead.
!
! Changes:
!   - 2026-11-17: the add mode uses a LIS shift of the vector. Before, it
!     looped over the local indices, which was slow and used local
!     indices as global ones under MPI.
!
! Examples
!
! - [test 1](|classes|BlockNodeFieldLis/examples/Set_test_1.F90)
!   with `scale` and `addContribution`
!
! See also: [[obj_SetSingle]]

INTERFACE
  MODULE SUBROUTINE obj_SetAll(obj, VALUE, scale, addContribution)
    CLASS(BlockNodeFieldLis_), INTENT(INOUT) :: obj
    !! LIS block node field
    REAL(DFP), INTENT(IN) :: VALUE
    !! value to be set or add
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! scale, default 1
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! add (true) or set (false, default)
  END SUBROUTINE obj_SetAll
END INTERFACE

!----------------------------------------------------------------------------
!                                                     SetMultiple@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-16
! summary: Set multiple entries using indices
!
! Sets the entries `indx(i)` to `scale * VALUE(i)`.
! Here `i` runs from 1 to `SIZE(indx)`.
!
! If `addContribution` is true, it adds `scale * VALUE(i)` to the current
! entries instead.
!
! Examples
!
! - [test 1](|classes|BlockNodeFieldLis/examples/SetMultiple_test_1.F90)
!   with `scale` and `addContribution`
!
! See also: [[obj_SetMultiple2]], [[obj_GetMultiple1]]

INTERFACE
  MODULE SUBROUTINE obj_SetMultiple1(obj, indx, VALUE, scale, addContribution)
    CLASS(BlockNodeFieldLis_), INTENT(INOUT) :: obj
    !! LIS block node field
    INTEGER(I4B), INTENT(IN) :: indx(:)
    !! indices, SIZE(indx) = SIZE(VALUE)
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values, obj(indx(i)) = scale * VALUE(i)
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! scale, default 1
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! add (true) or set (false, default)
  END SUBROUTINE obj_SetMultiple1
END INTERFACE

!----------------------------------------------------------------------------
!                                                     SetMultiple@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-16
! summary: Set multiple entries in a range
!
! Sets the entries `istart`, `istart + stride`, ..., up to `iend`.
! The k-th entry of the range gets `scale * VALUE(k)`.
! The range has `(iend - istart) / stride + 1` entries.
!
! If `addContribution` is true, it adds these values to the current
! entries instead.
!
! Examples
!
! - [test 1](|classes|BlockNodeFieldLis/examples/SetMultiple_test_1.F90)
!   with `stride` 2
!
! See also: [[obj_SetMultiple1]], [[obj_GetMultiple2]]

INTERFACE
  MODULE SUBROUTINE obj_SetMultiple2(obj, istart, iend, stride, VALUE, &
                                     scale, addContribution)
    CLASS(BlockNodeFieldLis_), INTENT(INOUT) :: obj
    !! LIS block node field
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! range of entries of obj
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values, SIZE(VALUE) >= (iend - istart) / stride + 1
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! scale, default 1
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! add (true) or set (false, default)
  END SUBROUTINE obj_SetMultiple2
END INTERFACE

!----------------------------------------------------------------------------
!                                                     SetMultiple@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-16
! summary: Set multiple entries in a range from a range of value
!
! Sets the range `istart:iend:stride` of `obj` to `scale` times the range
! `istart_value:iend_value:stride_value` of `VALUE`.
! Both ranges have `(iend - istart) / stride + 1` entries.
!
! If `addContribution` is true, it adds these values to the current
! entries instead.
!
! Examples
!
! - [test 1](|classes|BlockNodeFieldLis/examples/SetMultiple_test_1.F90)
!   with `scale` -1
!
! See also: [[obj_SetMultiple2]], [[obj_GetMultiple3]]

INTERFACE
  MODULE SUBROUTINE obj_SetMultiple3(obj, istart, iend, stride, VALUE, &
                                     istart_value, iend_value, stride_value, &
                                     scale, addContribution)
    CLASS(BlockNodeFieldLis_), INTENT(INOUT) :: obj
    !! LIS block node field
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! range of entries of obj
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values
    INTEGER(I4B), INTENT(IN) :: istart_value, iend_value, stride_value
    !! range of entries of VALUE, same number of entries as obj range
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! scale, default 1
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! add (true) or set (false, default)
  END SUBROUTINE obj_SetMultiple3
END INTERFACE

!----------------------------------------------------------------------------
!                                                     SetMultiple@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-16
! summary: Set multiple entries in a range to one value
!
! Sets the range `istart:iend:stride` of `obj` to `scale * VALUE`.
! Every entry of the range gets the same value.
!
! If `addContribution` is true, it adds `scale * VALUE` to the current
! entries instead.
!
! Examples
!
! - [test 1](|classes|BlockNodeFieldLis/examples/SetMultiple_test_1.F90)
!   with `scale` 0.5
!
! See also: [[obj_SetMultiple2]], [[obj_SetAll]]

INTERFACE
  MODULE SUBROUTINE obj_SetMultiple4(obj, istart, iend, stride, VALUE, &
                                     scale, addContribution)
    CLASS(BlockNodeFieldLis_), INTENT(INOUT) :: obj
    !! LIS block node field
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! range of entries of obj
    REAL(DFP), INTENT(IN) :: VALUE
    !! one value for all entries in the range
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! scale, default 1
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! add (true) or set (false, default)
  END SUBROUTINE obj_SetMultiple4
END INTERFACE

!----------------------------------------------------------------------------
!                                                     SetMultiple@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-16
! summary: Set multiple entries in a range from a range of another field
!
! Sets the range `istart:iend:stride` of `obj` to `scale` times a range
! of the node field `VALUE`.
! The range of `VALUE` starts at `istart_value` and uses `stride_value`.
! Both ranges have the same number of entries.
!
! If `addContribution` is true, it adds these values to the current
! entries instead.
!
! `VALUE` can use any engine. The LIS and NATIVE engines need no
! temporary array.
!
! @note
! `obj` and `VALUE` can be the same field. The two ranges must not
! overlap.
! @endnote
!
! Examples
!
! - [test 2](|classes|BlockNodeFieldLis/examples/SetMultiple_test_2.F90)
!   with a native and a LIS source field
!
! See also: [[obj_SetMultiple3]], [[obj_GetMultiple4]]

INTERFACE
  MODULE SUBROUTINE obj_SetMultiple5(obj, istart, iend, stride, VALUE, &
                                     istart_value, iend_value, stride_value, &
                                     scale, addContribution)
    CLASS(BlockNodeFieldLis_), TARGET, INTENT(INOUT) :: obj
    !! LIS block node field
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! range of entries of obj
    CLASS(AbstractNodeField_), TARGET, INTENT(INOUT) :: VALUE
    !! node field from which the values are taken
    INTEGER(I4B), INTENT(IN) :: istart_value, iend_value, stride_value
    !! range of entries of VALUE
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! scale, default 1
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! add (true) or set (false, default)
  END SUBROUTINE obj_SetMultiple5
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetPointer@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-16
! summary: Not available, returns NULL
!
! Returns a null pointer. The values live in the LIS vector, so no
! pointer to them exists. In debug builds it also raises an error.
! Use `Get` or `GetMultiple` instead.
!
! Returns:
!   ans : REAL(DFP), POINTER - a null pointer
!
! See also: [[obj_GetMultiple2]]

INTERFACE
  MODULE FUNCTION obj_GetPointer(obj) RESULT(ans)
    CLASS(BlockNodeFieldLis_), TARGET, INTENT(IN) :: obj
    !! LIS block node field
    REAL(DFP), POINTER :: ans(:)
    !! always NULL
  END FUNCTION obj_GetPointer
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetSingle@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-16
! summary: Get single entry
!
! Returns the entry `indx` of the field in `VALUE`.
!
! Examples
!
! - [test 1](|classes|BlockNodeFieldLis/examples/SetMultiple_test_1.F90)
!   with `SetSingle`
!
! See also: [[obj_SetSingle]]

INTERFACE
  MODULE SUBROUTINE obj_GetSingle(obj, indx, VALUE)
    CLASS(BlockNodeFieldLis_), INTENT(INOUT) :: obj
    !! LIS block node field
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the entry, from 1 to `obj%Size()`
    REAL(DFP), INTENT(OUT) :: VALUE
    !! value of the entry
  END SUBROUTINE obj_GetSingle
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetMultiple@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-16
! summary: Get multiple entries using indices
!
! Gets the entries `indx(i)` of the field into `VALUE(i)`.
! Here `i` runs from 1 to `SIZE(indx)`.
!
! The output `tsize` is `SIZE(indx)`.
!
! Examples
!
! - [test 1](|classes|BlockNodeFieldLis/examples/SetMultiple_test_1.F90)
!   with `SetMultiple`
!
! See also: [[obj_SetMultiple1]], [[obj_GetSingle]]

INTERFACE
  MODULE SUBROUTINE obj_GetMultiple1(obj, indx, VALUE, tsize)
    CLASS(BlockNodeFieldLis_), INTENT(INOUT) :: obj
    !! LIS block node field
    INTEGER(I4B), INTENT(IN) :: indx(:)
    !! indices of the entries
    REAL(DFP), INTENT(OUT) :: VALUE(:)
    !! values, `SIZE(VALUE)` must be at least `SIZE(indx)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `VALUE`, equal to `SIZE(indx)`
  END SUBROUTINE obj_GetMultiple1
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetMultiple@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-16
! summary: Get multiple entries in a range
!
! Gets the range `istart:iend:stride` of the field into `VALUE`.
! The k-th entry of the range goes to `VALUE(k)`.
!
! The output `tsize` is `(iend - istart) / stride + 1`.
!
! Examples
!
! - [test 1](|classes|BlockNodeFieldLis/examples/SetMultiple_test_1.F90)
!   with `stride` 1
!
! See also: [[obj_SetMultiple2]], [[obj_GetMultiple1]]

INTERFACE
  MODULE SUBROUTINE obj_GetMultiple2(obj, istart, iend, stride, VALUE, tsize)
    CLASS(BlockNodeFieldLis_), INTENT(INOUT) :: obj
    !! LIS block node field
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! range of entries of obj
    REAL(DFP), INTENT(OUT) :: VALUE(:)
    !! values, `SIZE(VALUE)` must be at least `tsize`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `VALUE`
  END SUBROUTINE obj_GetMultiple2
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetMultiple@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-16
! summary: Get multiple entries in a range into a range of value
!
! Gets the range `istart:iend:stride` of the field into the range
! `istart_value:iend_value:stride_value` of `VALUE`.
! The other entries of `VALUE` keep their values.
!
! The output `tsize` is `(iend - istart) / stride + 1`.
!
! Changes:
!   - 2026-11-18: VALUE is INTENT(INOUT) (it was INTENT(OUT)), so the
!     entries outside the range keep their values (#620).
!
! Examples
!
! - [test 1](|classes|BlockNodeFieldLis/examples/SetMultiple_test_1.F90)
!   copies `x(1:3)` to `found(4:6)`
!
! See also: [[obj_SetMultiple3]], [[obj_GetMultiple4]]

INTERFACE
  MODULE SUBROUTINE obj_GetMultiple3(obj, istart, iend, stride, VALUE, &
                                     istart_value, iend_value, stride_value, &
                                     tsize)
    CLASS(BlockNodeFieldLis_), INTENT(INOUT) :: obj
    !! LIS block node field
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! range of entries of obj
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! values, the range `istart_value:iend_value:stride_value` is written
    INTEGER(I4B), INTENT(IN) :: istart_value, iend_value, stride_value
    !! range of entries of `VALUE`, same number of entries as range of `obj`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `VALUE`
  END SUBROUTINE obj_GetMultiple3
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetMultiple@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-16
! summary: Scale entries in a range and set or add them to VALUE
!
! Sets the range `istart_value:iend_value:stride_value` of `VALUE` to
! `scale` times the range `istart:iend:stride` of the field.
! The other entries of `VALUE` keep their values.
!
! If `addContribution` is true, it adds these values to the current
! entries of `VALUE` instead.
!
! @note
! In debug builds the add mode stops with an error when the work array
! `obj%tempVec` is already in use.
! @endnote
!
! Examples
!
! - [test 2](|classes|BlockNodeFieldLis/examples/SetMultiple_test_2.F90)
!   with `scale` 2 and `addContribution`
!
! See also: [[obj_GetMultiple3]], [[obj_SetMultiple5]]

INTERFACE
  MODULE SUBROUTINE obj_GetMultiple4(obj, istart, iend, stride, VALUE, &
                                     istart_value, iend_value, stride_value, &
                                     scale, addContribution)
    CLASS(BlockNodeFieldLis_), INTENT(INOUT) :: obj
    !! LIS block node field
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! range of entries of obj
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! values, set or added in the range of `VALUE`
    INTEGER(I4B), INTENT(IN) :: istart_value, iend_value, stride_value
    !! range of entries of `VALUE`
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! scale, default 1
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! add (true) or set (false, default)
  END SUBROUTINE obj_GetMultiple4
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-08
! summary: Set one DOF of a physical variable from another node field
!
! Copies one DOF of a physical variable of `VALUE` into one DOF of
! `obj`, at all nodes.
!
! The source is local DOF `idof_value` of variable `ivar_value` of
! `VALUE`. The target is local DOF `idof` of variable `ivar` of `obj`.
!
! `VALUE` can be a scalar, vector, space-time scalar or space-time
! vector field. Each can have the native or the LIS engine.
!
! If `addContribution` is true, it adds `scale * VALUE` to the target.
! Otherwise it sets the target to `scale * VALUE`.
!
! Call it through the generic `Set`, with the keyword arguments `ivar`,
! `idof`, `VALUE`, `ivar_value` and `idof_value`.
!
! @note
! For a `ScalarField_`, `ivar_value` and `idof_value` are not used.
! For a `ScalarFieldLis_`, the first DOF is used.
! @endnote
!
! Changes:
!   - 2026-11-16: Added to the Set generic (issue #654).
!
! Examples
!
! - [test 3](|classes|BlockNodeFieldLis/examples/Set_test_3.F90)

INTERFACE
  MODULE SUBROUTINE obj_Set18(obj, ivar, idof, VALUE, ivar_value, &
                              idof_value, scale, addContribution)
    CLASS(BlockNodeFieldLis_), INTENT(INOUT) :: obj
    !! block node field with the LIS engine
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: idof
    !! local degree of freedom number in ivar
    CLASS(AbstractNodeField_), INTENT(INOUT) :: VALUE
    !! node field to copy from
    INTEGER(I4B), INTENT(IN) :: ivar_value
    !! physical variable number in value
    INTEGER(I4B), INTENT(IN) :: idof_value
    !! local degree of freedom number in value
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! scale, default 1; it also applies when the values are set
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! if true, add scale * VALUE, else set; default false
  END SUBROUTINE obj_Set18
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE BlockNodeFieldLis_Class

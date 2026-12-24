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
! summary: Space-time scalar field with the LIS engine is defined

MODULE STScalarFieldLis_Class
USE AbstractField_Class, ONLY: AbstractField_
USE AbstractNodeField_Class, ONLY: AbstractNodeField_
USE BaseType, ONLY: FEVariable_
USE DirichletBC_Class, ONLY: DirichletBC_, DirichletBCPointer_
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_, FEDOFPointer_
USE GlobalData, ONLY: DFP, I4B, LGT
USE HDF5File_Class, ONLY: HDF5File_
USE STScalarField_Class, ONLY: STScalarField_
USE TimeFEDOF_Class, ONLY: TimeFEDOF_, TimeFEDOFPointer_

IMPLICIT NONE
PRIVATE

PUBLIC :: STScalarFieldLis_
PUBLIC :: STScalarFieldLisPointer_

!----------------------------------------------------------------------------
!                                                         STScalarFieldLis_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-23
! summary: Space-time scalar field for the LIS_OMP engine
!
! `STScalarFieldLis_` is a [[STScalarField_]] that keeps its values in
! a LIS vector. The pointer to the vector is the component `lis_ptr`.
! [[ScalarFieldLis_]] does the same for [[ScalarField_]].
!
! The values have the layout of [[STScalarField_]]. The time component
! groups them. The value at space node `I` and time component `a`
! has the index `(a-1)*tNodes + I`.
!
! `Initiate` and `ImportFromToml` create the LIS vector.
! The set, get and BLAS methods work on this vector.
! The inherited methods such as `Set`, `Get` and `ApplyDirichletBC` use
! them, so they work on the LIS vector too.
!
! @note
! The values are not in `realVec`, so `GetPointer` is not available.
! `Display` and `Export` copy the LIS vector into `realVec` first.
! @endnote
!
! Changes:
!   - 2026-11-14: Initiate creates the LIS vector; storage, Get and
!     BLAS methods work on the LIS vector
!
! See also: [[STScalarField_]], [[ScalarFieldLis_]]

TYPE, EXTENDS(STScalarField_) :: STScalarFieldLis_
CONTAINS
  PRIVATE

  ! CONSTRUCTOR:
  ! @ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate1 => obj_Initiate1
  !! Initiate by copying another node field
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate2 => obj_Initiate2
  !! Initiate from arguments and create the LIS vector
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Destroy the LIS vector and deallocate the field
  FINAL :: obj_Final
  !! Finalizer, calls `DEALLOCATE`

  ! IO:
  ! @IOMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the field
  PROCEDURE, PUBLIC, PASS(obj) :: IMPORT => obj_Import
  !! Import the field from an HDF5 file
  PROCEDURE, PUBLIC, PASS(obj) :: Export => obj_Export
  !! Export the field to an HDF5 file

  ! SET:
  ! @SetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: SetSingle => obj_SetSingle
  !! Set or add one value at an index
  PROCEDURE, PUBLIC, PASS(obj) :: SetAll => obj_SetAll
  !! Set or add one value to all entries
  PROCEDURE, PUBLIC, PASS(obj) :: SetMultiple1 => obj_SetMultiple1
  !! Set or add values at given indices
  PROCEDURE, PUBLIC, PASS(obj) :: SetMultiple2 => obj_SetMultiple2
  !! Set or add values in a range
  PROCEDURE, PUBLIC, PASS(obj) :: SetMultiple3 => obj_SetMultiple3
  !! Set or add a range of an array in a range
  PROCEDURE, PUBLIC, PASS(obj) :: SetMultiple4 => obj_SetMultiple4
  !! Set or add one value in a range
  PROCEDURE, PUBLIC, PASS(obj) :: SetMultiple5 => obj_SetMultiple5
  !! Set or add a range of another node field in a range

  ! GET:
  ! @GetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Size => obj_Size
  !! Number of values of the field
  PROCEDURE, PUBLIC, PASS(obj) :: GetPointer => obj_GetPointer
  !! Not available, returns NULL
  PROCEDURE, PUBLIC, PASS(obj) :: GetSingle => obj_GetSingle
  !! Get one value
  PROCEDURE, PUBLIC, PASS(obj) :: GetMultiple1 => obj_GetMultiple1
  !! Get the values at given indices
  PROCEDURE, PUBLIC, PASS(obj) :: GetMultiple2 => obj_GetMultiple2
  !! Get the values in a range
  PROCEDURE, PUBLIC, PASS(obj) :: GetMultiple3 => obj_GetMultiple3
  !! Get the values in a range into a range of an array
  PROCEDURE, PUBLIC, PASS(obj) :: GetMultiple4 => obj_GetMultiple4
  !! Set or add scale times a range into a range of an array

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
  !! L2 norm
  PROCEDURE, PUBLIC, PASS(obj) :: Norm1 => obj_Norm1
  !! L1 norm
  PROCEDURE, PUBLIC, PASS(obj) :: Normi => obj_Normi
  !! Infinity norm
  PROCEDURE, PUBLIC, PASS(obj) :: DOT_PRODUCT => obj_DOT_PRODUCT
  !! Dot product of obj and obj2
  PROCEDURE, PUBLIC, PASS(obj) :: PMUL => obj_PMUL
  !! obj = obj1 * obj2, entry by entry
  PROCEDURE, PUBLIC, PASS(obj) :: Reciprocal => obj_Reciprocal
  !! obj = 1 / obj, entry by entry
END TYPE STScalarFieldLis_

!----------------------------------------------------------------------------
!                                                    STScalarFieldLisPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer to a [[STScalarFieldLis_]]
!
! Use it to build arrays of LIS space-time scalar fields.
! The component `ptr` is null until you associate it.

TYPE :: STScalarFieldLisPointer_
  CLASS(STScalarFieldLis_), POINTER :: ptr => NULL()
  !! pointer to a LIS space-time scalar field
END TYPE STScalarFieldLisPointer_

!----------------------------------------------------------------------------
!                                               Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: Initiate a LIS space-time scalar field by copying another node
!   field
!
! Makes `obj` a copy of the node field `obj2`.
! `obj2` can be a [[STScalarFieldLis_]] or a [[STScalarField_]]
! with another engine.
!
! 1. If `obj` holds data, the routine deallocates it first.
! 2. It copies the field data of `obj2` into `obj`.
! 3. It creates a new LIS vector for `obj`.
! 4. It copies the values of `obj2` into the new vector.
!
! If `obj2` is not a LIS field, the engine of `obj` becomes `"LIS_OMP"`.
!
! `obj` and `obj2` have separate LIS vectors. Changing one does not
! change the other.
!
! Examples
!
! - [test 1](|classes|STScalarFieldLis/examples/Initiate_test_1.F90)
!   copies a LIS field and a native field
!
! See also: [[obj_Initiate2]], [[STScalarField_:obj_Initiate1]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate1(obj, obj2, copyFull, copyStructure, &
                                  usePointer)
    CLASS(STScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time scalar field to initiate
    CLASS(AbstractField_), INTENT(INOUT) :: obj2
    !! field to copy, a child of `AbstractNodeField_`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: copyFull
    !! copy option, see [[STScalarField_:obj_Initiate1]]
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: copyStructure
    !! copy option, see [[STScalarField_:obj_Initiate1]]
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: usePointer
    !! copy option, see [[STScalarField_:obj_Initiate1]]
  END SUBROUTINE obj_Initiate1
END INTERFACE

!----------------------------------------------------------------------------
!                                               Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: Initiate a LIS space-time scalar field by arguments
!
! Creates a space-time scalar field from the given arguments.
! The field stores its values in a new LIS vector.
!
! 1. The number of time components comes from `timefedof` if it is
!    present and initiated. Otherwise it is `timeCompo`.
! 2. It creates the LIS vector with local size `local_n` and global
!    size `global_n`.
!
! The values of the new vector are zero.
!
! The engine is always `"LIS_OMP"`, whatever `engine` you pass.
! The reason is that the field keeps its values in the LIS vector.
!
! @note
! Start the LIS library before this call with `LisOmpEngine_%Initiate`.
! @endnote
!
! `ImportFromToml` also calls this method when its engine is `"LIS_OMP"`.
!
! Changes:
!   - 2026-11-15: the engine becomes `"LIS_OMP"` (#625)
!
! Examples
!
! - [test 1](|classes|STScalarFieldLis/examples/Initiate_test_1.F90)
!
! See also: [[obj_Initiate1]], [[STScalarField_:obj_Initiate2]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate2(obj, name, engine, fedof, geofedof, &
                                  fieldType, comm, local_n, global_n, &
                                  timeCompo, timefedof)
    CLASS(STScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time scalar field
    CHARACTER(*), INTENT(IN) :: name
    !! name of the field
    CHARACTER(*), INTENT(IN) :: engine
    !! name of the engine
    CLASS(FEDOF_), TARGET, INTENT(IN) :: fedof
    !! FEDOF of the field
    CLASS(FEDOF_), TARGET, INTENT(IN) :: geofedof
    !! FEDOF of the geometry
    INTEGER(I4B), INTENT(IN), OPTIONAL :: fieldType
    !! field type, default is `FIELD_TYPE_NORMAL`.
    !! The options are `FIELD_TYPE_NORMAL` and `FIELD_TYPE_CONSTANT`.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: comm
    !! communication group, needed in a parallel run
    INTEGER(I4B), INTENT(IN), OPTIONAL :: local_n
    !! local size of the field on each processor, needed in a parallel run
    INTEGER(I4B), INTENT(IN), OPTIONAL :: global_n
    !! global size of the field over all processors, needed in a parallel
    !! run
    INTEGER(I4B), INTENT(IN), OPTIONAL :: timeCompo
    !! number of time components, used when `timefedof` is absent
    !! or not initiated
    CLASS(TimeFEDOF_), TARGET, INTENT(IN), OPTIONAL :: timefedof
    !! FEDOF in time. If you pass an initiated `timefedof`, the number of
    !! time components equals its total number of DOFs.
  END SUBROUTINE obj_Initiate2
END INTERFACE

!----------------------------------------------------------------------------
!                                                  Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-23
! summary: Finalizer, calls `DEALLOCATE`
!
! Runs when an object of this type goes out of scope.
! It destroys the LIS vector and frees the field data.
!
! See also: [[obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(STScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time scalar field
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                             Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Destroy the LIS vector and deallocate the object
!
! Destroys the LIS vector, then deallocates the data of the parent
! [[STScalarField_]]. Afterwards `IsInitiated` returns false and
! `lis_ptr` is 0.
!
! The binding is `DEALLOCATE`. The generic name
! `STScalarFieldLisDeallocate` is private.
!
! Examples
!
! - [test 1](|classes|STScalarFieldLis/examples/Deallocate_test_1.F90)
!
! See also: [[obj_Final]]

INTERFACE STScalarFieldLisDeallocate
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(STScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time scalar field
  END SUBROUTINE obj_Deallocate
END INTERFACE STScalarFieldLisDeallocate

!----------------------------------------------------------------------------
!                                                         Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Display the content of [[STScalarFieldLis_]]
!
! Prints `msg`, then says whether the LIS vector exists.
! If it exists, it also prints the field, including its values.
!
! Examples
!
! - [test 1](|classes|STScalarFieldLis/examples/Display_test_1.F90)
!
! See also: [[STScalarField_:obj_Display]]

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitNo)
    CLASS(STScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time scalar field
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed first
    INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
    !! unit number to print to, default is stdout
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Import@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-16
! summary: Import the field from an HDF5 file
!
! Reads the field from the group `group` of the HDF5 file `hdf5`.
! The file can come from a [[STScalarFieldLis_]] or from a
! [[STScalarField_]] with another engine.
!
! 1. If `obj` holds data, the routine deallocates it first.
! 2. It reads the field data from the file.
! 3. The engine of `obj` becomes `"LIS_OMP"`.
! 4. It creates a new LIS vector and fills it with the values read.
!
! Pass `fedof` and `geofedof` to describe the field and its geometry.
! Pass `fedofs` and `geofedofs` for several physical variables.
!
! Changes:
!   - 2026-11-14: Import is available; it calls the Import method of
!     `STScalarField_` and creates the LIS vector
!
! Examples
!
! - [test 1](|classes|STScalarFieldLis/examples/Import_test_1.F90)
!   imports a file written by a LIS field and by a native field
!
! See also: [[obj_Export]]

INTERFACE
  MODULE SUBROUTINE obj_Import(obj, hdf5, group, fedof, fedofs, timefedof, &
                               timefedofs, geofedof, geofedofs)
    CLASS(STScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time scalar field
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file, opened for reading
    CHARACTER(*), INTENT(IN) :: group
    !! name of the group to read from
    CLASS(FEDOF_), TARGET, INTENT(IN), OPTIONAL :: fedof, geofedof
    !! FEDOF of the field and FEDOF of the geometry
    TYPE(FEDOFPointer_), INTENT(IN), OPTIONAL :: fedofs(:), geofedofs(:)
    !! FEDOFs of the field and of the geometry for several variables
    CLASS(TimeFEDOF_), TARGET, INTENT(IN), OPTIONAL :: timefedof
    !! FEDOF in time
    TYPE(TimeFEDOFPointer_), INTENT(IN), OPTIONAL :: timefedofs(:)
    !! FEDOFs in time for several variables
  END SUBROUTINE obj_Import
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Export@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-16
! summary: Export the field to an HDF5 file
!
! Writes the field to the group `group` of the HDF5 file `hdf5`.
! The values come from the LIS vector.
! The file has the same layout as one written by [[STScalarField_]].
!
! In debug mode, it raises an error if the LIS vector does not exist.
!
! Examples
!
! - [test 1](|classes|STScalarFieldLis/examples/Import_test_1.F90)
!   exports a field, then imports it
!
! See also: [[obj_Import]], [[STScalarField_:obj_Export]]

INTERFACE
  MODULE SUBROUTINE obj_Export(obj, hdf5, group)
    CLASS(STScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time scalar field
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file, opened for writing
    CHARACTER(*), INTENT(IN) :: group
    !! name of the group to write in
  END SUBROUTINE obj_Export
END INTERFACE

!----------------------------------------------------------------------------
!                                                        SetSingle@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: Set or add one value at index `indx`
!
! Sets the entry `indx` of the LIS vector to `scale * VALUE`.
! If `addContribution` is true, it adds `scale * VALUE` to the entry.
!
! The index counts the time components one after another.
! For space node `I` and time component `a`, it is
! `(a-1)*tNodes + I`.
!
! Examples
!
! - [test 1](|classes|STScalarFieldLis/examples/SetMultiple_test_1.F90)
!
! See also: [[obj_GetSingle]], [[obj_SetMultiple1]]

INTERFACE
  MODULE SUBROUTINE obj_SetSingle(obj, indx, VALUE, scale, addContribution)
    CLASS(STScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time scalar field
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the entry, `1 <= indx <= obj%Size()`
    REAL(DFP), INTENT(IN) :: VALUE
    !! value to set or add
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! scale factor of `VALUE`, default is 1
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! if true, add to the entry; if false, set it; default is false
  END SUBROUTINE obj_SetSingle
END INTERFACE

!----------------------------------------------------------------------------
!                                                           SetAll@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: Set or add one value to all entries
!
! Sets every entry of the field to `scale * VALUE`.
! If `addContribution` is true, it adds `scale * VALUE` to every entry.
! Each process updates its own local block.
!
! Changes:
!   - 2026-11-17: the add mode uses one LIS call on the whole local
!     block. Before, it looped over local indices, which was slow.
!     Under MPI it also used local indices as global ones.
!
! Examples
!
! - [test 1](|classes|STScalarFieldLis/examples/SetMultiple_test_1.F90)
!
! See also: [[obj_SetSingle]], [[obj_SetMultiple4]]

INTERFACE
  MODULE SUBROUTINE obj_SetAll(obj, VALUE, scale, addContribution)
    CLASS(STScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time scalar field
    REAL(DFP), INTENT(IN) :: VALUE
    !! value to set or add
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! scale, default 1
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! add (true) or set (false, default)
  END SUBROUTINE obj_SetAll
END INTERFACE

!----------------------------------------------------------------------------
!                                                      SetMultiple@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: Set or add values at given indices
!
! Sets the entries listed in `indx` to `scale * VALUE(i)`.
! Entry `indx(i)` of the field receives `scale * VALUE(i)`.
! If `addContribution` is true, it adds the values instead.
!
! The other `SetMultiple` forms take a range of entries instead of a
! list. They are [[obj_SetMultiple2]], [[obj_SetMultiple3]],
! [[obj_SetMultiple4]] and [[obj_SetMultiple5]].
!
! Examples
!
! - [test 1](|classes|STScalarFieldLis/examples/SetMultiple_test_1.F90)
!
! See also: [[obj_GetMultiple1]]

INTERFACE
  MODULE SUBROUTINE obj_SetMultiple1(obj, indx, VALUE, scale, addContribution)
    CLASS(STScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time scalar field
    INTEGER(I4B), INTENT(IN) :: indx(:)
    !! indices, `SIZE(indx) = SIZE(VALUE)`
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values, entry `indx(i)` receives `scale * VALUE(i)`
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! scale, default 1
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! add (true) or set (false, default)
  END SUBROUTINE obj_SetMultiple1
END INTERFACE

!----------------------------------------------------------------------------
!                                                      SetMultiple@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: Set or add values in a range
!
! Sets a range of the field to `scale` times the first values of an
! array.
! The range `istart:iend:stride` of `obj` receives `VALUE(1:tsize)`.
! Here `tsize` is `(iend - istart) / stride + 1`.
!
! If `addContribution` is true, it adds the values instead.
!
! Examples
!
! - [test 1](|classes|STScalarFieldLis/examples/SetMultiple_test_1.F90)
!
! See also: [[obj_GetMultiple2]], [[obj_SetMultiple3]]

INTERFACE
  MODULE SUBROUTINE obj_SetMultiple2(obj, istart, iend, stride, VALUE, &
                                     scale, addContribution)
    CLASS(STScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time scalar field
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! range of entries of `obj`
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values, `SIZE(VALUE) >= (iend - istart) / stride + 1`
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! scale, default 1
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! add (true) or set (false, default)
  END SUBROUTINE obj_SetMultiple2
END INTERFACE

!----------------------------------------------------------------------------
!                                                      SetMultiple@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: Set or add a range of an array in a range
!
! Sets a range of the field to `scale` times a range of an array.
! The range `istart:iend:stride` of `obj` receives the range
! `istart_value:iend_value:stride_value` of `VALUE`.
! The two ranges must have the same number of entries.
!
! If `addContribution` is true, it adds the values instead.
!
! Examples
!
! - [test 2](|classes|STScalarFieldLis/examples/SetMultiple_test_2.F90)
!
! See also: [[obj_SetMultiple2]], [[obj_GetMultiple3]]

INTERFACE
  MODULE SUBROUTINE obj_SetMultiple3(obj, istart, iend, stride, VALUE, &
                                     istart_value, iend_value, stride_value, &
                                     scale, addContribution)
    CLASS(STScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time scalar field
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! range of entries of `obj`
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values
    INTEGER(I4B), INTENT(IN) :: istart_value, iend_value, stride_value
    !! range of entries of `VALUE`, the same size as the range of `obj`
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! scale, default 1
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! add (true) or set (false, default)
  END SUBROUTINE obj_SetMultiple3
END INTERFACE

!----------------------------------------------------------------------------
!                                                      SetMultiple@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: Set or add one value in a range
!
! Sets every entry in the range `istart:iend:stride` to `scale * VALUE`.
! If `addContribution` is true, it adds `scale * VALUE` to each entry.
!
! Examples
!
! - [test 2](|classes|STScalarFieldLis/examples/SetMultiple_test_2.F90)
!
! See also: [[obj_SetAll]]

INTERFACE
  MODULE SUBROUTINE obj_SetMultiple4(obj, istart, iend, stride, VALUE, &
                                     scale, addContribution)
    CLASS(STScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time scalar field
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! range of entries of `obj`
    REAL(DFP), INTENT(IN) :: VALUE
    !! one value for all entries in the range
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! scale, default 1
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! add (true) or set (false, default)
  END SUBROUTINE obj_SetMultiple4
END INTERFACE

!----------------------------------------------------------------------------
!                                                      SetMultiple@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: Set or add a range of another node field in a range
!
! Sets a range of the field to `scale` times a range of another node
! field `VALUE`.
! The range `istart:iend:stride` of `obj` receives the range
! `istart_value:iend_value:stride_value` of `VALUE`.
! The two ranges must have the same number of entries.
!
! If `addContribution` is true, it adds the values instead.
!
! The engine of `VALUE` sets how the values move.
!
! - If `VALUE` is a native field, the call reads its values directly.
! - If `VALUE` is a LIS field, LIS moves the values with no extra copy.
! - For any other engine, the call first copies the range of `VALUE`
!   to a work array.
!
! @note
! `obj` and `VALUE` can be the same LIS field.
! The two ranges must not overlap.
! @endnote
!
! Examples
!
! - [test 1](|classes|STScalarFieldLis/examples/SetMultiple_test_1.F90)
!
! See also: [[obj_SetMultiple3]], [[obj_GetMultiple4]]

INTERFACE
  MODULE SUBROUTINE obj_SetMultiple5(obj, istart, iend, stride, VALUE, &
                                     istart_value, iend_value, stride_value, &
                                     scale, addContribution)
    CLASS(STScalarFieldLis_), TARGET, INTENT(INOUT) :: obj
    !! LIS space-time scalar field
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! range of entries of `obj`
    CLASS(AbstractNodeField_), TARGET, INTENT(INOUT) :: VALUE
    !! node field that supplies the values
    INTEGER(I4B), INTENT(IN) :: istart_value, iend_value, stride_value
    !! range of entries of `VALUE`
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! scale, default 1
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! add (true) or set (false, default)
  END SUBROUTINE obj_SetMultiple5
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetPointer@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: Not available, returns NULL
!
! The field keeps its values in a LIS vector, so no Fortran array
! holds them. The result is always `NULL()`.
! In a debug build, the call also raises an error.
! Use `GetMultiple` to read the values.
!
! See also: [[obj_GetMultiple2]]

INTERFACE
  MODULE FUNCTION obj_GetPointer(obj) RESULT(ans)
    CLASS(STScalarFieldLis_), TARGET, INTENT(IN) :: obj
    !! LIS space-time scalar field
    REAL(DFP), POINTER :: ans(:)
    !! always NULL
  END FUNCTION obj_GetPointer
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Size@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: Number of values of the field
!
! Returns the number of values stored on this process.
! For a serial field, this is the number of space DOFs times the number
! of time components.
!
! Examples
!
! - [test 1](|classes|STScalarFieldLis/examples/Initiate_test_1.F90)
!
! See also: [[obj_GetMultiple2]]

INTERFACE
  MODULE FUNCTION obj_Size(obj, dims) RESULT(ans)
    CLASS(STScalarFieldLis_), INTENT(IN) :: obj
    !! LIS space-time scalar field
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dims
    !! not used
    INTEGER(I4B) :: ans
    !! number of values
  END FUNCTION obj_Size
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetSingle@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: Get one value, `VALUE = obj(indx)`
!
! Returns the entry `indx` of the field in `VALUE`.
!
! Examples
!
! - [test 1](|classes|STScalarFieldLis/examples/SetMultiple_test_1.F90)
!
! See also: [[obj_SetSingle]]

INTERFACE
  MODULE SUBROUTINE obj_GetSingle(obj, indx, VALUE)
    CLASS(STScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time scalar field
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the entry, `1 <= indx <= obj%Size()`
    REAL(DFP), INTENT(OUT) :: VALUE
    !! value of the entry
  END SUBROUTINE obj_GetSingle
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetMultiple@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: Get the values at given indices
!
! Copies the entries of the field listed in `indx` into `VALUE`.
! Entry `i` of `VALUE` is the field entry `indx(i)`.
!
! Examples
!
! - [test 1](|classes|STScalarFieldLis/examples/SetMultiple_test_1.F90)
!
! See also: [[obj_SetMultiple1]]

INTERFACE
  MODULE SUBROUTINE obj_GetMultiple1(obj, indx, VALUE, tsize)
    CLASS(STScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time scalar field
    INTEGER(I4B), INTENT(IN) :: indx(:)
    !! indices of the entries
    REAL(DFP), INTENT(OUT) :: VALUE(:)
    !! values, `SIZE(VALUE) >= SIZE(indx)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written to `VALUE`, equal to `SIZE(indx)`
  END SUBROUTINE obj_GetMultiple1
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetMultiple@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: Get the values in a range
!
! Copies the entries `istart:iend:stride` of the field into
! `VALUE(1:tsize)`.
! The number of values is `tsize = (iend - istart) / stride + 1`.
!
! Examples
!
! - [test 1](|classes|STScalarFieldLis/examples/SetMultiple_test_1.F90)
! - [test 1](|classes|STScalarFieldLis/examples/AXPY_test_1.F90)
!   reads the field after each update
!
! See also: [[obj_SetMultiple2]], [[obj_GetMultiple3]]

INTERFACE
  MODULE SUBROUTINE obj_GetMultiple2(obj, istart, iend, stride, VALUE, tsize)
    CLASS(STScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time scalar field
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! first entry, last entry and step of the range of `obj`
    REAL(DFP), INTENT(OUT) :: VALUE(:)
    !! values, `SIZE(VALUE) >= tsize`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written to `VALUE`
  END SUBROUTINE obj_GetMultiple2
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetMultiple@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: Get the values in a range into a range of an array
!
! Copies the entries `istart:iend:stride` of the field into the entries
! `istart_value:iend_value:stride_value` of `VALUE`.
! Other entries of `VALUE` do not change.
!
! Both ranges must hold the same number of entries.
! The number of copied values is `(iend - istart) / stride + 1`.
!
! Changes:
!   - 2026-11-18: `VALUE` is now `INTENT(INOUT)`, was `INTENT(OUT)`.
!     Entries outside the range keep their values (#620).
!
! Examples
!
! - [test 1](|classes|STScalarFieldLis/examples/GetMultiple_test_1.F90)
!
! See also: [[obj_GetMultiple2]], [[obj_GetMultiple4]]

INTERFACE
  MODULE SUBROUTINE obj_GetMultiple3(obj, istart, iend, stride, VALUE, &
                                     istart_value, iend_value, stride_value, &
                                     tsize)
    CLASS(STScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time scalar field
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! first entry, last entry and step of the range of `obj`
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! array that receives the values in its range
    INTEGER(I4B), INTENT(IN) :: istart_value, iend_value, stride_value
    !! first entry, last entry and step of the range of `VALUE`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values copied into `VALUE`
  END SUBROUTINE obj_GetMultiple3
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetMultiple@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: Set or add scale times a range into a range of an array
!
! Reads the entries `istart:iend:stride` of the field. Writes them,
! times `scale`, into the entries `istart_value:iend_value:stride_value`
! of `VALUE`.
!
! If `addContribution` is true, it adds the scaled entries to `VALUE`.
! Otherwise it overwrites the range of `VALUE`.
!
! Other entries of `VALUE` do not change.
! Both ranges must hold the same number of entries.
!
! [[obj_SetMultiple5]] calls this method when its `VALUE` is a LIS field.
!
! Examples
!
! - [test 1](|classes|STScalarFieldLis/examples/GetMultiple_test_1.F90)
!
! See also: [[obj_GetMultiple3]], [[obj_SetMultiple5]]

INTERFACE
  MODULE SUBROUTINE obj_GetMultiple4(obj, istart, iend, stride, VALUE, &
                                     istart_value, iend_value, stride_value, &
                                     scale, addContribution)
    CLASS(STScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time scalar field
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! first entry, last entry and step of the range of `obj`
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! array that receives or accumulates the values
    INTEGER(I4B), INTENT(IN) :: istart_value, iend_value, stride_value
    !! first entry, last entry and step of the range of `VALUE`
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! factor applied to the entries of `obj`, default 1
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! if true, add to `VALUE`; if false, overwrite it; default false
  END SUBROUTINE obj_GetMultiple4
END INTERFACE

!----------------------------------------------------------------------------
!                                                            AXPY@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: obj = obj + scale * x
!
! Adds `scale * x` to the field.
!
! `x` must use the LIS engine and have the same size as `obj`.
! Debug builds check the engine.
!
! Examples
!
! - [test 1](|classes|STScalarFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_AXPY2]], [[obj_AXPY3]], [[obj_SCAL]]

INTERFACE
  MODULE SUBROUTINE obj_AXPY1(obj, x, scale)
    CLASS(STScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time scalar field, updated in place
    CLASS(AbstractNodeField_), INTENT(INOUT) :: x
    !! node field with the LIS engine
    REAL(DFP), INTENT(IN) :: scale
    !! factor of `x`
  END SUBROUTINE obj_AXPY1
END INTERFACE

!----------------------------------------------------------------------------
!                                                            AXPY@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: obj = obj + a1 * x1 + a2 * x2
!
! Adds `a1 * x1` and `a2 * x2` to the field.
!
! `x1` and `x2` must use the LIS engine and have the same size as `obj`.
! Debug builds check the engine.
!
! Examples
!
! - [test 1](|classes|STScalarFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_AXPY1]], [[obj_AXPY3]]

INTERFACE
  MODULE SUBROUTINE obj_AXPY2(obj, x1, x2, a1, a2)
    CLASS(STScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time scalar field, updated in place
    CLASS(AbstractNodeField_), INTENT(INOUT) :: x1
    !! first node field with the LIS engine
    CLASS(AbstractNodeField_), INTENT(INOUT) :: x2
    !! second node field with the LIS engine
    REAL(DFP), INTENT(IN) :: a1
    !! factor of `x1`
    REAL(DFP), INTENT(IN) :: a2
    !! factor of `x2`
  END SUBROUTINE obj_AXPY2
END INTERFACE

!----------------------------------------------------------------------------
!                                                            AXPY@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: obj = obj + a1 * x1 + a2 * x2 + a3 * x3
!
! Adds `a1 * x1`, `a2 * x2` and `a3 * x3` to the field.
!
! `x1`, `x2` and `x3` must use the LIS engine and have the same size as
! `obj`. Debug builds check the engine.
!
! Examples
!
! - [test 1](|classes|STScalarFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_AXPY1]], [[obj_AXPY2]]

INTERFACE
  MODULE SUBROUTINE obj_AXPY3(obj, x1, x2, x3, a1, a2, a3)
    CLASS(STScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time scalar field, updated in place
    CLASS(AbstractNodeField_), INTENT(INOUT) :: x1
    !! first node field with the LIS engine
    CLASS(AbstractNodeField_), INTENT(INOUT) :: x2
    !! second node field with the LIS engine
    CLASS(AbstractNodeField_), INTENT(INOUT) :: x3
    !! third node field with the LIS engine
    REAL(DFP), INTENT(IN) :: a1
    !! factor of `x1`
    REAL(DFP), INTENT(IN) :: a2
    !! factor of `x2`
    REAL(DFP), INTENT(IN) :: a3
    !! factor of `x3`
  END SUBROUTINE obj_AXPY3
END INTERFACE

!----------------------------------------------------------------------------
!                                                            SCAL@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: obj = scale * obj
!
! Multiplies every value of the field by `scale`.
!
! Examples
!
! - [test 1](|classes|STScalarFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_AXPY1]]

INTERFACE
  MODULE SUBROUTINE obj_SCAL(obj, scale)
    CLASS(STScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time scalar field, scaled in place
    REAL(DFP), INTENT(IN) :: scale
    !! factor applied to every value
  END SUBROUTINE obj_SCAL
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Copy@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: obj = obj2
!
! Copies all values of `obj2` into `obj`.
!
! `obj2` must use the same engine as `obj` and have the same size.
! Debug builds check the engine.
! To copy a field of another engine, use `Set(VALUE=obj2)`.
!
! Changes:
!   - 2026-11-15: debug check of the engine of obj2 (#617)
!
! Examples
!
! - [test 1](|classes|STScalarFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_Swap]]

INTERFACE
  MODULE SUBROUTINE obj_Copy(obj, obj2)
    CLASS(STScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time scalar field, receives the values of `obj2`
    CLASS(AbstractNodeField_), INTENT(IN) :: obj2
    !! node field with the same size and engine as `obj`
  END SUBROUTINE obj_Copy
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Swap@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: Swap the values of obj and obj2
!
! Exchanges the values of `obj` and `obj2`.
! After the call, `obj` holds the old values of `obj2`, and `obj2` holds
! the old values of `obj`.
!
! `obj2` must use the LIS engine and have the same size as `obj`.
! Debug builds check both conditions.
!
! Examples
!
! - [test 1](|classes|STScalarFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_Copy]]

INTERFACE
  MODULE SUBROUTINE obj_Swap(obj, obj2)
    CLASS(STScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time scalar field, receives the values of `obj2`
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj2
    !! node field with the LIS engine, receives the values of `obj`
  END SUBROUTINE obj_Swap
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Norm2@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: L2 norm of the values
!
! Returns the Euclidean norm of all values of the field.
!
! Formula:
!   $$ ans = \sqrt{\sum_i obj_i^2} $$
!
! Examples
!
! - [test 1](|classes|STScalarFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_Norm1]], [[obj_Normi]]

INTERFACE
  MODULE FUNCTION obj_Norm2(obj) RESULT(ans)
    CLASS(STScalarFieldLis_), INTENT(IN) :: obj
    !! LIS space-time scalar field
    REAL(DFP) :: ans
    !! L2 norm of the values of `obj`
  END FUNCTION obj_Norm2
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Norm1@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: L1 norm of the values
!
! Returns the L1 norm of all values of the field.
! This is the sum of the absolute values.
!
! Formula:
!   $$ ans = \sum_i |obj_i| $$
!
! Examples
!
! - [test 1](|classes|STScalarFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_Norm2]], [[obj_Normi]]

INTERFACE
  MODULE FUNCTION obj_Norm1(obj) RESULT(ans)
    CLASS(STScalarFieldLis_), INTENT(IN) :: obj
    !! LIS space-time scalar field
    REAL(DFP) :: ans
    !! L1 norm
  END FUNCTION obj_Norm1
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Normi@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: Infinity norm of the values
!
! Returns the infinity norm of all values of the field.
! This is the largest absolute value.
!
! Formula:
!   $$ ans = \max_i |obj_i| $$
!
! Examples
!
! - [test 1](|classes|STScalarFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_Norm1]], [[obj_Norm2]]

INTERFACE
  MODULE FUNCTION obj_Normi(obj) RESULT(ans)
    CLASS(STScalarFieldLis_), INTENT(IN) :: obj
    !! LIS space-time scalar field
    REAL(DFP) :: ans
    !! infinity norm
  END FUNCTION obj_Normi
END INTERFACE

!----------------------------------------------------------------------------
!                                                     DOT_PRODUCT@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: Dot product of obj and obj2
!
! Returns the dot product of the values of `obj` and `obj2`.
!
! @note
! `obj2` must use the LIS engine and have the same size as `obj`.
! @endnote
!
! Formula:
!   $$ ans = \sum_i obj_i \, obj2_i $$
!
! Examples
!
! - [test 1](|classes|STScalarFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_Norm2]]

INTERFACE
  MODULE FUNCTION obj_DOT_PRODUCT(obj, obj2) RESULT(ans)
    CLASS(STScalarFieldLis_), INTENT(IN) :: obj
    !! LIS space-time scalar field
    CLASS(AbstractNodeField_), INTENT(IN) :: obj2
    !! node field with the LIS engine
    REAL(DFP) :: ans
    !! dot product
  END FUNCTION obj_DOT_PRODUCT
END INTERFACE

!----------------------------------------------------------------------------
!                                                            PMUL@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: Entry by entry product, obj = obj1 * obj2
!
! Multiplies `obj1` and `obj2` entry by entry.
! The product replaces the values of `obj`.
!
! @note
! `obj1` and `obj2` must use the LIS engine and have the same size as
! `obj`.
! @endnote
!
! Formula:
!   $$ obj_i = obj1_i \, obj2_i $$
!
! Examples
!
! - [test 1](|classes|STScalarFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_Reciprocal]]

INTERFACE
  MODULE SUBROUTINE obj_PMUL(obj, obj1, obj2)
    CLASS(STScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time scalar field, result
    CLASS(AbstractNodeField_), INTENT(IN) :: obj1
    !! first node field with the LIS engine
    CLASS(AbstractNodeField_), INTENT(IN) :: obj2
    !! second node field with the LIS engine
  END SUBROUTINE obj_PMUL
END INTERFACE

!----------------------------------------------------------------------------
!                                                      Reciprocal@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: Entry by entry reciprocal, obj = 1 / obj
!
! Replaces each value of the field by its reciprocal.
!
! @warning
! No value may be zero.
! @endwarning
!
! Formula:
!   $$ obj_i = 1 / obj_i $$
!
! Examples
!
! - [test 1](|classes|STScalarFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_PMUL]]

INTERFACE
  MODULE SUBROUTINE obj_Reciprocal(obj)
    CLASS(STScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time scalar field
  END SUBROUTINE obj_Reciprocal
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE STScalarFieldLis_Class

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
! date: 2023-03-22
! summary: Scalar field with the LIS engine
!
! This module defines `ScalarFieldLis_`, a scalar field whose values
! are stored in a LIS vector. It also defines `ScalarFieldLisPointer_`.
! LIS is a library of iterative solvers for linear systems.
!
! See also: [[ScalarFieldLis_]], [[ScalarFieldLisPointer_]]

MODULE ScalarFieldLis_Class
USE AbstractField_Class, ONLY: AbstractField_
USE AbstractNodeField_Class, ONLY: AbstractNodeField_
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_, FEDOFPointer_
USE GlobalData, ONLY: DFP, I4B, LGT
USE HDF5File_Class, ONLY: HDF5File_
USE ScalarField_Class, ONLY: ScalarField_
USE TimeFEDOF_Class, ONLY: TimeFEDOF_, TimeFEDOFPointer_
IMPLICIT NONE
PRIVATE

PUBLIC :: ScalarFieldLis_
PUBLIC :: ScalarFieldLisPointer_

!----------------------------------------------------------------------------
!                                                           ScalarFieldLis_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Scalar field with the LIS engine (engine = "LIS_OMP")
!
! `ScalarFieldLis_` is a `ScalarField_` that keeps its values in a LIS
! vector. The component `lis_ptr` holds the vector. The Fortran vector
! `realVec` is not used for the values.
!
! The DOF data, FEDOFs and boundary conditions are the same as in
! `ScalarField_`. All methods of `ScalarField_` work, for example `Set`,
! `Get`, `SetByFunction`, `ApplyDirichletBC` and `ApplyBodySource`.
! They reach the values through `SetSingle`, `SetAll`, `SetMultiple`,
! `GetSingle` and `GetMultiple`, which this type overrides.
!
! The BLAS methods call the LIS vector routines. They are `AXPY`,
! `SCAL`, `COPY`, `Swap`, the norms, `DOT_PRODUCT`, `PMUL` and
! `Reciprocal`. Their field arguments must also use the LIS engine.
!
! `realVec` is allocated, but it is up to date only after `Display` or
! `Export`. These routines copy the LIS vector into it. `Import` copies
! `realVec` into the LIS vector. `GetPointer` is not available.
!
! @note
! Start the LIS library with `LisOmpEngine_%Initiate` before you
! initiate a field. Stop it with `LisOmpEngine_%DEALLOCATE` after you
! deallocate all fields.
! @endnote
!
! Changes:
!   - 2026-11-12: The `SetMultiple`, `GetMultiple` and `AXPY` bindings
!     are PUBLIC, so that they override the bindings of
!     `AbstractNodeField_`.
!
! See also: [[ScalarField_]], [[AbstractNodeField_]]

TYPE, EXTENDS(ScalarField_) :: ScalarFieldLis_
CONTAINS
  ! @ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate1 => obj_Initiate1
  !! Initiate an instance by copying another node field
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate2 => obj_Initiate2
  !! Initiate an instance of `ScalarFieldLis_` by passing arguments
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Destroy the LIS vector and deallocate the object
  FINAL :: obj_Final
  !! Finalizer

  ! @IOMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the object
  ! @HDF5Methods
  PROCEDURE, PUBLIC, PASS(obj) :: Export => obj_Export
  !! Export the field to an HDF5 file
  PROCEDURE, PUBLIC, PASS(obj) :: IMPORT => obj_Import
  !! Import the field from an HDF5 file

  ! @SetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: SetSingle => obj_SetSingle
  !! Set single entry
  PROCEDURE, PUBLIC, PASS(obj) :: SetAll => obj_SetAll
  !! Set all the values to a constant scalar value
  PROCEDURE, PUBLIC, PASS(obj) :: SetMultiple1 => obj_SetMultiple1
  !! Set multiple entries using indices
  PROCEDURE, PUBLIC, PASS(obj) :: SetMultiple2 => obj_SetMultiple2
  !! Set multiple entries in a range
  PROCEDURE, PUBLIC, PASS(obj) :: SetMultiple3 => obj_SetMultiple3
  !! Set multiple entries in a range from a range of value
  PROCEDURE, PUBLIC, PASS(obj) :: SetMultiple4 => obj_SetMultiple4
  !! Set multiple entries in a range to one value
  PROCEDURE, PUBLIC, PASS(obj) :: SetMultiple5 => obj_SetMultiple5
  !! Set multiple entries in a range from a range of another field
  PROCEDURE, PUBLIC, PASS(obj) :: Set8 => obj_Set8
  !! obj = obj + scale * obj2

  ! @GetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: GetPointer => obj_GetPointer
  !! Not available for `ScalarFieldLis_`, returns NULL
  PROCEDURE, PUBLIC, PASS(obj) :: Size => obj_Size
  !! Number of values of the field
  PROCEDURE, PUBLIC, PASS(obj) :: GetSingle => obj_GetSingle
  !! Get single entry
  PROCEDURE, PUBLIC, PASS(obj) :: GetMultiple1 => obj_GetMultiple1
  !! Get many values from indices
  PROCEDURE, PUBLIC, PASS(obj) :: GetMultiple2 => obj_GetMultiple2
  !! Get many values in a range
  PROCEDURE, PUBLIC, PASS(obj) :: GetMultiple3 => obj_GetMultiple3
  !! Get many values in a range into a range of value
  PROCEDURE, PUBLIC, PASS(obj) :: GetMultiple4 => obj_GetMultiple4
  !! value(range) = [value(range) +] scale * obj(range)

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
END TYPE ScalarFieldLis_

!----------------------------------------------------------------------------
!                                                    ScalarFieldLisPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Pointer to a ScalarFieldLis_ object
!
! Wraps a pointer to a `ScalarFieldLis_` so that you can make arrays
! of them. Each array element can point to a different field.
!
! See also: [[ScalarFieldLis_]]

TYPE :: ScalarFieldLisPointer_
  CLASS(ScalarFieldLis_), POINTER :: ptr => NULL()
  !! pointer to a LIS scalar field, null by default
END TYPE ScalarFieldLisPointer_

!----------------------------------------------------------------------------
!                                               Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-25
! summary: Initiate a LIS scalar field by copying another node field
!
! Makes `obj` a copy of the node field `obj2`.
! `obj` gets its own LIS vector, so changing `obj` never changes `obj2`.
!
! 1. If `obj` is initiated, it is deallocated first.
! 2. It copies the name, engine, sizes, DOF data, FEDOF pointers,
!    boundary condition pointers and `realVec` of `obj2`.
! 3. It creates a new LIS vector for `obj`.
! 4. It copies the values of `obj2` into the new vector.
!
! If `obj2` is a `ScalarFieldLis_`, the values come from its LIS vector.
! Otherwise they come from the copied `realVec`.
!
! The arguments `copyStructure` and `usePointer` are not used.
!
! Changes:
!   - 2026-11-12: The values of `obj2` are copied into the new LIS
!     vector. Before, the new vector was empty.
!
! Examples
!
! - [test 2](|classes|ScalarFieldLis/examples/Initiate_test_2.F90)
!   copy of a LIS field and of a native field
!
! See also: [[obj_Initiate2]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate1(obj, obj2, copyFull, copyStructure, &
                                  usePointer)
    CLASS(ScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS scalar field to be initiated
    CLASS(AbstractField_), INTENT(INOUT) :: obj2
    !! field to copy, it must be a child of `AbstractNodeField_`,
    !! for example `ScalarFieldLis_` or a native `ScalarField_`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: copyFull
    !! passed on to the node field copy
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: copyStructure
    !! not used
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: usePointer
    !! not used
  END SUBROUTINE obj_Initiate1
END INTERFACE

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-03
! summary: Initiate an instance of ScalarFieldLis_ by arguments
!
! Makes a LIS scalar field with one value for each DOF of `fedof`.
!
! 1. It sets the scalar field data with `Initiate` of `ScalarField_`.
! 2. It creates the LIS vector with the local size `local_n` and the
!    global size `global_n`.
! 3. It reads the range of the vector owned by this process into
!    `is` and `ie`.
!
! The engine of the field is always `"LIS_OMP"`, whatever `engine` you
! pass. The values live in the LIS vector.
!
! `ImportFromToml` with `engine = "LIS_OMP"` also calls this routine.
!
! @note
! Start the LIS library with `LisOmpEngine_%Initiate` before you call
! this routine.
! @endnote
!
! Changes:
!   - 2026-11-15: the engine is set to `"LIS_OMP"` (#625)
!
! Examples
!
! - [test 1](|classes|ScalarFieldLis/examples/Initiate_test_1.F90)
!
! See also: [[obj_Initiate1]], [[ScalarField_:obj_Initiate2]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate2(obj, name, engine, fedof, geofedof, &
                                  fieldType, comm, local_n, global_n)
    CLASS(ScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS scalar field
    CHARACTER(*), INTENT(IN) :: name
    !! name of the field
    CHARACTER(*), INTENT(IN) :: engine
    !! name of the engine, the field always uses `"LIS_OMP"`
    CLASS(FEDOF_), TARGET, INTENT(IN) :: fedof
    !! FEDOF of the field
    CLASS(FEDOF_), TARGET, INTENT(IN) :: geofedof
    !! FEDOF of the geometry
    INTEGER(I4B), INTENT(IN), OPTIONAL :: fieldType
    !! field type, default is `FIELD_TYPE_NORMAL`
    !! the options are `FIELD_TYPE_NORMAL` and `FIELD_TYPE_CONSTANT`
    INTEGER(I4B), INTENT(IN), OPTIONAL :: comm
    !! communication group
    !! Only needed for parallel environment
    INTEGER(I4B), INTENT(IN), OPTIONAL :: local_n
    !! local size of field on each processor
    !! Only needed for parallel environment
    INTEGER(I4B), INTENT(IN), OPTIONAL :: global_n
    !! global size of field on distributed on processors
    !! Only needed for parallel environment
  END SUBROUTINE obj_Initiate2
END INTERFACE

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-03
! summary: Destroy the LIS vector and deallocate the object
!
! Frees the LIS vector and the data of the node field.
! Afterwards the field is empty, and you can initiate it again.
!
! @note
! Call it before `LisOmpEngine_%DEALLOCATE`, which stops the LIS
! library.
! @endnote
!
! Examples
!
! - [test 1](|classes|ScalarFieldLis/examples/Deallocate_test_1.F90)
!   empty field, second call, and initiate again
!
! See also: [[obj_Initiate2]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(ScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS scalar field
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-03
! summary: Finalizer, calls `DEALLOCATE`
!
! The compiler calls this routine when a `ScalarFieldLis_` object goes
! out of scope. It calls `DEALLOCATE`.
!
! See also: [[obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(ScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS scalar field
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-15
! summary: Display the object
!
! Writes the field to the screen or to a unit.
!
! 1. It writes whether the LIS vector is available.
! 2. If the vector is not available, it stops here.
! 3. It copies the values of the LIS vector into `realVec`.
! 4. It displays the node field.
!
! The values of the field do not change.
!
! Examples
!
! - [test 1](|classes|ScalarFieldLis/examples/Display_test_1.F90)
!
! See also: [[obj_Export]]

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(ScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS scalar field, `realVec` gets the values of the LIS vector
    CHARACTER(*), INTENT(IN) :: msg
    !! message displayed first
    INTEGER(I4B), INTENT(IN), OPTIONAL :: unitno
    !! unit number, default is stdout
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Export@HDFMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-15
! summary: Export the field to an HDF5 file
!
! Writes the field to a group of an HDF5 file.
! The layout is the same as for a native node field.
! `Import` of `ScalarFieldLis_` and `Import` of `ScalarField_` can both
! read the group.
!
! The values live in the LIS vector. The routine first copies them into
! `realVec`, then it writes the field.
!
! In debug mode, the routine raises an error if the LIS vector is not
! available.
!
! Examples
!
! - [test 1](|classes|ScalarFieldLis/examples/Export_test_1.F90)
!   export, then read back into a native field
!
! See also: [[obj_Import]]

INTERFACE
  MODULE SUBROUTINE obj_Export(obj, hdf5, group)
    CLASS(ScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS scalar field, `realVec` gets the values of the LIS vector
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file, opened for writing
    CHARACTER(*), INTENT(IN) :: group
    !! group in the HDF5 file
  END SUBROUTINE obj_Export
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Import@HDFMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-15
! summary: Import the field from an HDF5 file
!
! Reads a LIS scalar field from a group of an HDF5 file.
! The group can come from a `ScalarFieldLis_` or from a native
! `ScalarField_`, because both use the same layout.
!
! 1. If `obj` is initiated, it is deallocated first.
! 2. It reads the name, sizes, DOF data and values from `group`.
! 3. It sets the FEDOF pointers from the arguments.
! 4. It creates a new LIS vector and copies the values into it.
!
! The engine of `obj` is always `"LIS_OMP"`.
!
! @note
! Start the LIS library with `LisOmpEngine_%Initiate` before you call
! this routine.
! @endnote
!
! Changes:
!   - 2026-11-13: The routine is available (before, it raised a WIP
!     error). `geofedof`, `geofedofs`, `timefedof` and `timefedofs` are
!     used, and the engine is set to `"LIS_OMP"`.
!
! Examples
!
! - [test 1](|classes|ScalarFieldLis/examples/Import_test_1.F90)
!   group written by a LIS field and by a native field
!
! See also: [[obj_Export]]

INTERFACE
  MODULE SUBROUTINE obj_Import(obj, hdf5, group, fedof, fedofs, timefedof, &
                               timefedofs, geofedof, geofedofs)
    CLASS(ScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS scalar field
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file, opened for reading
    CHARACTER(*), INTENT(IN) :: group
    !! group in the HDF5 file
    CLASS(FEDOF_), TARGET, INTENT(IN), OPTIONAL :: fedof, geofedof
    !! FEDOF of the field and FEDOF of the geometry
    TYPE(FEDOFPointer_), INTENT(IN), OPTIONAL :: fedofs(:), geofedofs(:)
    !! FEDOFs for multiple physical variables
    CLASS(TimeFEDOF_), TARGET, INTENT(IN), OPTIONAL :: timefedof
    !! TimeFEDOF object
    TYPE(TimeFEDOFPointer_), INTENT(IN), OPTIONAL :: timefedofs(:)
    !! TimeFEDOFs for multiple physical variables
  END SUBROUTINE obj_Import
END INTERFACE

!----------------------------------------------------------------------------
!                                                       SetSingle@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-28
! summary: Set or add one entry of the field
!
! Sets the entry `indx` to `scale * VALUE`.
!
! If `addContribution` is true, it adds `scale * VALUE` to the entry
! instead.
!
! Examples
!
! - [test 1](|classes|ScalarFieldLis/examples/SetMultiple_test_1.F90)
!
! See also: [[obj_GetSingle]], [[obj_SetAll]]

INTERFACE
  MODULE SUBROUTINE obj_SetSingle(obj, indx, VALUE, scale, addContribution)
    CLASS(ScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS scalar field
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the entry, `1 <= indx <= obj%Size()`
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
! date: 2024-06-03
! summary: Set or add one value to all entries of the field
!
! Sets every entry of the field to `scale * VALUE`.
!
! If `addContribution` is true, it adds `scale * VALUE` to every entry
! instead.
!
! The `Set` method of `ScalarField_` with a scalar `VALUE` calls this
! method.
!
! Changes:
!   - 2026-11-17: the add mode uses one LIS call on the whole vector.
!     Before, a loop over the local indices set the entries one by one.
!     It was slow and used local indices as global ones under MPI.
!
! Examples
!
! - [test 1](|classes|ScalarFieldLis/examples/Set_test_1.F90)
!
! See also: [[obj_SetSingle]]

INTERFACE
  MODULE SUBROUTINE obj_SetAll(obj, VALUE, scale, addContribution)
    CLASS(ScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS scalar field
    REAL(DFP), INTENT(IN) :: VALUE
    !! value to be set or added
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
! date: 2023-03-28
! summary: Set or add several entries given by their indices
!
! Sets the entry `indx(i)` to `scale * VALUE(i)` for each `i`.
!
! If `addContribution` is true, it adds `scale * VALUE(i)` to the entry
! instead.
!
! Examples
!
! - [test 1](|classes|ScalarFieldLis/examples/SetMultiple_test_1.F90)
!
! See also: [[obj_SetMultiple2]], [[obj_GetMultiple1]]

INTERFACE
  MODULE SUBROUTINE obj_SetMultiple1(obj, indx, VALUE, scale, addContribution)
    CLASS(ScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS scalar field
    INTEGER(I4B), INTENT(IN) :: indx(:)
    !! indices of the entries, SIZE(indx) = SIZE(VALUE)
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values, entry `indx(i)` gets `scale * VALUE(i)`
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
! date: 2023-03-28
! summary: Set or add the entries of an index range from a vector
!
! Sets the entries `istart`, `istart + stride`, ..., up to `iend` to
! `scale * VALUE(1)`, `scale * VALUE(2)`, and so on.
!
! If `addContribution` is true, it adds these numbers to the entries
! instead.
!
! The range has `(iend - istart) / stride + 1` entries.
!
! Examples
!
! - [test 1](|classes|ScalarFieldLis/examples/SetMultiple_test_1.F90)
!
! See also: [[obj_SetMultiple1]], [[obj_GetMultiple2]]

INTERFACE
  MODULE SUBROUTINE obj_SetMultiple2(obj, istart, iend, stride, VALUE, &
                                     scale, addContribution)
    CLASS(ScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS scalar field
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! first index, last index and step of the range of `obj`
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
! date: 2024-06-02
! summary: Set or add an index range from an index range of a vector
!
! Sets the entries `istart:iend:stride` of `obj` to `scale` times the
! entries `istart_value:iend_value:stride_value` of `VALUE`.
!
! If `addContribution` is true, it adds these numbers to the entries
! instead.
!
! Both ranges must have the same number of entries,
! `(iend - istart) / stride + 1`.
!
! Examples
!
! - [test 1](|classes|ScalarFieldLis/examples/SetMultiple_test_1.F90)
!
! See also: [[obj_SetMultiple2]], [[obj_GetMultiple3]]

INTERFACE
  MODULE SUBROUTINE obj_SetMultiple3(obj, istart, iend, stride, VALUE, &
                                     istart_value, iend_value, stride_value, &
                                     scale, addContribution)
    CLASS(ScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS scalar field
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! first index, last index and step of the range of `obj`
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values
    INTEGER(I4B), INTENT(IN) :: istart_value, iend_value, stride_value
    !! first index, last index and step of the range of `VALUE`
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
! date: 2023-03-28
! summary: Set or add one value to an index range
!
! Sets the entries `istart:iend:stride` to `scale * VALUE`.
!
! If `addContribution` is true, it adds `scale * VALUE` to these entries
! instead.
!
! Examples
!
! - [test 1](|classes|ScalarFieldLis/examples/SetMultiple_test_1.F90)
!
! See also: [[obj_SetMultiple2]], [[obj_SetAll]]

INTERFACE
  MODULE SUBROUTINE obj_SetMultiple4(obj, istart, iend, stride, VALUE, &
                                     scale, addContribution)
    CLASS(ScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS scalar field
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! first index, last index and step of the range of `obj`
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
! date: 2026-11-14
! summary: Set or add an index range from an index range of another field
!
! Sets `obj(istart:iend:stride)` to `scale` times
! `VALUE(istart_value:iend_value:stride_value)`.
!
! If `addContribution` is true, it adds these numbers to the entries
! instead.
!
! The number of entries comes from the range of `obj`. `VALUE` can be a
! node field of any engine. The method needs no temporary array when
! `VALUE` is a native field or a LIS field.
!
! @note
! `obj` and `VALUE` can be the same field. The two ranges must not
! overlap.
! @endnote
!
! Examples
!
! - [test 2](|classes|ScalarFieldLis/examples/SetMultiple_test_2.F90)
!
! See also: [[obj_SetMultiple3]], [[obj_GetMultiple4]]

INTERFACE
  MODULE SUBROUTINE obj_SetMultiple5(obj, istart, iend, stride, VALUE, &
                                     istart_value, iend_value, stride_value, &
                                     scale, addContribution)
    CLASS(ScalarFieldLis_), TARGET, INTENT(INOUT) :: obj
    !! LIS scalar field
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! first index, last index and step of the range of `obj`
    CLASS(AbstractNodeField_), TARGET, INTENT(INOUT) :: VALUE
    !! node field from which the values are taken
    INTEGER(I4B), INTENT(IN) :: istart_value, iend_value, stride_value
    !! first index, last index and step of the range of `VALUE`
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! scale, default 1
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! add (true) or set (false, default)
  END SUBROUTINE obj_SetMultiple5
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Set or add another scalar field, obj = scale * VALUE
!
! Sets `obj` to `scale * VALUE`.
!
! If `addContribution` is true, it adds `scale * VALUE` to `obj`
! instead.
!
! `VALUE` can be a `ScalarFieldLis_` or a native `ScalarField_`. Both
! fields must use the same `FEDOF`.
!
! The assignment `obj = VALUE` calls this method.
!
! @note
! In debug mode, the method raises an error if `obj` or `VALUE` is not
! initiated, or if `VALUE` has another type.
! @endnote
!
! Examples
!
! - [test 3](|classes|ScalarFieldLis/examples/Set_test_3.F90)
!
! See also: [[ScalarField_:obj_Set8]]

INTERFACE
  MODULE SUBROUTINE obj_Set8(obj, VALUE, scale, addContribution)
    CLASS(ScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS scalar field
    CLASS(ScalarField_), INTENT(INOUT) :: VALUE
    !! other scalar field, `ScalarFieldLis_` or `ScalarField_`
    REAL(DFP), INTENT(IN) :: scale
    !! scale
    LOGICAL(LGT), INTENT(IN) :: addContribution
    !! add (true) or set (false)
  END SUBROUTINE obj_Set8
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-23
! summary: Set

! INTERFACE
!   MODULE SUBROUTINE obj_Set9(obj, ivar, idof, VALUE, ivar_value, &
!                              idof_value, scale, addContribution)
!     CLASS(ScalarFieldLis_), INTENT(INOUT) :: obj
!     INTEGER(I4B), INTENT(IN) :: ivar
!     !! physical variable of obj
!     INTEGER(I4B), INTENT(IN) :: idof
!     !! local degree of freedom of physical variable ivar
!     CLASS(AbstractNodeField_), INTENT(IN) :: VALUE
!     !! right hand side in obj = value
!     INTEGER(I4B), INTENT(IN) :: ivar_value
!     !! physical variable of value
!     INTEGER(I4B), INTENT(IN) :: idof_value
!     !! local degree of freedom of physical variable ivar_value
!     REAL(DFP), OPTIONAL, INTENT(IN) :: scale
!     !! scale
!     LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
!     !! add or set
!   END SUBROUTINE obj_Set9
! END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetPointer@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-04
! summary: Not available, returns NULL
!
! Returns a null pointer.
!
! The values live in the LIS vector, so no Fortran pointer to them
! exists. In debug mode, the method also raises an error.
!
! Use `Get` or `GetMultiple` to read the values.
!
! Returns:
!   ans : REAL(DFP), POINTER - NULL
!
! See also: [[obj_GetMultiple2]]

INTERFACE
  MODULE FUNCTION obj_GetPointer(obj) RESULT(ans)
    CLASS(ScalarFieldLis_), TARGET, INTENT(IN) :: obj
    !! LIS scalar field
    REAL(DFP), POINTER :: ans(:)
    !! always NULL
  END FUNCTION obj_GetPointer
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Size@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-04
! summary: Number of values of the field
!
! Returns the number of values stored on this process.
!
! For a serial field, this is the total number of degrees of freedom of
! the `fedof`.
!
! Returns:
!   ans : INTEGER(I4B) - number of values
!
! Examples
!
! - [test 1](|classes|ScalarFieldLis/examples/Size_test_1.F90)
!
! See also: [[obj_Initiate2]]

INTERFACE
  MODULE FUNCTION obj_Size(obj, dims) RESULT(ans)
    CLASS(ScalarFieldLis_), INTENT(IN) :: obj
    !! LIS scalar field
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dims
    !! not used
    INTEGER(I4B) :: ans
    !! number of values
  END FUNCTION obj_Size
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetSingle@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-28
! summary: Get one entry of the field
!
! Returns the entry `indx` of the field in `VALUE`.
!
! Examples
!
! - [test 1](|classes|ScalarFieldLis/examples/GetMultiple_test_1.F90)
! - [test 2](|classes|ScalarFieldLis/examples/SetMultiple_test_1.F90)
!
! See also: [[obj_SetSingle]], [[obj_GetMultiple1]]

INTERFACE
  MODULE SUBROUTINE obj_GetSingle(obj, indx, VALUE)
    CLASS(ScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS scalar field
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the entry, `1 <= indx <= obj%Size()`
    REAL(DFP), INTENT(OUT) :: VALUE
    !! value of the entry
  END SUBROUTINE obj_GetSingle
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetMultiple@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-28
! summary: Get several entries given by their indices
!
! Copies the entry `indx(i)` of the field into `VALUE(i)` for each `i`.
!
! The indices can come in any order.
!
! Examples
!
! - [test 1](|classes|ScalarFieldLis/examples/GetMultiple_test_1.F90)
! - [test 2](|classes|ScalarFieldLis/examples/SetMultiple_test_1.F90)
!
! See also: [[obj_SetMultiple1]], [[obj_GetSingle]]

INTERFACE
  MODULE SUBROUTINE obj_GetMultiple1(obj, indx, VALUE, tsize)
    CLASS(ScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS scalar field
    INTEGER(I4B), INTENT(IN) :: indx(:)
    !! indices of the entries
    REAL(DFP), INTENT(OUT) :: VALUE(:)
    !! values, `SIZE(VALUE) >= SIZE(indx)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `VALUE`, equal to `SIZE(indx)`
  END SUBROUTINE obj_GetMultiple1
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetMultiple@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-28
! summary: Get the entries of an index range
!
! Copies the entries `istart`, `istart + stride`, ..., up to `iend` into
! `VALUE(1:tsize)`.
!
! The range has `(iend - istart) / stride + 1` entries.
!
! The `Get` method of `ScalarField_` with `VALUE` and `tsize` calls this
! method.
!
! Examples
!
! - [test 1](|classes|ScalarFieldLis/examples/GetMultiple_test_1.F90)
! - [test 2](|classes|ScalarFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_SetMultiple2]], [[obj_GetMultiple3]]

INTERFACE
  MODULE SUBROUTINE obj_GetMultiple2(obj, istart, iend, stride, VALUE, tsize)
    CLASS(ScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS scalar field
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! range of entries of `obj`
    REAL(DFP), INTENT(OUT) :: VALUE(:)
    !! values, `SIZE(VALUE) >= tsize`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `VALUE`
  END SUBROUTINE obj_GetMultiple2
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetMultiple@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-02
! summary: Get the entries of an index range into an index range of a vector
!
! Copies the entries `istart`, `istart + stride`, ..., up to `iend` into
! the entries `istart_value`, `istart_value + stride_value`, ... of
! `VALUE`.
!
! The other entries of `VALUE` keep their values.
!
! The range of `obj` has `(iend - istart) / stride + 1` entries. The
! range of `VALUE` must have the same number of entries.
!
! Changes:
!   - 2026-11-18: `VALUE` is `INTENT(INOUT)`, it was `INTENT(OUT)`. The
!     entries outside the range keep their values (#620).
!
! Examples
!
! - [test 1](|classes|ScalarFieldLis/examples/SetMultiple_test_1.F90)
!
! See also: [[obj_SetMultiple3]], [[obj_GetMultiple4]]

INTERFACE
  MODULE SUBROUTINE obj_GetMultiple3(obj, istart, iend, stride, VALUE, &
                                     istart_value, iend_value, stride_value, &
                                     tsize)
    CLASS(ScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS scalar field
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! range of entries of `obj`
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! values, this method writes the range given by the next argument
    INTEGER(I4B), INTENT(IN) :: istart_value, iend_value, stride_value
    !! range of entries of `VALUE`, same number of entries as the range
    !! of `obj`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `VALUE`
  END SUBROUTINE obj_GetMultiple3
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetMultiple@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: Get the scaled entries of an index range into a vector
!
! Multiplies the entries `istart`, `istart + stride`, ..., up to `iend`
! by `scale`. It writes the results in the entries `istart_value`,
! `istart_value + stride_value`, ... of `VALUE`.
!
! If `addContribution` is true, it adds the results to these entries
! instead.
!
! The other entries of `VALUE` keep their values.
!
! The range of `obj` has `(iend - istart) / stride + 1` entries. The
! range of `VALUE` must have the same number of entries.
!
! Examples
!
! - [test 1](|classes|ScalarFieldLis/examples/GetMultiple_test_1.F90)
! - [test 2](|classes|ScalarFieldLis/examples/SetMultiple_test_2.F90)
!
! See also: [[obj_GetMultiple3]], [[obj_SetMultiple5]]

INTERFACE
  MODULE SUBROUTINE obj_GetMultiple4(obj, istart, iend, stride, VALUE, &
                                     istart_value, iend_value, stride_value, &
                                     scale, addContribution)
    CLASS(ScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS scalar field
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! range of entries of `obj`
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! values, this method changes the range given by the next argument
    INTEGER(I4B), INTENT(IN) :: istart_value, iend_value, stride_value
    !! range of entries of `VALUE`, same number of entries as the range
    !! of `obj`
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! scale, default 1
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! add (true) or set (false, default)
  END SUBROUTINE obj_GetMultiple4
END INTERFACE

!----------------------------------------------------------------------------
!                                                          AXPY@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-17
! summary: obj = obj + scale * x
!
! Adds `scale * x` to the field `obj`.
!
! The field `x` must use the LIS engine and have the same size as `obj`.
! To use a field of another engine, copy it first with
! `Set(VALUE=x)`.
!
! Formula:
!   $$ obj = obj + s x $$
!
! Examples
!
! - [test 1](|classes|ScalarFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_AXPY2]], [[obj_AXPY3]], [[obj_SCAL]]

INTERFACE
  MODULE SUBROUTINE obj_AXPY1(obj, x, scale)
    CLASS(ScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS scalar field, it becomes `obj + scale * x`
    CLASS(AbstractNodeField_), INTENT(INOUT) :: x
    !! node field with the LIS engine
    REAL(DFP), INTENT(IN) :: scale
    !! scale of `x`
  END SUBROUTINE obj_AXPY1
END INTERFACE

!----------------------------------------------------------------------------
!                                                          AXPY@BlasMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2023-12-29
! summary: obj = obj + a1 * x1 + a2 * x2
!
! Adds `a1 * x1` and `a2 * x2` to the field `obj`.
!
! The fields `x1` and `x2` must use the LIS engine and have the same
! size as `obj`.
!
! Formula:
!   $$ obj = obj + a_1 x_1 + a_2 x_2 $$
!
! Examples
!
! - [test 1](|classes|ScalarFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_AXPY1]], [[obj_AXPY3]]

INTERFACE
  MODULE SUBROUTINE obj_AXPY2(obj, x1, x2, a1, a2)
    CLASS(ScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS scalar field, it becomes `obj + a1 * x1 + a2 * x2`
    CLASS(AbstractNodeField_), INTENT(INOUT) :: x1
    !! first node field with the LIS engine
    CLASS(AbstractNodeField_), INTENT(INOUT) :: x2
    !! second node field with the LIS engine
    REAL(DFP), INTENT(IN) :: a1
    !! scale of `x1`
    REAL(DFP), INTENT(IN) :: a2
    !! scale of `x2`
  END SUBROUTINE obj_AXPY2
END INTERFACE

!----------------------------------------------------------------------------
!                                                          AXPY@BlasMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2023-12-29
! summary: obj = obj + a1 * x1 + a2 * x2 + a3 * x3
!
! Adds `a1 * x1`, `a2 * x2` and `a3 * x3` to the field `obj`.
!
! The fields `x1`, `x2` and `x3` must use the LIS engine and have the
! same size as `obj`.
!
! Formula:
!   $$ obj = obj + a_1 x_1 + a_2 x_2 + a_3 x_3 $$
!
! Examples
!
! - [test 1](|classes|ScalarFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_AXPY1]], [[obj_AXPY2]]

INTERFACE
  MODULE SUBROUTINE obj_AXPY3(obj, x1, x2, x3, a1, a2, a3)
    CLASS(ScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS scalar field, it becomes `obj + a1 * x1 + a2 * x2 + a3 * x3`
    CLASS(AbstractNodeField_), INTENT(INOUT) :: x1
    !! first node field with the LIS engine
    CLASS(AbstractNodeField_), INTENT(INOUT) :: x2
    !! second node field with the LIS engine
    CLASS(AbstractNodeField_), INTENT(INOUT) :: x3
    !! third node field with the LIS engine
    REAL(DFP), INTENT(IN) :: a1
    !! scale of `x1`
    REAL(DFP), INTENT(IN) :: a2
    !! scale of `x2`
    REAL(DFP), INTENT(IN) :: a3
    !! scale of `x3`
  END SUBROUTINE obj_AXPY3
END INTERFACE

!----------------------------------------------------------------------------
!                                                          SCAL@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-17
! summary: Scale the field, obj = scale * obj
!
! Multiplies every entry of the field by `scale`.
!
! Examples
!
! - [test 1](|classes|ScalarFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_AXPY1]], [[obj_Copy]]

INTERFACE
  MODULE SUBROUTINE obj_SCAL(obj, scale)
    CLASS(ScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS scalar field, it becomes `scale * obj`
    REAL(DFP), INTENT(IN) :: scale
    !! scale
  END SUBROUTINE obj_SCAL
END INTERFACE

!----------------------------------------------------------------------------
!                                                          COPY@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-17
! summary: Copy the values, obj = obj2
!
! Copies the values of `obj2` into the field `obj`.
!
! The field `obj2` must use the LIS engine and have the same size as
! `obj`. A debug build checks the engine. To copy a field of another
! engine, use `Set(VALUE=obj2)`.
!
! Changes:
!   - 2026-11-15: debug check of the engine of `obj2` (#617)
!
! Examples
!
! - [test 1](|classes|ScalarFieldLis/examples/COPY_test_1.F90)
! - [test 2](|classes|ScalarFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_Swap]], [[obj_SCAL]]

INTERFACE
  MODULE SUBROUTINE obj_Copy(obj, obj2)
    CLASS(ScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS scalar field, it becomes a copy of `obj2`
    CLASS(AbstractNodeField_), INTENT(IN) :: obj2
    !! node field with the LIS engine and the same size as `obj`
  END SUBROUTINE obj_Copy
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Swap@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Swap the values of two node fields, obj <=> obj2
!
! Exchanges the nodal values of `obj` and `obj2`.
! Only the values move.
! The other components, such as the name and the DOF data, stay as they
! are.
! This method overrides `Swap` of `AbstractNodeField_`.
!
! @note
! Both fields must use the LIS engine and have the same size.
! @endnote
!
! In debug mode, the routine raises an error in these cases.
!
! 1. The two fields use different engines.
! 2. The LIS vector of `obj` or `obj2` is null.
! 3. The sizes of `obj` and `obj2` differ.
!
! Examples
!
! - [test 1](|classes|ScalarFieldLis/examples/AXPY_test_1.F90)
!   includes the swap
!
! See also: [[obj_Copy]]

INTERFACE
  MODULE SUBROUTINE obj_Swap(obj, obj2)
    CLASS(ScalarFieldLis_), INTENT(INOUT) :: obj
    !! first node field, on return it holds the values of `obj2`
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj2
    !! second node field with the LIS engine, on return it holds the
    !! values of `obj`
  END SUBROUTINE obj_Swap
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Norm2@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-24
! summary: Returns the L2 norm
!
! Returns the Euclidean norm of all values of the field.
! In debug mode, the routine raises an error if the LIS vector is null.
!
! Returns:
!   ans : REAL(DFP) - L2 norm of the values
!
! Formula:
!   $$ ans = \sqrt{\sum_i x_i^2} $$
!
! Examples
!
! - [test 1](|classes|ScalarFieldLis/examples/Norm2_test_1.F90)
!   also covers `Norm1`, `Normi`, `DOT_PRODUCT`, `PMUL` and `Reciprocal`
!
! See also: [[obj_Norm1]], [[obj_Normi]]

INTERFACE
  MODULE FUNCTION obj_Norm2(obj) RESULT(ans)
    CLASS(ScalarFieldLis_), INTENT(IN) :: obj
    !! LIS scalar field
    REAL(DFP) :: ans
    !! L2 norm
  END FUNCTION obj_Norm2
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Norm1@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-24
! summary: Returns the L1 norm (sum of absolute values)
!
! Returns the sum of the absolute values of the field.
! In debug mode, the routine raises an error if the LIS vector is null.
!
! Returns:
!   ans : REAL(DFP) - L1 norm of the values
!
! Formula:
!   $$ ans = \sum_i |x_i| $$
!
! Examples
!
! - [test 1](|classes|ScalarFieldLis/examples/Norm2_test_1.F90)
!
! See also: [[obj_Norm2]], [[obj_Normi]]

INTERFACE
  MODULE FUNCTION obj_Norm1(obj) RESULT(ans)
    CLASS(ScalarFieldLis_), INTENT(IN) :: obj
    !! LIS scalar field
    REAL(DFP) :: ans
    !! L1 norm
  END FUNCTION obj_Norm1
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Normi@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-24
! summary: Returns the infinity norm (largest absolute value)
!
! Returns the largest absolute value of the field.
! In debug mode, the routine raises an error if the LIS vector is null.
!
! @note
! With the OpenMP build, this method needs a LIS library built from the
! easifem fork `lis-latest` after 2026-11-14.
! Older builds can return a wrong result.
! @endnote
!
! Changes:
!   - 2026-11-14: Correct with the OpenMP build of LIS. Before, the
!     thread private maximum in `lis_vector_nrmi` was not initialised
!     and the result was wrong. Fixed in the easifem fork of LIS.
!
! Returns:
!   ans : REAL(DFP) - infinity norm of the values
!
! Formula:
!   $$ ans = \max_i |x_i| $$
!
! Examples
!
! - [test 1](|classes|ScalarFieldLis/examples/Norm2_test_1.F90)
!
! See also: [[obj_Norm1]], [[obj_Norm2]]

INTERFACE
  MODULE FUNCTION obj_Normi(obj) RESULT(ans)
    CLASS(ScalarFieldLis_), INTENT(IN) :: obj
    !! LIS scalar field
    REAL(DFP) :: ans
    !! infinity norm
  END FUNCTION obj_Normi
END INTERFACE

!----------------------------------------------------------------------------
!                                                   DOT_PRODUCT@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-27
! summary: Dot product of obj and obj2
!
! Returns the sum of the products of the entries of `obj` and `obj2`.
!
! @note
! `obj2` must use the LIS engine and have the same size as `obj`.
! @endnote
!
! In debug mode, the routine raises an error if the engines differ or
! if a LIS vector is null.
!
! Returns:
!   ans : REAL(DFP) - dot product
!
! Formula:
!   $$ ans = \sum_i x_i y_i $$
!
! Examples
!
! - [test 1](|classes|ScalarFieldLis/examples/Norm2_test_1.F90)
!
! See also: [[obj_Norm2]]

INTERFACE
  MODULE FUNCTION obj_DOT_PRODUCT(obj, obj2) RESULT(ans)
    CLASS(ScalarFieldLis_), INTENT(IN) :: obj
    !! LIS scalar field
    CLASS(AbstractNodeField_), INTENT(IN) :: obj2
    !! node field with the LIS engine
    REAL(DFP) :: ans
    !! dot product
  END FUNCTION obj_DOT_PRODUCT
END INTERFACE

!----------------------------------------------------------------------------
!                                                          PMUL@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-27
! summary: Entry by entry product, obj = obj1 * obj2
!
! Multiplies `obj1` and `obj2` entry by entry and stores the result in
! `obj`.
!
! @note
! `obj1` and `obj2` must use the LIS engine and have the same size as
! `obj`.
! @endnote
!
! In debug mode, the routine raises an error if the engines differ or
! if a LIS vector is null.
!
! Formula:
!   $$ obj_i = (obj1)_i (obj2)_i $$
!
! Examples
!
! - [test 1](|classes|ScalarFieldLis/examples/Norm2_test_1.F90)
!
! See also: [[obj_Reciprocal]]

INTERFACE
  MODULE SUBROUTINE obj_PMUL(obj, obj1, obj2)
    CLASS(ScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS scalar field, result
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
! date: 2023-12-27
! summary: Entry by entry reciprocal, obj = 1 / obj
!
! Replaces each entry of `obj` by its reciprocal.
!
! @warning
! No entry of `obj` may be zero.
! @endwarning
!
! In debug mode, the routine raises an error if the LIS vector is null.
!
! Formula:
!   $$ obj_i = 1 / obj_i $$
!
! Examples
!
! - [test 1](|classes|ScalarFieldLis/examples/Norm2_test_1.F90)
!
! See also: [[obj_PMUL]]

INTERFACE
  MODULE SUBROUTINE obj_Reciprocal(obj)
    CLASS(ScalarFieldLis_), INTENT(INOUT) :: obj
    !! LIS scalar field
  END SUBROUTINE obj_Reciprocal
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE ScalarFieldLis_Class

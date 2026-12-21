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
! summary: Vector field with the LIS engine
!
! This module defines `VectorFieldLis_`, a vector field whose values
! live in a LIS vector. It also defines `VectorFieldLisPointer_`, a
! pointer wrapper for arrays of such fields.
!
! See also: [[VectorField_]]

MODULE VectorFieldLis_Class
USE AbstractField_Class, ONLY: AbstractField_
USE AbstractNodeField_Class, ONLY: AbstractNodeField_
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDOF_Class, ONLY: FEDOFPointer_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
USE TimeFEDOF_Class, ONLY: TimeFEDOFPointer_
USE VectorField_Class, ONLY: VectorField_

IMPLICIT NONE
PRIVATE

PUBLIC :: VectorFieldLis_
PUBLIC :: VectorFieldLisPointer_

!----------------------------------------------------------------------------
!                                                             VectorFieldLis_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Vector field with the LIS engine
!
! `VectorFieldLis_` is a `VectorField_` that keeps its values in a LIS
! vector. You can pass the field to the LIS linear solvers.
! The type adds no components. The engine of the field is `"LIS_OMP"`.
!
! A vector field has one physical variable with `spaceCompo`
! components. The values are in DOF format. The field stores component
! 1 of all nodes, then component 2 of all nodes, and so on.
! Node `I` and space component `c` have the index `(c-1)*tNodes + I`.
!
! `Initiate`, `ImportFromToml` and `Import` create the LIS vector. Its
! size is `local_n`.
!
! The methods `SetSingle`, `SetAll`, `SetMultiple`, `GetSingle`,
! `GetMultiple` and the BLAS methods work on the LIS vector. The
! methods of `VectorField_` call them, so `Set`, `Get` and
! `ApplyDirichletBC` also work on the LIS vector.
!
! The field does not store its values in `realVec`. `GetPointer` is
! not available. `Display` and `Export` first copy the LIS vector into
! `realVec`.
!
! @note
! Start the LIS library before you initiate a field. Call
! `LisOmpEngine_%Initiate`, which calls `lis_initialize`.
! Stop it after you deallocate the fields. Call
! `LisOmpEngine_%DEALLOCATE`, which calls `lis_finalize`.
! @endnote
!
! Changes:
!   - 2026-11-15: Initiate and Import create the LIS vector; storage,
!     Get and BLAS methods work on the LIS vector (#571)
!
! See also: [[VectorField_]], [[STScalarFieldLis_]], [[AbstractNodeField_]]

TYPE, EXTENDS(VectorField_) :: VectorFieldLis_
CONTAINS
  PRIVATE

  ! CONSTRUCTOR:
  ! @ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate1 => obj_Initiate1
  !! Copy another node field and create the LIS vector
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate2 => obj_Initiate2
  !! Initiate the field and create the LIS vector
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Destroy the LIS vector and deallocate the object
  FINAL :: obj_Final
  !! Finalizer

  ! IO:
  ! @IOMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the content
  PROCEDURE, PUBLIC, PASS(obj) :: IMPORT => obj_Import
  !! Import the content
  PROCEDURE, PUBLIC, PASS(obj) :: Export => obj_Export
  !! Export the content

  ! SET:
  ! @SetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: SetSingle => obj_SetSingle
  !! Set or add one value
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
  PROCEDURE, PUBLIC, PASS(obj) :: Set13 => obj_Set13
  !! Copy another vector field, overrides `Set13` of `VectorField_`

  ! GET:
  ! @GetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Size => obj_Size
  !! Number of values of the field
  PROCEDURE, PUBLIC, PASS(obj) :: GetPointer => obj_GetPointer
  !! Not available, returns `NULL`
  PROCEDURE, PUBLIC, PASS(obj) :: GetSingle => obj_GetSingle
  !! Get one value
  PROCEDURE, PUBLIC, PASS(obj) :: GetMultiple1 => obj_GetMultiple1
  !! Get the values at given indices
  PROCEDURE, PUBLIC, PASS(obj) :: GetMultiple2 => obj_GetMultiple2
  !! Get the values in a range
  PROCEDURE, PUBLIC, PASS(obj) :: GetMultiple3 => obj_GetMultiple3
  !! Get the values in a range into a range of an array
  PROCEDURE, PUBLIC, PASS(obj) :: GetMultiple4 => obj_GetMultiple4
  !! Set or add `scale` times a range of the field into a range of an array

  ! BLAS:
  ! @BlasMethods
  PROCEDURE, PUBLIC, PASS(obj) :: AXPY1 => obj_AXPY1
  !! `obj = obj + scale * x`
  PROCEDURE, PUBLIC, PASS(obj) :: AXPY2 => obj_AXPY2
  !! `obj = obj + a1 * x1 + a2 * x2`
  PROCEDURE, PUBLIC, PASS(obj) :: AXPY3 => obj_AXPY3
  !! `obj = obj + a1 * x1 + a2 * x2 + a3 * x3`
  PROCEDURE, PUBLIC, PASS(obj) :: SCAL => obj_SCAL
  !! `obj = scale * obj`
  PROCEDURE, PUBLIC, PASS(obj) :: COPY => obj_Copy
  !! `obj = obj2`
  PROCEDURE, PUBLIC, PASS(obj) :: Swap => obj_Swap
  !! Swap the values of `obj` and `obj2`
  PROCEDURE, PUBLIC, PASS(obj) :: Norm2 => obj_Norm2
  !! L2 norm
  PROCEDURE, PUBLIC, PASS(obj) :: Norm1 => obj_Norm1
  !! L1 norm
  PROCEDURE, PUBLIC, PASS(obj) :: Normi => obj_Normi
  !! Infinity norm
  PROCEDURE, PUBLIC, PASS(obj) :: DOT_PRODUCT => obj_DOT_PRODUCT
  !! Dot product of `obj` and `obj2`
  PROCEDURE, PUBLIC, PASS(obj) :: PMUL => obj_PMUL
  !! `obj = obj1 * obj2`, entry by entry
  PROCEDURE, PUBLIC, PASS(obj) :: Reciprocal => obj_Reciprocal
  !! `obj = 1 / obj`, entry by entry
END TYPE VectorFieldLis_

!----------------------------------------------------------------------------
!                                                     VectorFieldLisPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Pointer to a `VectorFieldLis_`, used to make arrays of fields
!
! The component `ptr` points to a `VectorFieldLis_`. Use this type to
! build arrays of pointers to fields.

TYPE :: VectorFieldLisPointer_
  CLASS(VectorFieldLis_), POINTER :: ptr => NULL()
  !! pointer to a vector field with the LIS engine
END TYPE VectorFieldLisPointer_

!----------------------------------------------------------------------------
!                                                 Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-15
! summary: Initiate a LIS vector field by copying another node field
!
! Initiates the vector field as a copy of another node field.
!
! 1. It copies the field data of `obj2` into `obj`.
! 2. It creates a new LIS vector for `obj`.
! 3. It copies the values of `obj2` into the new LIS vector.
!
! The copy has its own LIS vector. Changing `obj` does not change
! `obj2`.
!
! If `obj2` uses the LIS engine, the method copies its LIS vector.
! Otherwise it copies `realVec` of `obj2` and sets the engine of `obj`
! to `"LIS_OMP"`.
!
! Examples
!
! - [test 1](|classes|VectorFieldLis/examples/Initiate_test_1.F90)
!   copies a LIS field
! - [test 2](|classes|VectorFieldLis/examples/Initiate_test_2.F90)
!   copies a native `VectorField_`
!
! See also: [[obj_Initiate2]], [[VectorField_:obj_Initiate1]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate1(obj, obj2, copyFull, copyStructure, &
                                  usePointer)
    CLASS(VectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS vector field to be initiated
    CLASS(AbstractField_), INTENT(INOUT) :: obj2
    !! field to copy, a child of `AbstractNodeField_`
    !! such as `VectorFieldLis_` or a native `VectorField_`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: copyFull
    !! passed to `Initiate1` of `VectorField_`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: copyStructure
    !! passed to `Initiate1` of `VectorField_`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: usePointer
    !! passed to `Initiate1` of `VectorField_`
  END SUBROUTINE obj_Initiate1
END INTERFACE

!----------------------------------------------------------------------------
!                                                 Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-15
! summary: Initiate a LIS vector field by arguments
!
! Initiates the vector field from its arguments.
!
! The method sets the field data for `spaceCompo` components. It then
! creates the LIS vector with local size `local_n` and global size
! `global_n`. The values of a new field are zero.
!
! The engine of the field is always `"LIS_OMP"`, whatever `engine` you
! give. The values live in the LIS vector.
!
! `ImportFromToml` with `engine = "LIS_OMP"` also calls this method.
!
! @note
! Start the LIS library before the call, with `LisOmpEngine_%Initiate`.
! @endnote
!
! Changes:
!   - 2026-11-15: the engine is set to `LIS_OMP` (#625)
!
! Examples
!
! - [test 1](|classes|VectorFieldLis/examples/Initiate_test_1.F90)
!
! See also: [[obj_Initiate1]], [[VectorField_:obj_Initiate2]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate2(obj, name, engine, fedof, geofedof, &
                                  spaceCompo, fieldType, comm, local_n, &
                                  global_n)
    CLASS(VectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS vector field
    CHARACTER(*), INTENT(IN) :: name
    !! name of the field
    CHARACTER(*), INTENT(IN) :: engine
    !! name of the engine, the field always uses `"LIS_OMP"`
    CLASS(FEDOF_), TARGET, INTENT(IN) :: fedof
    !! FEDOF of the field
    CLASS(FEDOF_), TARGET, INTENT(IN) :: geofedof
    !! FEDOF of the geometry
    INTEGER(I4B), INTENT(IN) :: spaceCompo
    !! number of space components
    INTEGER(I4B), INTENT(IN), OPTIONAL :: fieldType
    !! field type, default is `FIELD_TYPE_NORMAL`
    !! options are `FIELD_TYPE_NORMAL` and `FIELD_TYPE_CONSTANT`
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
!                                                            Size@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-25
! summary: Returns the local size of the vector field
!
! Returns the number of values of the field on the current processor.
!
! For a serial field, this is the number of nodes times `spaceCompo`.
! The argument `dims` is not used.
!
! Examples
!
! - [test 1](|classes|VectorFieldLis/examples/Initiate_test_1.F90)
!   checks the size after `Initiate`
!
! Returns:
!   ans : INTEGER(I4B) - local number of values, `obj%local_n`

INTERFACE
  MODULE FUNCTION obj_Size(obj, dims) RESULT(ans)
    CLASS(VectorFieldLis_), INTENT(IN) :: obj
    !! vector field
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dims
    !! not used
    INTEGER(I4B) :: ans
    !! local number of values
  END FUNCTION obj_Size
END INTERFACE

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-25
! summary: Deallocate the data stored inside the VectorFieldLis_ obj
!
! Frees the data of the vector field.
!
! 1. It destroys the LIS vector.
! 2. It deallocates the data of the parent `VectorField_`.
!
! Afterwards the field is not initiated. You can initiate it again.
!
! Examples
!
! - [test 1](|classes|VectorFieldLis/examples/Deallocate_test_1.F90)
!   with an empty field and a second initiate
!
! See also: [[obj_Final]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(VectorFieldLis_), INTENT(INOUT) :: obj
    !! vector field
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                  Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-25
! summary: Finalizer of VectorFieldLis_
!
! Calls `DEALLOCATE` when a `VectorFieldLis_` goes out of scope.
!
! See also: [[obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(VectorFieldLis_), INTENT(INOUT) :: obj
    !! vector field
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-25
! summary: Display the content of [[VectorFieldLis_]]
!
! Prints the message `msg`, then the content of the vector field.
!
! 1. It prints `msg`.
! 2. It prints whether the LIS vector exists.
! 3. If the LIS vector exists, it copies the values into `realVec` and
!    prints the field data.
!
! If the LIS vector does not exist, the method prints nothing more.
!
! Examples
!
! - [test 1](|classes|VectorFieldLis/examples/Display_test_1.F90)
! - [test 2](|classes|VectorFieldLis/examples/Display_test_2.F90)
!   with an empty field and an initiated field
!
! See also: [[VectorField_:obj_Display]]

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(VectorFieldLis_), INTENT(INOUT) :: obj
    !! vector field, `realVec` is filled from the LIS vector
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed first
    INTEGER(I4B), INTENT(IN), OPTIONAL :: unitno
    !! unit number of the output file, default is stdout
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Import@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-25
! summary: Import the vector field from an HDF5 file
!
! Reads the vector field from a group of an open HDF5 file.
!
! 1. If `obj` is initiated, the method deallocates it first.
! 2. It reads the field data, `spaceCompo` and `idofs` from the file.
! 3. It sets the engine to `LIS_OMP`.
! 4. It creates the LIS vector and fills it with the values read.
!
! The file can come from a native `VectorField_`, because the engine
! is always set to `LIS_OMP`.
!
! The LIS library must be started before the call.
!
! Changes:
!   - 2026-11-15: Import is available; it calls the Import method of
!     `VectorField_` and creates the LIS vector (#571)
!
! Examples
!
! - [test 1](|classes|VectorFieldLis/examples/Import_test_1.F90)
!   imports files written by a LIS field and by a native field
!
! See also: [[obj_Export]], [[VectorField_:obj_Import]]

INTERFACE
  MODULE SUBROUTINE obj_Import(obj, hdf5, group, fedof, fedofs, timefedof, &
                               timefedofs, geofedof, geofedofs)
    CLASS(VectorFieldLis_), INTENT(INOUT) :: obj
    !! vector field
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file, open for reading
    CHARACTER(*), INTENT(IN) :: group
    !! group in the HDF5 file
    CLASS(FEDOF_), TARGET, INTENT(IN), OPTIONAL :: fedof, geofedof
    !! FEDOF of the field and of the geometry
    TYPE(FEDOFPointer_), INTENT(IN), OPTIONAL :: fedofs(:), geofedofs(:)
    !! FEDOFs of the physical variables, not used for a vector field
    CLASS(TimeFEDOF_), TARGET, INTENT(IN), OPTIONAL :: timefedof
    !! time FEDOF, passed to the Import method of `VectorField_`
    TYPE(TimeFEDOFPointer_), INTENT(IN), OPTIONAL :: timefedofs(:)
    !! time FEDOFs, passed to the Import method of `VectorField_`
  END SUBROUTINE obj_Import
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Export@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-25
! summary: Export the vector field to an HDF5 file
!
! Writes the vector field to a group of an open HDF5 file.
!
! The method first copies the values of the LIS vector into `realVec`.
! It then writes the field data, `spaceCompo`, `idofs` and the values.
!
! @note
! In the debug build, the method raises an error if the LIS vector does
! not exist.
! @endnote
!
! Examples
!
! - [test 1](|classes|VectorFieldLis/examples/Export_test_1.F90)
!   exports a field and reads it back
!
! See also: [[obj_Import]], [[VectorField_:obj_Export]]

INTERFACE
  MODULE SUBROUTINE obj_Export(obj, hdf5, group)
    CLASS(VectorFieldLis_), INTENT(INOUT) :: obj
    !! vector field, `realVec` is filled from the LIS vector
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file, open for writing
    CHARACTER(*), INTENT(IN) :: group
    !! group in the HDF5 file
  END SUBROUTINE obj_Export
END INTERFACE

!----------------------------------------------------------------------------
!                                                              Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-29
! summary: Copy another vector field, obj = VALUE
!
! Copies all values of the vector field `VALUE` into `obj`.
!
! `VALUE` can use any engine, native or LIS.
! Both fields must have the same size.
!
! @note
! Debug builds raise an error if a field is not initiated or the sizes
! differ.
! @endnote
!
! Changes:
!   - 2026-12-20: `VALUE` can be any child of `VectorField_`, see
!     easifem/classes#1281.
!   - 2026-11-15: override of Set13 of `VectorField_` (#571)
!
! Examples
!
! - [test 2](|classes|VectorFieldLis/examples/Set_test_2.F90)
!   copies between LIS and native fields
!
! See also: [[VectorField_:obj_Set13]]

INTERFACE
  MODULE SUBROUTINE obj_Set13(obj, VALUE)
    CLASS(VectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS vector field, receives the values
    CLASS(VectorField_), INTENT(INOUT) :: VALUE
    !! vector field to copy
  END SUBROUTINE obj_Set13
END INTERFACE

!----------------------------------------------------------------------------
!                                                        SetSingle@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: Set or add one value, obj(indx) = [obj(indx) +] scale * VALUE
!
! Sets one entry of the field to `scale * VALUE`.
!
! If `addContribution` is true, it adds `scale * VALUE` to the entry
! instead.
!
! The index `indx` counts the entries of the LIS vector. Entry `indx`
! belongs to node `I` and space component `c` when
! `indx = (c - 1) * tNodes + I`, with `tNodes` the number of nodes.
!
! Examples
!
! - [test 1](|classes|VectorFieldLis/examples/SetMultiple_test_1.F90)
!   shows `SetSingle` and `GetSingle`, set and add
!
! See also: [[obj_GetSingle]], [[obj_SetMultiple1]]

INTERFACE
  MODULE SUBROUTINE obj_SetSingle(obj, indx, VALUE, scale, addContribution)
    CLASS(VectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS vector field
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the entry, `1 <= indx <= obj%Size()`
    REAL(DFP), INTENT(IN) :: VALUE
    !! value
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! scale, default is 1
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! if true, add to the entry; default is false, which sets it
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
!
! If `addContribution` is true, it adds `scale * VALUE` to every entry
! instead.
!
! Changes:
!   - 2026-11-17: the add mode uses `lis_vector_shift`. Before, it used
!     a loop of `lis_vector_set_value` over the indices `1..local_n`.
!     The loop was slow. Under MPI it used local indices as global ones.
!
! Examples
!
! - [test 1](|classes|VectorFieldLis/examples/SetMultiple_test_1.F90)
!   sets all entries, then adds to them
!
! See also: [[obj_SetSingle]], [[obj_SetMultiple4]]

INTERFACE
  MODULE SUBROUTINE obj_SetAll(obj, VALUE, scale, addContribution)
    CLASS(VectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS vector field
    REAL(DFP), INTENT(IN) :: VALUE
    !! value to be set or add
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
! Sets the entries `indx(i)` of `obj` to `scale * VALUE(i)`.
!
! If `addContribution` is true, it adds `scale * VALUE(i)` to these
! entries instead.
!
! Examples
!
! - [test 1](|classes|VectorFieldLis/examples/SetMultiple_test_1.F90)
!   adds values at the entries 2, 7 and 12
!
! See also: [[obj_GetMultiple1]]

INTERFACE
  MODULE SUBROUTINE obj_SetMultiple1(obj, indx, VALUE, scale, addContribution)
    CLASS(VectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS vector field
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
!                                                      SetMultiple@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: Set or add values in a range
!
! Sets the entries `istart:iend:stride` of `obj` to `scale` times the
! first entries of `VALUE`.
!
! If `addContribution` is true, it adds these values to the entries
! instead.
!
! The method uses the first `(iend - istart) / stride + 1` entries of
! `VALUE`.
!
! Examples
!
! - [test 1](|classes|VectorFieldLis/examples/SetMultiple_test_1.F90)
!   sets the whole field from an array
!
! See also: [[obj_GetMultiple2]], [[obj_SetMultiple3]]

INTERFACE
  MODULE SUBROUTINE obj_SetMultiple2(obj, istart, iend, stride, VALUE, &
                                     scale, addContribution)
    CLASS(VectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS vector field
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
!                                                      SetMultiple@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: Set or add a range of an array in a range
!
! Sets the entries `istart:iend:stride` of `obj` to `scale` times the
! entries `istart_value:iend_value:stride_value` of the array `VALUE`.
!
! If `addContribution` is true, it adds these values to the entries
! instead.
!
! Examples
!
! - [test 2](|classes|VectorFieldLis/examples/SetMultiple_test_2.F90)
!   sets and adds a range, with strides and a scale
!
! See also: [[obj_SetMultiple2]], [[obj_GetMultiple3]]

INTERFACE
  MODULE SUBROUTINE obj_SetMultiple3(obj, istart, iend, stride, VALUE, &
                                     istart_value, iend_value, stride_value, &
                                     scale, addContribution)
    CLASS(VectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS vector field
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
!                                                      SetMultiple@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: Set or add one value in a range
!
! Sets the entries `istart:iend:stride` of `obj` to `scale * VALUE`.
!
! If `addContribution` is true, it adds `scale * VALUE` to these entries
! instead.
!
! Examples
!
! - [test 1](|classes|VectorFieldLis/examples/SetMultiple_test_1.F90)
!   sets one value in a range
!
! See also: [[obj_SetAll]]

INTERFACE
  MODULE SUBROUTINE obj_SetMultiple4(obj, istart, iend, stride, VALUE, &
                                     scale, addContribution)
    CLASS(VectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS vector field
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
!                                                      SetMultiple@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: Set or add a range of another node field in a range
!
! Sets the entries `istart:iend:stride` of `obj` to `scale` times the
! entries `istart_value:iend_value:stride_value` of the node field
! `VALUE`.
!
! If `addContribution` is true, it adds these values to the entries
! instead.
!
! `VALUE` can use the native engine, the LIS engine or another engine.
! The method works for each of them.
!
! `iend_value` is not used. The method computes the end of the range
! of `VALUE` from the number of entries in the range of `obj`.
!
! @note
! `obj` and `VALUE` can be the same field when the two ranges do not
! overlap.
! @endnote
!
! Examples
!
! - [test 1](|classes|VectorFieldLis/examples/SetMultiple_test_1.F90)
!   copies a range from a native field and from a LIS field
!
! See also: [[obj_SetMultiple3]], [[obj_GetMultiple4]]

INTERFACE
  MODULE SUBROUTINE obj_SetMultiple5(obj, istart, iend, stride, VALUE, &
                                     istart_value, iend_value, stride_value, &
                                     scale, addContribution)
    CLASS(VectorFieldLis_), TARGET, INTENT(INOUT) :: obj
    !! LIS vector field
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! range of entries of obj
    CLASS(AbstractNodeField_), TARGET, INTENT(INOUT) :: VALUE
    !! node field from which the values are taken
    INTEGER(I4B), INTENT(IN) :: istart_value, iend_value, stride_value
    !! range of entries of VALUE, `iend_value` is not used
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
! Returns a null pointer. A `VectorFieldLis_` keeps its values in the
! LIS vector, so there is no array to point to.
!
! @note
! In the debug build, the method also raises an error. Use `GetMultiple`
! to read the values.
! @endnote
!
! See also: [[obj_GetMultiple2]]

INTERFACE
  MODULE FUNCTION obj_GetPointer(obj) RESULT(ans)
    CLASS(VectorFieldLis_), TARGET, INTENT(IN) :: obj
    !! LIS vector field
    REAL(DFP), POINTER :: ans(:)
    !! always NULL
  END FUNCTION obj_GetPointer
END INTERFACE


!----------------------------------------------------------------------------
!                                                        GetSingle@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: Get one value, VALUE = obj(indx)
!
! Returns the entry `indx` of the field in `VALUE`.
!
! The index `indx` counts the entries of the LIS vector, as in
! [[obj_SetSingle]].
!
! Examples
!
! - [test 1](|classes|VectorFieldLis/examples/SetMultiple_test_1.F90)
!   sets and gets one entry
!
! See also: [[obj_SetSingle]]

INTERFACE
  MODULE SUBROUTINE obj_GetSingle(obj, indx, VALUE)
    CLASS(VectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS vector field
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the entry, 1 <= indx <= `obj%Size()`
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
! Copies the entries `indx(i)` of `obj` into `VALUE(i)`.
!
! The method returns the number of entries copied, `SIZE(indx)`, in
! `tsize`.
!
! Examples
!
! - [test 1](|classes|VectorFieldLis/examples/SetMultiple_test_1.F90)
!   gets the entries 2, 7 and 12
!
! See also: [[obj_SetMultiple1]]

INTERFACE
  MODULE SUBROUTINE obj_GetMultiple1(obj, indx, VALUE, tsize)
    CLASS(VectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS vector field
    INTEGER(I4B), INTENT(IN) :: indx(:)
    !! indices of the entries
    REAL(DFP), INTENT(OUT) :: VALUE(:)
    !! values, SIZE(VALUE) >= SIZE(indx)
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in VALUE, SIZE(indx)
  END SUBROUTINE obj_GetMultiple1
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetMultiple@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: Get the values in a range
!
! Copies the entries `istart:iend:stride` of `obj` into the first entries
! of `VALUE`.
!
! The number of entries copied is `tsize = (iend - istart) / stride + 1`.
! The method returns it in `tsize`.
!
! Examples
!
! - [test 1](|classes|VectorFieldLis/examples/SetMultiple_test_1.F90)
!   sets and gets the whole field
!
! See also: [[obj_SetMultiple2]], [[obj_GetMultiple3]]

INTERFACE
  MODULE SUBROUTINE obj_GetMultiple2(obj, istart, iend, stride, VALUE, tsize)
    CLASS(VectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS vector field
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! range of entries of obj
    REAL(DFP), INTENT(OUT) :: VALUE(:)
    !! values, SIZE(VALUE) >= tsize
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in VALUE
  END SUBROUTINE obj_GetMultiple2
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetMultiple@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: Get the values in a range into a range of an array
!
! Copies the entries `istart:iend:stride` of `obj` into the entries
! `istart_value:iend_value:stride_value` of `VALUE`.
!
! Both ranges must hold the same number of entries.
! The method returns this number in `tsize`.
! It does not change the other entries of `VALUE`.
!
! Changes:
!   - 2026-11-18: `VALUE` is `INTENT(INOUT)`. Before, it was
!     `INTENT(OUT)`. The entries outside the range now keep their
!     values (#620).
!
! Examples
!
! - [test 2](|classes|VectorFieldLis/examples/SetMultiple_test_2.F90)
!   copies a range of the field into a range of an array
!
! See also: [[obj_GetMultiple2]], [[obj_GetMultiple4]]

INTERFACE
  MODULE SUBROUTINE obj_GetMultiple3(obj, istart, iend, stride, VALUE, &
                                     istart_value, iend_value, stride_value, &
                                     tsize)
    CLASS(VectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS vector field
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! range of entries of obj
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! values, entries `istart_value:iend_value:stride_value` are written
    INTEGER(I4B), INTENT(IN) :: istart_value, iend_value, stride_value
    !! range of entries of VALUE, same number of entries as obj range
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in VALUE
  END SUBROUTINE obj_GetMultiple3
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetMultiple@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: Set or add scale times a range into a range of an array
!
! Sets the entries `istart_value:iend_value:stride_value` of `VALUE` to
! `scale * obj(istart:iend:stride)`.
!
! If `addContribution` is true, it adds `scale * obj(istart:iend:stride)`
! to those entries instead.
!
! Both ranges must hold the same number of entries.
! The other entries of `VALUE` do not change.
!
! The method [[obj_SetMultiple5]] calls this method when its `VALUE` is a
! LIS field.
!
! Examples
!
! - [test 2](|classes|VectorFieldLis/examples/SetMultiple_test_2.F90)
!   sets and adds a scaled range into a range of an array
!
! See also: [[obj_GetMultiple3]], [[obj_SetMultiple5]]

INTERFACE
  MODULE SUBROUTINE obj_GetMultiple4(obj, istart, iend, stride, VALUE, &
                                     istart_value, iend_value, stride_value, &
                                     scale, addContribution)
    CLASS(VectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS vector field
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! range of entries of obj
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! values are set or added in the range of VALUE
    INTEGER(I4B), INTENT(IN) :: istart_value, iend_value, stride_value
    !! range of entries of VALUE
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! scale, default 1
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! add (true) or set (false, default)
  END SUBROUTINE obj_GetMultiple4
END INTERFACE

!----------------------------------------------------------------------------
!                                                            AXPY@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: obj = obj + scale * x
!
! Adds `scale * x` to the field `obj`.
!
! The field `x` must use the same engine as `obj`.
! It must also have the same size as `obj`.
! To add a field of another engine, use `Set(VALUE=x)` instead.
!
! Examples
!
! - [test 1](|classes|VectorFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_AXPY2]], [[obj_AXPY3]], [[obj_SCAL]]

INTERFACE
  MODULE SUBROUTINE obj_AXPY1(obj, x, scale)
    CLASS(VectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS vector field, obj = obj + scale * x
    CLASS(AbstractNodeField_), INTENT(INOUT) :: x
    !! node field, same engine and size as `obj`
    REAL(DFP), INTENT(IN) :: scale
    !! scale of `x`
  END SUBROUTINE obj_AXPY1
END INTERFACE

!----------------------------------------------------------------------------
!                                                            AXPY@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: obj = obj + a1 * x1 + a2 * x2
!
! Adds `a1 * x1` and `a2 * x2` to the field `obj`.
!
! The fields `x1` and `x2` must use the same engine as `obj`.
! They must also have the same size as `obj`.
!
! Examples
!
! - [test 1](|classes|VectorFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_AXPY1]], [[obj_AXPY3]]

INTERFACE
  MODULE SUBROUTINE obj_AXPY2(obj, x1, x2, a1, a2)
    CLASS(VectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS vector field
    CLASS(AbstractNodeField_), INTENT(INOUT) :: x1
    !! first node field, same engine and size as `obj`
    CLASS(AbstractNodeField_), INTENT(INOUT) :: x2
    !! second node field, same engine and size as `obj`
    REAL(DFP), INTENT(IN) :: a1
    !! scale of `x1`
    REAL(DFP), INTENT(IN) :: a2
    !! scale of `x2`
  END SUBROUTINE obj_AXPY2
END INTERFACE

!----------------------------------------------------------------------------
!                                                            AXPY@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: obj = obj + a1 * x1 + a2 * x2 + a3 * x3
!
! Adds `a1 * x1`, `a2 * x2` and `a3 * x3` to the field `obj`.
!
! The fields `x1`, `x2` and `x3` must use the same engine as `obj`.
! They must also have the same size as `obj`.
!
! Examples
!
! - [test 1](|classes|VectorFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_AXPY1]], [[obj_AXPY2]]

INTERFACE
  MODULE SUBROUTINE obj_AXPY3(obj, x1, x2, x3, a1, a2, a3)
    CLASS(VectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS vector field
    CLASS(AbstractNodeField_), INTENT(INOUT) :: x1
    !! first node field, same engine and size as `obj`
    CLASS(AbstractNodeField_), INTENT(INOUT) :: x2
    !! second node field, same engine and size as `obj`
    CLASS(AbstractNodeField_), INTENT(INOUT) :: x3
    !! third node field, same engine and size as `obj`
    REAL(DFP), INTENT(IN) :: a1
    !! scale of `x1`
    REAL(DFP), INTENT(IN) :: a2
    !! scale of `x2`
    REAL(DFP), INTENT(IN) :: a3
    !! scale of `x3`
  END SUBROUTINE obj_AXPY3
END INTERFACE

!----------------------------------------------------------------------------
!                                                            SCAL@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: obj = scale * obj
!
! Multiplies every entry of the field `obj` by `scale`.
!
! Examples
!
! - [test 1](|classes|VectorFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_AXPY1]]

INTERFACE
  MODULE SUBROUTINE obj_SCAL(obj, scale)
    CLASS(VectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS vector field
    REAL(DFP), INTENT(IN) :: scale
    !! scale
  END SUBROUTINE obj_SCAL
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Copy@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: obj = obj2
!
! Copies all entries of `obj2` into the field `obj`.
!
! The field `obj2` must use the same engine as `obj`.
! It must also have the same size as `obj`.
! To copy a field of another engine, use `Set(VALUE=obj2)` instead.
!
! @note
! In debug mode, the method checks that `obj2` uses the same engine.
! @endnote
!
! Changes:
!   - 2026-11-15: debug check of the engine of `obj2` (#617)
!
! Examples
!
! - [test 1](|classes|VectorFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_Swap]]

INTERFACE
  MODULE SUBROUTINE obj_Copy(obj, obj2)
    CLASS(VectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS vector field, obj = obj2
    CLASS(AbstractNodeField_), INTENT(IN) :: obj2
    !! node field of the same size and engine
  END SUBROUTINE obj_Copy
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Swap@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: Swap the values of obj and obj2
!
! Exchanges the entries of the fields `obj` and `obj2`.
!
! The field `obj2` must use the same engine as `obj`.
! It must also have the same size as `obj`.
!
! Examples
!
! - [test 1](|classes|VectorFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_Copy]]

INTERFACE
  MODULE SUBROUTINE obj_Swap(obj, obj2)
    CLASS(VectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS vector field, on return it holds the values of `obj2`
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj2
    !! node field of the same engine and size, on return it holds the
    !! values of `obj`
  END SUBROUTINE obj_Swap
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Norm2@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: L2 norm of the values
!
! Returns the L2 norm of the field.
! This is the square root of the sum of the squared entries.
!
! Examples
!
! - [test 1](|classes|VectorFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_Norm1]], [[obj_Normi]]

INTERFACE
  MODULE FUNCTION obj_Norm2(obj) RESULT(ans)
    CLASS(VectorFieldLis_), INTENT(IN) :: obj
    !! LIS vector field
    REAL(DFP) :: ans
    !! L2 norm
  END FUNCTION obj_Norm2
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Norm1@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: L1 norm of the values
!
! Returns the L1 norm of the field.
! This is the sum of the absolute values of the entries.
!
! Examples
!
! - [test 1](|classes|VectorFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_Norm2]], [[obj_Normi]]

INTERFACE
  MODULE FUNCTION obj_Norm1(obj) RESULT(ans)
    CLASS(VectorFieldLis_), INTENT(IN) :: obj
    !! LIS vector field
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
! Returns the infinity norm of the field.
! This is the largest absolute value of the entries.
!
! Examples
!
! - [test 1](|classes|VectorFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_Norm1]], [[obj_Norm2]]

INTERFACE
  MODULE FUNCTION obj_Normi(obj) RESULT(ans)
    CLASS(VectorFieldLis_), INTENT(IN) :: obj
    !! LIS vector field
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
! Returns the dot product of the field `obj` and the field `obj2`.
!
! @note
! `obj2` must use the LIS engine. It must have the same size as `obj`.
! @endnote
!
! Examples
!
! - [test 1](|classes|VectorFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_Norm2]]

INTERFACE
  MODULE FUNCTION obj_DOT_PRODUCT(obj, obj2) RESULT(ans)
    CLASS(VectorFieldLis_), INTENT(IN) :: obj
    !! LIS vector field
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
! Multiplies `obj1` and `obj2` entry by entry and stores the result
! in `obj`.
!
! @note
! `obj1` and `obj2` must use the LIS engine. Both must have the same
! size as `obj`.
! @endnote
!
! Examples
!
! - [test 1](|classes|VectorFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_Reciprocal]]

INTERFACE
  MODULE SUBROUTINE obj_PMUL(obj, obj1, obj2)
    CLASS(VectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS vector field, result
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
! Replaces each entry of the field by its reciprocal.
!
! @warning
! The entries must not be zero.
! @endwarning
!
! Examples
!
! - [test 1](|classes|VectorFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_PMUL]]

INTERFACE
  MODULE SUBROUTINE obj_Reciprocal(obj)
    CLASS(VectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS vector field
  END SUBROUTINE obj_Reciprocal
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE VectorFieldLis_Class

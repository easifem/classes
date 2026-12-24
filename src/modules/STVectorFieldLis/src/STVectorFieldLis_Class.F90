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
! date: 2023-03-25
! summary: Space-time vector field data type with LIS engine is defined

MODULE STVectorFieldLis_Class
USE AbstractField_Class, ONLY: AbstractField_
USE AbstractNodeField_Class, ONLY: AbstractNodeField_
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDOF_Class, ONLY: FEDOFPointer_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE STVectorField_Class, ONLY: STVectorField_
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
USE TimeFEDOF_Class, ONLY: TimeFEDOFPointer_

IMPLICIT NONE
PRIVATE

PUBLIC :: STVectorFieldLis_
PUBLIC :: STVectorFieldLisPointer_

!----------------------------------------------------------------------------
!                                                          STVectorFieldLis_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-25
! summary: Space-time vector field with the LIS engine
!
! `STVectorFieldLis_` is a `STVectorField_` that keeps its values in a
! LIS vector, `lis_ptr` of `AbstractNodeField_`. You can use it with the LIS
! linear solvers, like `VectorFieldLis_` for `VectorField_`.
! The type has no components of its own. Its engine is `"LIS_OMP"`.
!
! The values have the layout of `STVectorField_`. For each time
! component `a` and space component `s`, the values of all nodes follow
! each other. The value of node `I`, space component `s` and time
! component `a` has the index `((a-1)*spaceCompo + (s-1))*tNodes + I`.
!
! `Initiate`, `ImportFromToml` and `Import` create the LIS vector.
! The set, get and BLAS methods work on this vector. The methods of
! `STVectorField_` call them, so they work on the LIS vector too.
!
! The values are not in `realVec`. `GetPointer` is not available.
! `Display` and `Export` copy the LIS vector into `realVec` first.
!
! @note
! Start the LIS library before you initiate a field, with
! `LisOmpEngine_%Initiate`. Stop it after you deallocate the fields,
! with `LisOmpEngine_%DEALLOCATE`.
! @endnote
!
! Changes:
!   - 2026-11-15: Initiate and Import create the LIS vector; storage,
!     Get and BLAS methods work on the LIS vector; Set16 is removed
!     (#628)
!
! See also: [[STVectorField_]], [[VectorFieldLis_]], [[STScalarFieldLis_]]

TYPE, EXTENDS(STVectorField_) :: STVectorFieldLis_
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
  !! Get scale times a range into a range of an array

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
END TYPE STVectorFieldLis_

!----------------------------------------------------------------------------
!                                                     STVectorFieldLisPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Pointer to a `STVectorFieldLis_`, to make arrays of fields

TYPE :: STVectorFieldLisPointer_
  CLASS(STVectorFieldLis_), POINTER :: ptr => NULL()
  !! pointer to a space-time vector field with LIS engine
END TYPE STVectorFieldLisPointer_

!----------------------------------------------------------------------------
!                                                 Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-15
! summary: Initiate a LIS space-time vector field by copying a field
!
! Initiates `obj` as a copy of `obj2` and creates a LIS vector for it.
! `obj` and `obj2` do not share the LIS vector.
!
! The method does these steps.
!
! 1. It copies the data of `obj2` into `obj`. The optional arguments
!    `copyFull`, `copyStructure` and `usePointer` control this step.
! 2. It creates a new LIS vector for `obj`.
! 3. It copies the values of `obj2` into the new LIS vector.
!
! If `obj2` uses the LIS engine, the values come from its LIS vector.
! Otherwise they come from its `realVec`. In that case the engine of
! `obj` becomes `"LIS_OMP"`.
!
! Examples
!
! - [test 1](|classes|STVectorFieldLis/examples/Initiate_test_1.F90)
!
! See also: [[obj_Initiate2]], [[STVectorField_:obj_Initiate1]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate1(obj, obj2, copyFull, copyStructure, &
                                  usePointer)
    CLASS(STVectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time vector field to be initiated
    CLASS(AbstractField_), INTENT(INOUT) :: obj2
    !! field to copy, a child of `AbstractNodeField_`
    !! (`STVectorFieldLis_` or a native `STVectorField_`)
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: copyFull
    !! passed to `Initiate1` of `STVectorField_`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: copyStructure
    !! passed to `Initiate1` of `STVectorField_`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: usePointer
    !! passed to `Initiate1` of `STVectorField_`
  END SUBROUTINE obj_Initiate1
END INTERFACE

!----------------------------------------------------------------------------
!                                                 Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-15
! summary: Initiate a LIS space-time vector field by arguments
!
! Initiates the field and creates its LIS vector.
! The field has `spaceCompo` space components. The number of time
! components comes from `timefedof`, or from `timeCompo`.
! The values of the new vector are zero.
!
! The engine of the field is always `"LIS_OMP"`, whatever you pass in
! `engine`. The values live in the LIS vector.
!
! `ImportFromToml` with `engine = "LIS_OMP"` also calls this method.
!
! @note
! Start the LIS library before you call this method, with
! `LisOmpEngine_%Initiate`.
! @endnote
!
! Changes:
!   - 2026-11-15: the engine is set to LIS_OMP (#625)
!
! Examples
!
! - [test 1](|classes|STVectorFieldLis/examples/Initiate_test_1.F90)
!
! See also: [[obj_Initiate1]], [[STVectorField_:obj_Initiate2]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate2(obj, name, engine, fedof, geofedof, &
                                  spaceCompo, fieldType, comm, local_n, &
                                  global_n, timeCompo, timefedof)
    CLASS(STVectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time vector field
    CHARACTER(*), INTENT(IN) :: name
    !! name of the field
    CHARACTER(*), INTENT(IN) :: engine
    !! name of the engine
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
    !! communication group, needed in a parallel run
    INTEGER(I4B), INTENT(IN), OPTIONAL :: local_n
    !! local size of the field on each processor,
    !! needed in a parallel run
    INTEGER(I4B), INTENT(IN), OPTIONAL :: global_n
    !! global size of the field over all processors,
    !! needed in a parallel run
    INTEGER(I4B), INTENT(IN), OPTIONAL :: timeCompo
    !! number of time components, used when `timefedof` is absent
    !! or not initiated
    CLASS(TimeFEDOF_), TARGET, INTENT(IN), OPTIONAL :: timefedof
    !! FEDOF in time; if initiated, `timeCompo` is its total DOF
  END SUBROUTINE obj_Initiate2
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Size@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-25
! summary: Returns the local size of the space-time vector field
!
! Returns the number of values of the field on the current processor.
! In a serial run this is the number of nodes times `spaceCompo` times
! `timeCompo`. The argument `dims` is not used.
!
! Returns:
!   ans : INTEGER(I4B) - local number of values, `obj%local_n`
!
! Examples
!
! - [test 1](|classes|STVectorFieldLis/examples/Initiate_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_Size(obj, dims) RESULT(ans)
    CLASS(STVectorFieldLis_), INTENT(IN) :: obj
    !! LIS space-time vector field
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
! summary: Destroy the LIS vector and deallocate the field
!
! Destroys the LIS vector, then deallocates the data of `STVectorField_`.
!
! Afterwards the field is not initiated. `lis_ptr` is null, and
! `spaceCompo` and `timeCompo` are zero. You can initiate the field
! again. Calling `DEALLOCATE` on an empty field does nothing.
!
! Examples
!
! - [test 1](|classes|STVectorFieldLis/examples/Deallocate_test_1.F90)
!
! See also: [[obj_Final]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(STVectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time vector field
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                  Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-25
! summary: Finalizer of STVectorFieldLis_
!
! Calls `DEALLOCATE` when a `STVectorFieldLis_` goes out of scope.
!
! See also: [[obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(STVectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time vector field
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-25
! summary: Display the content of [[STVectorFieldLis_]]
!
! Prints `msg` and tells whether the LIS vector exists.
! If it exists, the method copies the values of the LIS vector into
! `realVec` and prints the field.
!
! Examples
!
! - [test 1](|classes|STVectorFieldLis/examples/Set_test_1.F90)
!   shows that `Display` keeps the values

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(STVectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time vector field, `realVec` gets the LIS values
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
! summary: Import the space-time vector field from an HDF5 file
!
! Reads the field from a group of an open HDF5 file.
! The file can come from a native `STVectorField_`.
! After the call the engine of the field is `"LIS_OMP"`.
!
! The method does these steps.
!
! 1. If `obj` is already initiated, it deallocates `obj`.
! 2. It destroys an existing LIS vector of `obj`.
! 3. It reads the node field data, `spaceCompo`, `timeCompo` and
!    `idofs` from the file.
! 4. It creates a new LIS vector and copies the values into it.
!
! Changes:
!   - 2026-11-15: Import is available; it calls the Import method of
!     STVectorField_ and creates the LIS vector (#631)
!
! Examples
!
! - [test 1](|classes|STVectorFieldLis/examples/Export_test_1.F90)
!
! See also: [[obj_Export]]

INTERFACE
  MODULE SUBROUTINE obj_Import(obj, hdf5, group, fedof, fedofs, timefedof, &
                               timefedofs, geofedof, geofedofs)
    CLASS(STVectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time vector field
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file, open for reading
    CHARACTER(*), INTENT(IN) :: group
    !! group in the HDF5 file
    CLASS(FEDOF_), TARGET, INTENT(IN), OPTIONAL :: fedof, geofedof
    !! FEDOF of the field and of the geometry
    TYPE(FEDOFPointer_), INTENT(IN), OPTIONAL :: fedofs(:), geofedofs(:)
    !! FEDOFs of the physical variables, passed to `STVectorField_`
    CLASS(TimeFEDOF_), TARGET, INTENT(IN), OPTIONAL :: timefedof
    !! time FEDOF, passed to `Import` of `STVectorField_`
    TYPE(TimeFEDOFPointer_), INTENT(IN), OPTIONAL :: timefedofs(:)
    !! time FEDOFs, passed to `Import` of `STVectorField_`
  END SUBROUTINE obj_Import
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Export@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-25
! summary: Export the space-time vector field to an HDF5 file
!
! Writes the field to a group of an open HDF5 file.
! The file holds the node field data, `spaceCompo`, `timeCompo`, the
! `idofs` and the values.
!
! The values live in the LIS vector.
! `Export` first copies them into `realVec`, then writes the field.
!
! In the debug build, it raises an error if the LIS vector does not
! exist.
!
! Examples
!
! - [test 1](|classes|STVectorFieldLis/examples/Export_test_1.F90)
!
! See also: [[obj_Import]]

INTERFACE
  MODULE SUBROUTINE obj_Export(obj, hdf5, group)
    CLASS(STVectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time vector field, `realVec` gets the LIS values
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file, open for writing
    CHARACTER(*), INTENT(IN) :: group
    !! group in the HDF5 file
  END SUBROUTINE obj_Export
END INTERFACE

!----------------------------------------------------------------------------
!                                                        SetSingle@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: Sets or adds one value of the field
!
! Sets `obj(indx)` to `scale * VALUE`.
!
! If `addContribution` is true, it adds `scale * VALUE` to `obj(indx)`
! instead.
!
! The index `indx` is the position of the value in the LIS vector.
! For node `I`, space component `s` and time component `a`, it is
! `((a-1)*spaceCompo + (s-1))*tNodes + I`. Here `spaceCompo` is the
! number of space components and `tNodes` is the number of nodes.
!
! Examples
!
! - [test 1](|classes|STVectorFieldLis/examples/SetMultiple_test_1.F90)
!
! See also: [[obj_GetSingle]], [[obj_SetMultiple1]]

INTERFACE
  MODULE SUBROUTINE obj_SetSingle(obj, indx, VALUE, scale, addContribution)
    CLASS(STVectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time vector field
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the entry, from 1 to the size of `obj`
    REAL(DFP), INTENT(IN) :: VALUE
    !! value
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! scale, default 1
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! add (true) or set (false, default)
  END SUBROUTINE obj_SetSingle
END INTERFACE

!----------------------------------------------------------------------------
!                                                           SetAll@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: Sets or adds one value to all entries of the field
!
! Sets every entry of the field to `scale * VALUE`.
!
! If `addContribution` is true, it adds `scale * VALUE` to every entry
! instead.
!
! Changes:
!   - 2026-11-17: The add mode now uses `lis_vector_shift`.
!     Before, it looped over the indices 1 to `local_n` with
!     `lis_vector_set_value`. That was slow. Under MPI it also used
!     local indices as global ones.
!
! Examples
!
! - [test 1](|classes|STVectorFieldLis/examples/SetMultiple_test_1.F90)
!
! See also: [[obj_SetSingle]], [[obj_SetMultiple4]]

INTERFACE
  MODULE SUBROUTINE obj_SetAll(obj, VALUE, scale, addContribution)
    CLASS(STVectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time vector field
    REAL(DFP), INTENT(IN) :: VALUE
    !! value to set or to add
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
! summary: Sets or adds values at given indices
!
! Sets `obj(indx(i))` to `scale * VALUE(i)` for each `i`.
!
! If `addContribution` is true, it adds `scale * VALUE(i)` instead.
!
! Examples
!
! - [test 1](|classes|STVectorFieldLis/examples/SetMultiple_test_1.F90)
!
! See also: [[obj_GetMultiple1]]

INTERFACE
  MODULE SUBROUTINE obj_SetMultiple1(obj, indx, VALUE, scale, addContribution)
    CLASS(STVectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time vector field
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
! summary: Sets or adds values in a range of entries
!
! Sets the entries `istart:iend:stride` of `obj` to
! `scale * VALUE(1:tsize)`.
!
! The number of entries is `tsize = (iend - istart) / stride + 1`.
!
! If `addContribution` is true, it adds the values instead.
!
! Examples
!
! - [test 1](|classes|STVectorFieldLis/examples/SetMultiple_test_1.F90)
! - [test 2](|classes|STVectorFieldLis/examples/GetMultiple_test_1.F90)
!   with strides larger than 1
!
! See also: [[obj_GetMultiple2]], [[obj_SetMultiple3]]

INTERFACE
  MODULE SUBROUTINE obj_SetMultiple2(obj, istart, iend, stride, VALUE, &
                                     scale, addContribution)
    CLASS(STVectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time vector field
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! range of entries of obj
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values, size at least `(iend - istart) / stride + 1`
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
! summary: Sets or adds a range of an array in a range of entries
!
! Sets the entries `istart:iend:stride` of `obj` to
! `scale * VALUE(istart_value:iend_value:stride_value)`.
!
! The number of entries is `tsize = (iend - istart) / stride + 1`.
! The range of `VALUE` must have the same number of entries.
!
! If `addContribution` is true, it adds the values instead.
!
! Examples
!
! - [test 1](|classes|STVectorFieldLis/examples/SetMultiple_test_1.F90)
! - [test 2](|classes|STVectorFieldLis/examples/GetMultiple_test_1.F90)
!   with strides larger than 1
!
! See also: [[obj_SetMultiple2]], [[obj_GetMultiple3]]

INTERFACE
  MODULE SUBROUTINE obj_SetMultiple3(obj, istart, iend, stride, VALUE, &
                                     istart_value, iend_value, stride_value, &
                                     scale, addContribution)
    CLASS(STVectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time vector field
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
! summary: Sets or adds one value in a range of entries
!
! Sets the entries `istart:iend:stride` of `obj` to `scale * VALUE`.
!
! If `addContribution` is true, it adds `scale * VALUE` instead.
!
! Examples
!
! - [test 1](|classes|STVectorFieldLis/examples/SetMultiple_test_1.F90)
! - [test 2](|classes|STVectorFieldLis/examples/GetMultiple_test_1.F90)
!   with strides larger than 1
!
! See also: [[obj_SetAll]]

INTERFACE
  MODULE SUBROUTINE obj_SetMultiple4(obj, istart, iend, stride, VALUE, &
                                     scale, addContribution)
    CLASS(STVectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time vector field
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
! summary: Sets or adds a range of another node field in a range
!
! Sets the entries `istart:iend:stride` of `obj` to
! `scale * VALUE(istart_value:iend_value:stride_value)`.
! Here `VALUE` is another node field.
!
! If `addContribution` is true, it adds the values instead.
!
! The engine of `VALUE` decides how the values move.
!
! - Native engine: it uses the values of `VALUE` without a copy.
! - LIS engine: LIS moves the values directly, without a copy.
! - Any other engine: the range of `VALUE` goes first into a
!   temporary array of `obj`, and from there into `obj`.
!
! @note
! `obj` and `VALUE` can be the same field with the LIS engine. The two
! ranges must not overlap.
! @endnote
!
! Examples
!
! - [test 1](|classes|STVectorFieldLis/examples/SetMultiple_test_1.F90)
! - [test 2](|classes|STVectorFieldLis/examples/GetMultiple_test_1.F90)
!   with strides larger than 1
!
! See also: [[obj_SetMultiple3]], [[obj_GetMultiple4]]

INTERFACE
  MODULE SUBROUTINE obj_SetMultiple5(obj, istart, iend, stride, VALUE, &
                                     istart_value, iend_value, stride_value, &
                                     scale, addContribution)
    CLASS(STVectorFieldLis_), TARGET, INTENT(INOUT) :: obj
    !! LIS space-time vector field
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! range of entries of obj
    CLASS(AbstractNodeField_), TARGET, INTENT(INOUT) :: VALUE
    !! node field that supplies the values
    INTEGER(I4B), INTENT(IN) :: istart_value, iend_value, stride_value
    !! range of entries of VALUE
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
! summary: Not available, returns a null pointer
!
! The values live in the LIS vector, not in a Fortran array. The
! result is always a null pointer. In debug mode, the call also raises
! an error. Use `GetMultiple` instead.
!
! See also: [[obj_GetMultiple2]]

INTERFACE
  MODULE FUNCTION obj_GetPointer(obj) RESULT(ans)
    CLASS(STVectorFieldLis_), TARGET, INTENT(IN) :: obj
    !! LIS space-time vector field
    REAL(DFP), POINTER :: ans(:)
    !! always a null pointer
  END FUNCTION obj_GetPointer
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetSingle@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: Gets one value of the field
!
! Returns `obj(indx)` in `VALUE`.
!
! Examples
!
! - [test 1](|classes|STVectorFieldLis/examples/SetMultiple_test_1.F90)
!
! See also: [[obj_SetSingle]]

INTERFACE
  MODULE SUBROUTINE obj_GetSingle(obj, indx, VALUE)
    CLASS(STVectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time vector field
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the entry, from 1 to the size of `obj`
    REAL(DFP), INTENT(OUT) :: VALUE
    !! value of the entry
  END SUBROUTINE obj_GetSingle
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetMultiple@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: Gets the values at given indices
!
! Returns `obj(indx(i))` in `VALUE(i)` for each `i`.
!
! Examples
!
! - [test 1](|classes|STVectorFieldLis/examples/SetMultiple_test_1.F90)
!
! See also: [[obj_SetMultiple1]]

INTERFACE
  MODULE SUBROUTINE obj_GetMultiple1(obj, indx, VALUE, tsize)
    CLASS(STVectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time vector field
    INTEGER(I4B), INTENT(IN) :: indx(:)
    !! indices of the entries
    REAL(DFP), INTENT(OUT) :: VALUE(:)
    !! values, SIZE(VALUE) >= SIZE(indx)
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `VALUE`, equal to `SIZE(indx)`
  END SUBROUTINE obj_GetMultiple1
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetMultiple@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: Get the values in a range
!
! Copies the entries `istart:iend:stride` of `obj` into `VALUE(1:tsize)`.
!
! The number of entries is `tsize = (iend - istart) / stride + 1`.
!
! Examples
!
! - [test 1](|classes|STVectorFieldLis/examples/SetMultiple_test_1.F90)
! - [test 2](|classes|STVectorFieldLis/examples/GetMultiple_test_1.F90)
!   with stride 2
!
! See also: [[obj_SetMultiple2]], [[obj_GetMultiple3]]

INTERFACE
  MODULE SUBROUTINE obj_GetMultiple2(obj, istart, iend, stride, VALUE, tsize)
    CLASS(STVectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time vector field
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! range of entries of obj
    REAL(DFP), INTENT(OUT) :: VALUE(:)
    !! values, `SIZE(VALUE) >= tsize`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `VALUE`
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
! The other entries of `VALUE` keep their values.
!
! Changes:
!   - 2026-11-18: `VALUE` is `INTENT(INOUT)` instead of `INTENT(OUT)`, so
!     the entries outside the range keep their values (#620).
!
! Examples
!
! - [test 1](|classes|STVectorFieldLis/examples/SetMultiple_test_1.F90)
!
! See also: [[obj_GetMultiple2]], [[obj_GetMultiple4]]

INTERFACE
  MODULE SUBROUTINE obj_GetMultiple3(obj, istart, iend, stride, VALUE, &
                                     istart_value, iend_value, stride_value, &
                                     tsize)
    CLASS(STVectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time vector field
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! range of entries of obj
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! values, this routine writes the entries
    !! `istart_value:iend_value:stride_value`
    INTEGER(I4B), INTENT(IN) :: istart_value, iend_value, stride_value
    !! range of entries of `VALUE`, with the same number of entries as
    !! the range of `obj`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `VALUE`
  END SUBROUTINE obj_GetMultiple3
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetMultiple@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: Gets `scale` times a range of the field into a range of an array
!
! Takes the entries `istart:iend:stride` of `obj`, multiplies them by
! `scale`, and writes them into the entries
! `istart_value:iend_value:stride_value` of `VALUE`.
!
! If `addContribution` is true, it adds the scaled values to those
! entries of `VALUE`. Otherwise, it overwrites them.
!
! The other entries of `VALUE` keep their values.
!
! Examples
!
! - [test 1](|classes|STVectorFieldLis/examples/SetMultiple_test_1.F90)
!   with `addContribution`
! - [test 2](|classes|STVectorFieldLis/examples/GetMultiple_test_1.F90)
!   with `scale` and strides larger than 1
!
! See also: [[obj_GetMultiple3]], [[obj_SetMultiple5]]

INTERFACE
  MODULE SUBROUTINE obj_GetMultiple4(obj, istart, iend, stride, VALUE, &
                                     istart_value, iend_value, stride_value, &
                                     scale, addContribution)
    CLASS(STVectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time vector field
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! range of entries of obj
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! values, this routine changes the entries
    !! `istart_value:iend_value:stride_value`
    INTEGER(I4B), INTENT(IN) :: istart_value, iend_value, stride_value
    !! range of entries of `VALUE`, with the same number of entries as
    !! the range of `obj`
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! scale, default 1
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! if true, add to `VALUE`; if false, overwrite; default false
  END SUBROUTINE obj_GetMultiple4
END INTERFACE

!----------------------------------------------------------------------------
!                                                            AXPY@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: obj = obj + scale * x
!
! Adds `scale * x` to `obj`.
!
! @note
! `x` must use the LIS engine and have the same size as `obj`.
! @endnote
!
! Examples
!
! - [test 1](|classes|STVectorFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_AXPY2]], [[obj_AXPY3]], [[obj_SCAL]]

INTERFACE
  MODULE SUBROUTINE obj_AXPY1(obj, x, scale)
    CLASS(STVectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time vector field, obj = obj + scale * x
    CLASS(AbstractNodeField_), INTENT(INOUT) :: x
    !! node field with the LIS engine, same size as `obj`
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
! Adds `a1 * x1 + a2 * x2` to `obj`.
!
! @note
! `x1` and `x2` must use the LIS engine and have the same size as `obj`.
! @endnote
!
! Examples
!
! - [test 1](|classes|STVectorFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_AXPY1]], [[obj_AXPY3]]

INTERFACE
  MODULE SUBROUTINE obj_AXPY2(obj, x1, x2, a1, a2)
    CLASS(STVectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time vector field
    CLASS(AbstractNodeField_), INTENT(INOUT) :: x1
    !! first node field with the LIS engine, same size as `obj`
    CLASS(AbstractNodeField_), INTENT(INOUT) :: x2
    !! second node field with the LIS engine, same size as `obj`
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
! Adds `a1 * x1 + a2 * x2 + a3 * x3` to `obj`.
!
! @note
! `x1`, `x2` and `x3` must use the LIS engine and have the same size as
! `obj`.
! @endnote
!
! Examples
!
! - [test 1](|classes|STVectorFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_AXPY1]], [[obj_AXPY2]]

INTERFACE
  MODULE SUBROUTINE obj_AXPY3(obj, x1, x2, x3, a1, a2, a3)
    CLASS(STVectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time vector field
    CLASS(AbstractNodeField_), INTENT(INOUT) :: x1
    !! first node field with the LIS engine, same size as `obj`
    CLASS(AbstractNodeField_), INTENT(INOUT) :: x2
    !! second node field with the LIS engine, same size as `obj`
    CLASS(AbstractNodeField_), INTENT(INOUT) :: x3
    !! third node field with the LIS engine, same size as `obj`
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
! Multiplies every value of `obj` by `scale`.
!
! Examples
!
! - [test 1](|classes|STVectorFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_AXPY1]]

INTERFACE
  MODULE SUBROUTINE obj_SCAL(obj, scale)
    CLASS(STVectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time vector field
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
! Copies the values of `obj2` into `obj`.
!
! @note
! `obj2` must use the LIS engine and have the same size as `obj`.
! In debug builds, the call checks the engine.
! To copy from a field of another engine, use `Set(VALUE=obj2)`.
! @endnote
!
! Changes:
!   - 2026-11-15: debug check of the engine of `obj2` (#617)
!
! Examples
!
! - [test 1](|classes|STVectorFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_Swap]]

INTERFACE
  MODULE SUBROUTINE obj_Copy(obj, obj2)
    CLASS(STVectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time vector field, obj = obj2
    CLASS(AbstractNodeField_), INTENT(IN) :: obj2
    !! node field with the LIS engine, same size as `obj`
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
!
! @note
! `obj2` must use the LIS engine and have the same size as `obj`.
! @endnote
!
! Examples
!
! - [test 1](|classes|STVectorFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_Copy]]

INTERFACE
  MODULE SUBROUTINE obj_Swap(obj, obj2)
    CLASS(STVectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time vector field, on return it holds the values of
    !! `obj2`
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj2
    !! node field with the LIS engine, on return it holds the values of
    !! `obj`
  END SUBROUTINE obj_Swap
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Norm2@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: L2 norm of the values
!
! Returns the L2 norm of all values of `obj`.
! This is the square root of the sum of the squared values.
!
! Examples
!
! - [test 1](|classes|STVectorFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_Norm1]], [[obj_Normi]]

INTERFACE
  MODULE FUNCTION obj_Norm2(obj) RESULT(ans)
    CLASS(STVectorFieldLis_), INTENT(IN) :: obj
    !! LIS space-time vector field
    REAL(DFP) :: ans
    !! L2 norm of the values
  END FUNCTION obj_Norm2
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Norm1@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: L1 norm of the values
!
! Returns the L1 norm of all values of `obj`.
! This is the sum of the absolute values.
!
! Examples
!
! - [test 1](|classes|STVectorFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_Norm2]], [[obj_Normi]]

INTERFACE
  MODULE FUNCTION obj_Norm1(obj) RESULT(ans)
    CLASS(STVectorFieldLis_), INTENT(IN) :: obj
    !! LIS space-time vector field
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
! Returns the infinity norm of all values of `obj`.
! This is the largest absolute value.
!
! Examples
!
! - [test 1](|classes|STVectorFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_Norm1]], [[obj_Norm2]]

INTERFACE
  MODULE FUNCTION obj_Normi(obj) RESULT(ans)
    CLASS(STVectorFieldLis_), INTENT(IN) :: obj
    !! LIS space-time vector field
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
! Returns the dot product of all values of `obj` and `obj2`.
!
! @note
! `obj2` must use the LIS engine and have the same size as `obj`.
! @endnote
!
! Examples
!
! - [test 1](|classes|STVectorFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_Norm2]]

INTERFACE
  MODULE FUNCTION obj_DOT_PRODUCT(obj, obj2) RESULT(ans)
    CLASS(STVectorFieldLis_), INTENT(IN) :: obj
    !! LIS space-time vector field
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
! It stores the product in `obj`.
!
! @note
! `obj1` and `obj2` must use the LIS engine and have the same size
! as `obj`.
! @endnote
!
! Examples
!
! - [test 1](|classes|STVectorFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_Reciprocal]]

INTERFACE
  MODULE SUBROUTINE obj_PMUL(obj, obj1, obj2)
    CLASS(STVectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time vector field, result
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
! Replaces each value of `obj` by its reciprocal.
!
! @warning
! No value of `obj` may be zero.
! @endwarning
!
! Examples
!
! - [test 1](|classes|STVectorFieldLis/examples/AXPY_test_1.F90)
!
! See also: [[obj_PMUL]]

INTERFACE
  MODULE SUBROUTINE obj_Reciprocal(obj)
    CLASS(STVectorFieldLis_), INTENT(INOUT) :: obj
    !! LIS space-time vector field
  END SUBROUTINE obj_Reciprocal
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE STVectorFieldLis_Class

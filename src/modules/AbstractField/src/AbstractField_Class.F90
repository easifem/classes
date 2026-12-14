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
!

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-16
! summary: Abstract field is designed to handle fields in FEM
!
!# Introduction
! - In FEM, we use variables of different ranks. These varibles will be
! designated as the field. These fields can be defined at:
!   - Spatial-temporal nodal points
!   - Quadrature points inside the element
! - In addition, global matrices can also be described as the field.
! - In this way, Fields are high level objects in finite element modeling.
!
! `AbstractField_` defines an abstract class. This class will be extended
! to `AbstractNodeField_`, `AbstractElementField_`, `AbstractMatrixField_`.

MODULE AbstractField_Class
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FieldOpt_Class, ONLY: TypeField => TypeFieldOpt
USE GlobalData, ONLY: DFP, I4B, INT64, LGT
USE HDF5File_Class, ONLY: HDF5File_
USE MeshField_Class, ONLY: MeshField_
USE String_Class, ONLY: String
IMPLICIT NONE

PRIVATE
PUBLIC :: AbstractFieldInitiate
PUBLIC :: AbstractFieldDisplay
PUBLIC :: AbstractFieldImport
PUBLIC :: AbstractFieldExport
PUBLIC :: AbstractFieldDeallocate
PUBLIC :: AbstractField_

!----------------------------------------------------------------------------
!                                                           AbstractField_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-16
! summary: Abstract field is designed to handle fields in FEM
!
! This abstract type holds the data that all fields share. That is the
! name, the engine, the field type and the MPI layout. Child types such as
! [[AbstractNodeField_]] and [[AbstractMatrixField_]] add their own data.
!
! The routines of this module that work on this common data are
! `AbstractFieldInitiate`, `AbstractFieldDeallocate`,
! `AbstractFieldDisplay`, `AbstractFieldImport` and `AbstractFieldExport`.
! Child classes call them from their own methods.
!
! Changes:
!   - 2026-11-10: Removed `saveErrorNorm`, `plotWithResult`,
!     `plotErrorNorm`, `errorType` and `exact`. No field used them.
!   - 2026-11-11: Moved `dof`, the FEDOF pointers, the boundary conditions
!     and the methods that use them to [[AbstractNodeField_]].
!   - 2026-11-11: Removed `GetParam` and `SetParam`. Use `GetName`,
!     `GetEngineName` and `SetName`.
!   - 2026-11-11: The `InitiateN` bindings of `AbstractField_` and its
!     children are `PUBLIC`. Child types in other modules can then
!     override them. Call the generic `Initiate`.

TYPE, ABSTRACT :: AbstractField_
  LOGICAL(LGT) :: isInit = math%no
  !! true if the field has been initiated
  INTEGER(I4B) :: fieldType = TypeField%normal
  !! field type, for example normal or constant, see `TypeField`
  INTEGER(I4B) :: comm = math%zero_i
  !! communication group (MPI)
  INTEGER(I4B) :: myRank = math%zero_i
  !! rank of current processor (MPI)
  INTEGER(I4B) :: numProcs = math%one_i
  !! Total number of processors (MPI)
  INTEGER(I4B) :: global_n = math%zero_i
  !! total number of nodes on all processors (MPI)
  INTEGER(I4B) :: local_n = math%zero_i
  !! local number of nodes on a given processor (MPI)
  INTEGER(I4B) :: is = math%zero_i
  !! starting index (MPI)
  INTEGER(I4B) :: ie = math%zero_i
  !! end index + 1 (MPI)
  INTEGER(INT64) :: lis_ptr = 0_INT64
  !! pointer returned by the LIS library
  !! Only the engines `LIS_OMP` and `LIS_MPI` use it
  TYPE(String) :: name
  !! name of the field
  TYPE(String) :: engine
  !! engine of the field, for example `NATIVE_SERIAL`, `NATIVE_OMP`,
  !! `NATIVE_MPI`, `PETSC`, `LIS_OMP` or `LIS_MPI`

CONTAINS

  ! @ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate1 => obj_Initiate1
  !! Initiate by copying other fields, and different options
  GENERIC, PUBLIC :: Initiate => Initiate1
  !! Generic method to initiate the field
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Deallocate the field

  ! @IOMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the field
  PROCEDURE, PUBLIC, PASS(obj) :: Export => obj_Export
  !! Export data in hdf5 file
  PROCEDURE, PUBLIC, PASS(obj) :: WriteData_hdf5 => obj_WriteData_hdf5
  !! Write data in hdf5 file
  GENERIC, PUBLIC :: WriteData => WriteData_hdf5

  ! @GetMethods
  ! DEFERRED:
  ! These are deferred methods which should be implemented
  ! by child classes
  PROCEDURE(obj_GetTotalPhysicalVars), DEFERRED, PUBLIC, PASS(obj) :: &
    GetTotalPhysicalVars
  !! Returns the total number of physical variables
  !! For block matrices the physical variables are more than one,
  !! for example, pressure and velocity.
  PROCEDURE(obj_GetPhysicalNames), DEFERRED, PUBLIC, PASS(obj) :: &
    GetPhysicalNames
  !! Returns the names of physical variables
  PROCEDURE(obj_GetSpaceCompo), DEFERRED, PUBLIC, PASS(obj) :: GetSpaceCompo
  !! Return space components of each physical variables
  PROCEDURE(obj_GetTimeCompo), DEFERRED, PUBLIC, PASS(obj) :: GetTimeCompo
  !! Returns time component of each physical variable
  PROCEDURE(obj_GetStorageFMT), DEFERRED, PUBLIC, PASS(obj) :: GetStorageFMT
  !! Return storage format of the abstractfield

  ! @GetMethods
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: IsInitiated => &
    obj_IsInitiated
  !! Returns isInit
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetName => obj_GetName
  !! Returns the name
  PROCEDURE, PUBLIC, PASS(obj), NON_OVERRIDABLE :: IsConstant => &
    obj_IsConstant
  !! Returns true if the field is constant
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetEngineName => &
    obj_GetEngineName
  !! Get the engine name
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetComm => obj_GetComm
  !! Get comm
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetMyRank => obj_GetMyRank
  !! Get MyRank
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetLocal_n => &
    obj_GetLocal_n
  !! Get Local_n
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetGlobal_n => &
    obj_GetGlobal_n
  !! Get Global_n
  PROCEDURE, PUBLIC, PASS(obj) :: GetMeshField => obj_GetMeshField
  !! Get the mesh field corresponding to abstract field
  PROCEDURE, PUBLIC, PASS(obj) :: GetFieldType => obj_GetFieldType
  !! Get the fieldType corresponding to abstract field

  ! @SetMethods
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: SetName => obj_SetName
  !! Set the name of the field
  PROCEDURE, PUBLIC, PASS(obj) :: SetAll => obj_SetAll
  !! Set all the values to a constant scalar value
END TYPE AbstractField_

!----------------------------------------------------------------------------
!                                               Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-29
! summary: Initiate a field by copying the common data of another field
!
! This routine copies the data of [[AbstractField_]] from `obj2` to
! `obj`. That is `isInit`, `name`, `engine`, `fieldType`, `comm`,
! `myRank`, `numProcs`, `global_n`, `local_n`, `is`, `ie` and `lis_ptr`.
!
! After the copy, `obj` does not depend on `obj2`. Changing the name of
! one field does not change the other.
!
! @note
! The arguments `copyFull`, `copyStructure` and `usePointer` are not
! used by this routine. Child classes may use them.
! @endnote
!
! @note
! Debug builds raise an error if `obj2` is not initiated or if `obj` is
! already initiated.
! @endnote
!
! Examples
!
! - [test 2](|classes|AbstractField/examples/Initiate_test_2.F90)
!
! See also: [[obj_Initiate2]]

INTERFACE AbstractFieldInitiate
  MODULE SUBROUTINE obj_Initiate1(obj, obj2, copyFull, copyStructure, &
                                  usePointer)
    CLASS(AbstractField_), INTENT(INOUT) :: obj
    !! field to initiate
    CLASS(AbstractField_), INTENT(INOUT) :: obj2
    !! initiated field to copy from, another child of `AbstractField_`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: copyFull
    !! copy the full data; not used here
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: copyStructure
    !! copy only the structure; not used here
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: usePointer
    !! point to the data of `obj2` instead of copying; not used here
  END SUBROUTINE obj_Initiate1
END INTERFACE AbstractFieldInitiate

!----------------------------------------------------------------------------
!                                               Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-29
! summary: Initiate the data common to all fields
!
! This routine sets the data that all fields share.
!
! 1. `isInit` becomes true.
! 2. `name` and `engine` are set from the arguments.
! 3. `fieldType`, `comm`, `local_n` and `global_n` are set from the
!    optional arguments.
!
! The routine does not call `DEALLOCATE`. A child class may set data
! before it calls this routine, and `DEALLOCATE` would erase that data.
! The values of `myRank`, `numProcs`, `is` and `ie` are not changed.
!
! Child classes call it from their own `Initiate` method, see
! [[AbstractNodeField_:Initiate]].
!
! Changes:
!   - 2026-11-11: Only the common data is set. The FEDOF pointers and
!     the other arguments moved to [[AbstractNodeField_]].
!
! Examples
!
! - [test 1](|classes|AbstractField/examples/Initiate_test_1.F90)
!
! See also: [[AbstractFieldDeallocate]]

INTERFACE AbstractFieldInitiate
  MODULE SUBROUTINE obj_Initiate2(obj, name, engine, fieldType, comm, &
                                  local_n, global_n)
    CLASS(AbstractField_), INTENT(INOUT) :: obj
    !! field
    CHARACTER(*), INTENT(IN) :: name
    !! name of the field
    CHARACTER(*), INTENT(IN) :: engine
    !! name of the engine
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: fieldType
    !! field type, default is `TypeField%normal`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: comm
    !! communication group, default is 0
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: local_n
    !! number of nodes on this processor, default is 0
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: global_n
    !! number of nodes on all processors, default is 0
  END SUBROUTINE obj_Initiate2
END INTERFACE AbstractFieldInitiate

!----------------------------------------------------------------------------
!                                             Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-11
! summary: Deallocate the data common to all fields
!
! This routine resets the data of [[AbstractField_]] to its defaults.
!
! 1. `isInit` is false.
! 2. `fieldType` is `TypeField%normal`.
! 3. `name` and `engine` are empty.
! 4. `numProcs` is one.
! 5. `comm`, `myRank`, `global_n`, `local_n`, `is`, `ie` and `lis_ptr`
!    are zero.
!
! @note
! It does not free the LIS object of `lis_ptr`. The LIS child classes do
! that before they call this routine.
! @endnote
!
! Child classes call it from their own `DEALLOCATE` method, see
! [[AbstractNodeField_:DEALLOCATE]] and [[AbstractMatrixField_]]. Call
! `obj%DEALLOCATE()` of the child class.
!
! Examples
!
! - [test 1](|classes|AbstractField/examples/Deallocate_test_1.F90)
!
! See also: [[AbstractFieldInitiate]]

INTERFACE AbstractFieldDeallocate
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(AbstractField_), INTENT(INOUT) :: obj
    !! field
  END SUBROUTINE obj_Deallocate
END INTERFACE AbstractFieldDeallocate

!----------------------------------------------------------------------------
!                                                         Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-11
! summary: Display the data common to all fields
!
! This routine prints `msg` and then whether the field is initiated.
!
! If the field is initiated, it also prints `name`, `fieldType`,
! `engine`, `comm`, `myRank`, `numProcs`, `global_n`, `local_n`, `is`,
! `ie` and `lis_ptr`.
!
! Child classes call it from their own `Display` method and then print
! their own data, see [[AbstractNodeField_:Display]] and
! [[AbstractMatrixField_]]. Call `obj%Display()` of the child class.
!
! Examples
!
! - [test 1](|classes|AbstractField/examples/Display_test_1.F90)

INTERFACE AbstractFieldDisplay
  MODULE SUBROUTINE obj_Display(obj, msg, unitNo)
    CLASS(AbstractField_), INTENT(INOUT) :: obj
    !! field
    CHARACTER(*), INTENT(IN) :: msg
    !! message displayed first
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit number of the output, default is stdout
  END SUBROUTINE obj_Display
END INTERFACE AbstractFieldDisplay

!----------------------------------------------------------------------------
!                                                         IMPORT@HDFMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-01
! summary: Import the data common to all fields from HDF5 file
!
! This routine reads the data written by [[AbstractFieldExport]] from
! `group`. It reads `name`, `engine`, `fieldType`, `comm`, `myRank`,
! `numProcs`, `global_n`, `local_n`, `is` and `ie`.
!
! It sets `isInit` to true. If a value is missing in the file, the field
! keeps its current value. Files from older versions therefore still work.
!
! @note
! It does not read `lis_ptr`.
! @endnote
!
! Changes:
!   - 2026-11-11: The FEDOF arguments and the DOF moved to the Import
!     method of [[AbstractNodeField_]].
!
! Examples
!
! - [test 1](|classes|AbstractField/examples/Import_test_1.F90)
!
! See also: [[AbstractFieldExport]]

INTERFACE AbstractFieldImport
  MODULE SUBROUTINE obj_Import(obj, hdf5, group)
    CLASS(AbstractField_), INTENT(INOUT) :: obj
    !! field
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file, opened for reading
    CHARACTER(*), INTENT(IN) :: group
    !! group in the HDF5 file
  END SUBROUTINE obj_Import
END INTERFACE AbstractFieldImport

!----------------------------------------------------------------------------
!                                                          Export@HDFMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-01
! summary: Export the data common to all fields to an HDF5 file
!
! This routine writes the data of [[AbstractField_]] into `group` of
! the file. It writes `isInit`, `name`, `engine`, `fieldType`, `comm`,
! `myRank`, `numProcs`, `global_n`, `local_n`, `is` and `ie`.
!
! If the field is not initiated, the routine returns and writes nothing.
!
! @note
! It writes zero for `lis_ptr`, because a LIS pointer is not valid in
! another run.
! @endnote
!
! Child classes call it from their own `Export` method and then write
! their own data.
!
! Examples
!
! - [test 1](|classes|AbstractField/examples/Export_test_1.F90)
!
! See also: [[AbstractFieldImport]]

INTERFACE AbstractFieldExport
  MODULE SUBROUTINE obj_Export(obj, hdf5, group)
    CLASS(AbstractField_), INTENT(INOUT) :: obj
    !! field
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file, opened for writing
    CHARACTER(*), INTENT(IN) :: group
    !! group in the HDF5 file
  END SUBROUTINE obj_Export
END INTERFACE AbstractFieldExport

!----------------------------------------------------------------------------
!                                                     WriteData@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-24
! summary: Write the data of a field in an HDF5 file
!
! This is the only routine of the generic `WriteData`. A child class
! should override it. This routine does nothing, and debug builds raise
! an error. No class in `easifemClasses` overrides it yet.
!
! See also: [[AbstractFieldExport]]

INTERFACE
  MODULE SUBROUTINE obj_WriteData_hdf5(obj, hdf5, group)
    CLASS(AbstractField_), INTENT(INOUT) :: obj
    !! field
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file, opened for writing
    CHARACTER(*), INTENT(IN) :: group
    !! group in the HDF5 file
  END SUBROUTINE obj_WriteData_hdf5
END INTERFACE

!----------------------------------------------------------------------------
!                                                          SetName@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-20
! summary: Set the name of the field
!
! This routine replaces the name of the field with `name`.
! Trailing blanks of `name` are removed.
! The other data of the field does not change.
!
! Examples
!
! - [test 1](|classes|AbstractField/examples/SetName_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetName(obj, name)
    CLASS(AbstractField_), INTENT(INOUT) :: obj
    !! field
    CHARACTER(*), INTENT(IN) :: name
    !! new name of the field
  END SUBROUTINE obj_SetName
END INTERFACE

!----------------------------------------------------------------------------
!                                                       SetAll@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-27
! summary: Set all the values of the field to a constant
!
! This routine does nothing in `AbstractField_`. A child class must
! override it. Debug builds raise an error if the child class does not.
!
! @note
! The arguments `scale` and `addContribution` are not used here. A child
! class decides how it treats them.
! @endnote

INTERFACE
  MODULE SUBROUTINE obj_SetAll(obj, VALUE, scale, addContribution)
    CLASS(AbstractField_), INTENT(INOUT) :: obj
    !! field
    REAL(DFP), INTENT(IN) :: VALUE
    !! value to set or to add
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor applied to `VALUE`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add to the current values; if false, replace them
  END SUBROUTINE obj_SetAll
END INTERFACE

!----------------------------------------------------------------------------
!                                                      IsInitiated@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-06
! summary: Returns true if the field is initiated
!
! This function returns the value of `obj%isInit`.
! It is true after the field is initiated and false after it is
! deallocated.
!
! Examples
!
! - [test 1](|classes|AbstractField/examples/Initiate_test_1.F90)
! - [test 2](|classes|AbstractField/examples/Deallocate_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_IsInitiated(obj) RESULT(ans)
    CLASS(AbstractField_), INTENT(IN) :: obj
    !! the field
    LOGICAL(LGT) :: ans
    !! true if the field is initiated
  END FUNCTION obj_IsInitiated
END INTERFACE

!----------------------------------------------------------------------------
!                                           GetTotalPhysicalVars@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-10-03
! summary:  Returns the total number of physical variables
!
! This is a deferred method. Each child class must implement it.
!
! See also: [[obj_GetSpaceCompo]], [[obj_GetTimeCompo]]

ABSTRACT INTERFACE
  FUNCTION obj_GetTotalPhysicalVars(obj) RESULT(ans)
    IMPORT :: AbstractField_, I4B
    CLASS(AbstractField_), INTENT(IN) :: obj
    !! the field
    INTEGER(I4B) :: ans
    !! total number of physical variables
  END FUNCTION obj_GetTotalPhysicalVars
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetSpaceCompo@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-07
! summary: Returns total number of space components
!
! This function returns the number of space components of each
! physical variable.
! This is a deferred method. Each child class must implement it.
!
! See also: [[obj_GetTotalPhysicalVars]], [[obj_GetTimeCompo]]

ABSTRACT INTERFACE
  FUNCTION obj_GetSpaceCompo(obj, tPhysicalVars) RESULT(ans)
    IMPORT :: AbstractField_, I4B
    CLASS(AbstractField_), INTENT(IN) :: obj
    !! the field
    INTEGER(I4B), INTENT(IN) :: tPhysicalVars
    !! total number of physical variables,
    !! see `GetTotalPhysicalVars`
    INTEGER(I4B) :: ans(tPhysicalVars)
    !! number of space components of each physical variable
  END FUNCTION obj_GetSpaceCompo
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GetTimeCompo@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-07
! summary: Returns the number of time components of each physical variable
!
! This function returns the number of time components of each
! physical variable.
! This is a deferred method. Each child class must implement it.
!
! See also: [[obj_GetTotalPhysicalVars]], [[obj_GetSpaceCompo]]

ABSTRACT INTERFACE
  FUNCTION obj_GetTimeCompo(obj, tPhysicalVars) RESULT(ans)
    IMPORT :: AbstractField_, I4B
    CLASS(AbstractField_), INTENT(IN) :: obj
    !! the field
    INTEGER(I4B), INTENT(IN) :: tPhysicalVars
    !! total number of physical variables,
    !! see `GetTotalPhysicalVars`
    INTEGER(I4B) :: ans(tPhysicalVars)
    !! number of time components of each physical variable
  END FUNCTION obj_GetTimeCompo
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetStorageFMT@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-07
! summary: Returns the storage format of the AbstractField
!
! This function returns the storage format of the field.
! The format is either `DOF_FMT` or `NODES_FMT`.
! This is a deferred method. Each child class must implement it.

ABSTRACT INTERFACE
  FUNCTION obj_GetStorageFMT(obj) RESULT(ans)
    IMPORT :: AbstractField_, I4B
    CLASS(AbstractField_), INTENT(IN) :: obj
    !! the field
    INTEGER(I4B) :: ans
    !! storage format, `DOF_FMT` or `NODES_FMT`
  END FUNCTION obj_GetStorageFMT
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetPhysicalNames@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-22
! summary:  Returns the names of the physical variables
!
! This subroutine copies the name of each physical variable into `ans`.
! The caller allocates `ans`.
! This is a deferred method. Each child class must implement it.
!
! See also: [[obj_GetTotalPhysicalVars]]

ABSTRACT INTERFACE
  SUBROUTINE obj_GetPhysicalNames(obj, ans)
    IMPORT :: AbstractField_
    CLASS(AbstractField_), INTENT(IN) :: obj
    !! the field
    CHARACTER(*), INTENT(INOUT) :: ans(:)
    !! names of the physical variables, one per element
  END SUBROUTINE obj_GetPhysicalNames
END INTERFACE

!----------------------------------------------------------------------------
!                                                          GetName@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-22
! summary:  Returns the name of the field
!
! This function returns `obj%name` as a character string.
!
! Examples
!
! - [test 1](|classes|AbstractField/examples/Initiate_test_1.F90)
! - [test 2](|classes|AbstractField/examples/SetName_test_1.F90)
!
! See also: [[obj_SetName]]

INTERFACE
  MODULE FUNCTION obj_GetName(obj) RESULT(ans)
    CLASS(AbstractField_), INTENT(IN) :: obj
    !! the field
    CHARACTER(:), ALLOCATABLE :: ans
    !! name of the field
  END FUNCTION obj_GetName
END INTERFACE

!----------------------------------------------------------------------------
!                                                      IsConstant@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-22
! summary:  Returns true if the field is constant
!
! This function returns true if `obj%fieldType` is `TypeField%constant`.
! A field that is constant only in space or only in time is not
! constant here.
!
! Examples
!
! - [test 1](|classes|AbstractField/examples/IsConstant_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_IsConstant(obj) RESULT(ans)
    CLASS(AbstractField_), INTENT(IN) :: obj
    !! the field
    LOGICAL(LGT) :: ans
    !! true if the field is constant
  END FUNCTION obj_IsConstant
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetEngineName@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-19
! summary:  Returns the engine name of the field
!
! This function returns `obj%engine` as a character string.
! Examples are `NATIVE_SERIAL`, `NATIVE_OMP`, `NATIVE_MPI`, `PETSC`,
! `LIS_OMP` and `LIS_MPI`.
!
! Examples
!
! - [test 1](|classes|AbstractField/examples/Initiate_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetEngineName(obj) RESULT(ans)
    CLASS(AbstractField_), INTENT(IN) :: obj
    !! the field
    CHARACTER(:), ALLOCATABLE :: ans
    !! name of the engine
  END FUNCTION obj_GetEngineName
END INTERFACE

!----------------------------------------------------------------------------
!                                                         GetComm@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Returns the MPI communicator of the field
!
! This function returns `obj%comm`.
! The value is zero until the field is initiated with a communicator.
!
! Examples
!
! - [test 1](|classes|AbstractField/examples/Initiate_test_1.F90)
!
! See also: [[obj_GetMyRank]], [[obj_GetNumProcs]]

INTERFACE
  MODULE FUNCTION obj_GetComm(obj) RESULT(ans)
    CLASS(AbstractField_), INTENT(IN) :: obj
    !! the field
    INTEGER(I4B) :: ans
    !! MPI communicator
  END FUNCTION obj_GetComm
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetMyRank@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Returns the MPI rank of the field
!
! This function returns `obj%myRank`.
! The value is zero by default and after the field is deallocated.
!
! Examples
!
! - [test 1](|classes|AbstractField/examples/Deallocate_test_1.F90)
!
! See also: [[obj_GetNumProcs]], [[obj_GetComm]]

INTERFACE
  MODULE FUNCTION obj_GetMyRank(obj) RESULT(ans)
    CLASS(AbstractField_), INTENT(IN) :: obj
    !! the field
    INTEGER(I4B) :: ans
    !! rank of this process
  END FUNCTION obj_GetMyRank
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetNumProcs@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Returns the number of MPI processes of the field
!
! This function returns `obj%numProcs`.
! The value is one after the field is initiated or deallocated.
!
! See also: [[obj_GetMyRank]], [[obj_GetComm]]

INTERFACE
  MODULE FUNCTION obj_GetNumProcs(obj) RESULT(ans)
    CLASS(AbstractField_), INTENT(IN) :: obj
    !! the field
    INTEGER(I4B) :: ans
    !! number of processes
  END FUNCTION obj_GetNumProcs
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetLocal_n@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Returns the local size of the field
!
! This function returns `obj%local_n`.
! The value is zero unless it is given when the field is initiated.
!
! Examples
!
! - [test 1](|classes|AbstractField/examples/Initiate_test_1.F90)
!
! See also: [[obj_GetGlobal_n]]

INTERFACE
  MODULE FUNCTION obj_GetLocal_n(obj) RESULT(ans)
    CLASS(AbstractField_), INTENT(IN) :: obj
    !! the field
    INTEGER(I4B) :: ans
    !! local size of the field
  END FUNCTION obj_GetLocal_n
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetGlobal_n@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Returns the global size of the field
!
! This function returns `obj%global_n`.
! The value is zero unless it is given when the field is initiated.
!
! Examples
!
! - [test 1](|classes|AbstractField/examples/Initiate_test_1.F90)
!
! See also: [[obj_GetLocal_n]]

INTERFACE
  MODULE FUNCTION obj_GetGlobal_n(obj) RESULT(ans)
    CLASS(AbstractField_), INTENT(IN) :: obj
    !! the field
    INTEGER(I4B) :: ans
    !! global size of the field
  END FUNCTION obj_GetGlobal_n
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GetFieldType@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Returns the type of the field
!
! This function returns `obj%fieldType`.
! The value is `TypeField%normal` by default.
! It is `TypeField%constant` for a constant field.
!
! Examples
!
! - [test 1](|classes|AbstractField/examples/Initiate_test_1.F90)
!
! See also: [[obj_IsConstant]]

INTERFACE
  MODULE FUNCTION obj_GetFieldType(obj) RESULT(ans)
    CLASS(AbstractField_), INTENT(IN) :: obj
    !! the field
    INTEGER(I4B) :: ans
    !! field type, for example `TypeField%normal`
  END FUNCTION obj_GetFieldType
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GetMeshField@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-29
! summary: Gets a mesh field from the field
!
! This routine is a placeholder in `AbstractField_`.
! It does nothing in release builds.
! In debug builds it raises an error.
! Each child class must implement it.

INTERFACE
  MODULE SUBROUTINE obj_GetMeshField(obj, meshField, order, ipType)
    CLASS(AbstractField_), INTENT(INOUT) :: obj
    !! the field
    CLASS(MeshField_), INTENT(INOUT) :: meshField
    !! the mesh field to fill
    INTEGER(I4B), INTENT(IN) :: order(3)
    !! polynomial orders, size 3
    INTEGER(I4B), INTENT(IN) :: ipType(3)
    !! interpolation point types, size 3
  END SUBROUTINE obj_GetMeshField
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE AbstractField_Class

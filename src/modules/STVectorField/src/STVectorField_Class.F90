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
! summary: Space-time vector field data type is defined

MODULE STVectorField_Class
USE AbstractDomain_Class, ONLY: AbstractDomain_
USE AbstractField_Class, ONLY: AbstractField_
USE AbstractNodeField_Class, ONLY: AbstractNodeField_
USE BaseType, ONLY: FEVariable_
USE DirichletBC_Class, ONLY: DirichletBC_
USE DirichletBC_Class, ONLY: DirichletBCPointer_
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDOF_Class, ONLY: FEDOFPointer_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DOF_FMT
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: NODES_FMT
USE GlobalData, ONLY: NodesToDOF
USE HDF5File_Class, ONLY: HDF5File_
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
USE TimeFEDOF_Class, ONLY: TimeFEDOFPointer_
USE tomlf, ONLY: toml_table
USE UserFunction_Class, ONLY: UserFunction_
USE VectorField_Class, ONLY: VectorField_
IMPLICIT NONE
PRIVATE

INTEGER(I4B), PARAMETER :: myconversion = NodesToDOF

PUBLIC :: STVectorField_
PUBLIC :: STVectorFieldPointer_
PUBLIC :: STVectorFieldDeallocate
PUBLIC :: STVectorFieldSafeAllocate

!----------------------------------------------------------------------------
!                                                             STVectorField_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-06
! summary: Space-time vector field
!
! A space-time vector field holds one physical variable. The variable
! has `spaceCompo` space components and `timeCompo` time components.
! The number `timeCompo` is the number of DOFs of `timefedof`.
!
! The field has one value for each DOF of `fedof`, each space component
! and each time component. The values live in the vector of
! `AbstractNodeField_`, in DOF format.
!
! The component `(s, t)` is the local DOF
! `idof = (t - 1) * spaceCompo + s`. The value of DOF `i` of this
! component is entry `(idof - 1) * tNodes + i`. Here `tNodes` is
! `fedof%GetTotalDOF()`.
!
! Use `Set`, `SetByFunction`, `SetFromVectorField` and the boundary
! condition and body source methods to change the values. Use `Get` and
! `SetToVectorField` to read them.
!
! Components:
!   `spaceCompo` - number of space components
!   `timeCompo` - number of time components
!   `space_idofs` - space components, `[1, ..., spaceCompo]`
!   `time_idofs` - time components, `[1, ..., timeCompo]`
!   `idofs` - local DOFs of all space-time components,
!     `[1, ..., spaceCompo * timeCompo]`
!
! See also: [[obj_Initiate2]], [[obj_Deallocate]]

TYPE, EXTENDS(AbstractNodeField_) :: STVectorField_
  INTEGER(I4B), PUBLIC :: spaceCompo = 0_I4B
  !! number of space components
  INTEGER(I4B), PUBLIC :: timeCompo = 0_I4B
  !! number of time components
  INTEGER(I4B), ALLOCATABLE :: space_idofs(:)
  !! space components, `[1, ..., spaceCompo]`
  INTEGER(I4B), ALLOCATABLE :: time_idofs(:)
  !! time components, `[1, ..., timeCompo]`
  INTEGER(I4B), ALLOCATABLE :: idofs(:)
  !! local DOFs of all space-time components,
  !! `[1, ..., spaceCompo * timeCompo]`
CONTAINS
  PRIVATE

  ! CONSTRUCTOR:
  ! @ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate1 => obj_Initiate1
  !! Initiate by copy
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate2 => obj_Initiate2
  !! Initiate by arguments
  GENERIC, PUBLIC :: Initiate => Initiate2
  !! Generic method to initiate a space-time vector field
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Deallocate the data stored
  FINAL :: obj_Final

  ! IO:
  ! @IOMethods
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  !! Initiate a space-time vector field from a toml table
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the content
  PROCEDURE, PUBLIC, PASS(obj) :: IMPORT => obj_Import
  !! Import the data from HDFFile
  PROCEDURE, PUBLIC, PASS(obj) :: Export => obj_Export
  !! Export the data to HDFfile

  ! SET:
  ! @SetMethods
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: Set1 => obj_Set1
  !! Set the space-time values of one node
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: Set2 => obj_Set2
  !! Set every node to the same space-time values
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: Set3 => obj_Set3
  !! Set one space-time component of all nodes to a value
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: Set4 => obj_Set4
  !! Set all values from a rank 3 array
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: Set5 => obj_Set5
  !! Set one space-time component of all nodes from a vector
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: Set6 => obj_Set6
  !! Set the same space-time values at the selected nodes
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: Set7 => obj_Set7
  !! Set the selected nodes from a rank 3 array
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: Set8 => obj_Set8
  !! Set one space-time component of the selected nodes
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: Set9 => obj_Set9
  !! Set one space-time component of one node
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: Set10 => obj_Set10
  !! Set the selected nodes from a FEVariable
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: Set11 => obj_Set11
  !! Set all values to one value
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: Set12 => obj_Set12
  !! Set several space components of one time component
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: Set13 => obj_Set13
  !! Set several time components of one space component
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: Set14 => obj_Set14
  !! Copy another space-time vector field, `CALL obj%Set(VALUE=...)`
  GENERIC, PUBLIC :: Set => Set1, Set2, Set3, Set4, Set5, Set6, &
    Set7, Set8, Set9, Set10, Set11, Set12, Set13, Set14
  !! Set the values of the field
  PROCEDURE, PUBLIC, NON_OVERRIDABLE, PASS(obj) :: SetByFunction => &
    obj_SetByFunction
  !! Set the values from a user function
  PROCEDURE, PUBLIC, NON_OVERRIDABLE, PASS(obj) :: SetFromVectorField => &
    obj_SetFromVectorField
  !! Set one time component from a vector field
  PROCEDURE, PUBLIC, NON_OVERRIDABLE, PASS(obj) :: SetToVectorField => &
    obj_SetToVectorField
  !! Set a vector field from one time component

  ! GET:
  ! @GetMethods
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: Get1 => obj_Get1
  !! Get the values of a node, a component, or both in a vector
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: Get2 => obj_Get2
  !! Get all values in a rank 3 array
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: Get3 => obj_Get3
  !! Get the values of the selected nodes in a rank 3 array
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: Get4 => obj_Get4
  !! Get one space-time component of the selected nodes
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: Get5 => obj_Get5
  !! Get one space-time component of one node
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: Get6 => obj_Get6
  !! Get the space-time values of one node
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: Get7 => obj_Get7
  !! Get the values of the selected nodes in a FEVariable
  GENERIC, PUBLIC :: Get => Get1, Get2, Get3, Get4, Get5, &
    Get6, Get7
  !! Get the values of the field
  PROCEDURE, PUBLIC, PASS(obj) :: GetFEVariable => obj_GetFeVariable
  !! Get multiple values in FEVariable

  ! SET:
  ! @DirichletBCMethods
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: ApplyDirichletBC1 => &
    obj_ApplyDirichletBC1
  !! Apply a Dirichlet boundary condition
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: ApplyDirichletBC2 => &
    obj_ApplyDirichletBC2
  !! Apply a list of Dirichlet boundary conditions
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: ApplyDirichletBC3 => &
    obj_ApplyDirichletBC3
  !! Apply the Dirichlet boundary conditions of the field
  GENERIC, PUBLIC :: ApplyDirichletBC => ApplyDirichletBC1, &
    ApplyDirichletBC2, ApplyDirichletBC3
  !! Apply Dirichlet boundary conditions

  ! SET:
  ! @BodySourceMethods
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: &
    ApplyBodySource1 => obj_ApplyBodySource1
  !! Add the space-time body source given by a user function
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: &
    ApplyBodySource2 => obj_ApplyBodySource2
  !! Add the body source given by a space-time vector field
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: &
    ApplyBodySource3 => obj_ApplyBodySource3
  !! Add the body source at one time given by a user function
  GENERIC, PUBLIC :: ApplyBodySource => ApplyBodySource1, &
    ApplyBodySource2, ApplyBodySource3
  !! Generic method for setting body source

  ! SET:
  ! @SurfaceNBCMethods
  PROCEDURE, PUBLIC, NON_OVERRIDABLE, PASS(obj) :: ApplySurfaceNeumannBC => &
    obj_ApplySurfaceNeumannBC
  !! Add the surface Neumann boundary conditions

  ! SET:
  ! @PointNBCMethods
  PROCEDURE, PUBLIC, NON_OVERRIDABLE, PASS(obj) :: ApplyPointNeumannBC => &
    obj_ApplyPointNeumannBC
  !! Add the point Neumann boundary conditions

END TYPE STVectorField_

!---------------------------------------------------------------------------
!                                                     STVectorFieldPointer_
!----------------------------------------------------------------------------

TYPE :: STVectorFieldPointer_
  CLASS(STVectorField_), POINTER :: ptr => NULL()
END TYPE STVectorFieldPointer_

!----------------------------------------------------------------------------
!                                               Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-29
! summary: Initiate a space-time vector field from another field
!
! Copies the field `obj2` into `obj`. This includes the field data, the
! DOF data and the values.
!
! If `obj2` is a space-time vector field, the routine also copies
! `spaceCompo`, `timeCompo`, `idofs`, `space_idofs` and `time_idofs`.
!
! Call it as `CALL obj%Initiate(obj2)`. This binding overrides
! `Initiate1` of the parent class, so the generic `Initiate` calls it.
!
! Examples
!
! - [test 1](|classes|STVectorField/examples/Initiate_test_1.F90)
!
! See also: [[obj_Initiate2]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate1( &
    obj, obj2, copyFull, copyStructure, usePointer)
    CLASS(STVectorField_), INTENT(INOUT) :: obj
    !! space-time vector field
    CLASS(AbstractField_), INTENT(INOUT) :: obj2
    !! field to copy, it should be a child of `AbstractNodeField_`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: copyFull
    !! passed to the parent `Initiate`, not used here
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: copyStructure
    !! passed to the parent `Initiate`, not used here
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: usePointer
    !! passed to the parent `Initiate`, not used here
  END SUBROUTINE obj_Initiate1
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-06
! summary: Initiate a space-time vector field by passing arguments
!
! Initiates the field from the given arguments. It first deallocates
! the data stored in `obj`.
!
! The field has one physical variable. Its name is the first character
! of `name`. It has `spaceCompo` space components and `timeCompo` time
! components.
!
! The routine chooses `timeCompo` as follows.
!
! 1. If `timefedof` is present and initiated, `timeCompo` is
!    `timefedof%GetTotalDOF()`.
! 2. Otherwise the routine uses the argument `timeCompo`. It must be
!    present. Debug mode checks this.
!
! The field has one value for each DOF of `fedof`, each space component
! and each time component. Hence `obj%Size()` equals
! `fedof%GetTotalDOF() * spaceCompo * timeCompo`.
!
! The values are in DOF format. The component `(s, t)` is the local DOF
! `idof = (t - 1) * spaceCompo + s`. Entry `(idof - 1) * tNodes + i` is
! the value of DOF `i`. Here `tNodes` is `fedof%GetTotalDOF()`.
!
! The routine sets `space_idofs` to `[1, ..., spaceCompo]`, `time_idofs`
! to `[1, ..., timeCompo]` and `idofs` to
! `[1, ..., spaceCompo * timeCompo]`.
!
! Child classes such as `STVectorFieldLis_` override this method with
! the same arguments.
!
! Examples
!
! - [test 1](|classes|STVectorField/examples/Initiate_test_1.F90)
!
! See also: [[obj_Initiate1]], [[obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate2(obj, name, engine, fedof, geofedof, &
                                  spaceCompo, fieldType, comm, local_n, &
                                  global_n, timeCompo, timefedof)
    CLASS(STVectorField_), INTENT(INOUT) :: obj
    !! space-time vector field
    CHARACTER(*), INTENT(IN) :: name
    !! name of the field, the first character names the physical
    !! variable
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
    !! the options are `FIELD_TYPE_NORMAL` and `FIELD_TYPE_CONSTANT`
    INTEGER(I4B), INTENT(IN), OPTIONAL :: comm
    !! communication group
    !! needed in a parallel environment
    INTEGER(I4B), INTENT(IN), OPTIONAL :: local_n
    !! local size of field on each processor
    !! needed in a parallel environment
    INTEGER(I4B), INTENT(IN), OPTIONAL :: global_n
    !! global size of field on distributed on processors
    !! needed in a parallel environment
    INTEGER(I4B), INTENT(IN), OPTIONAL :: timeCompo
    !! number of time components, used when `timefedof` is not present
    !! or not initiated
    CLASS(TimeFEDOF_), TARGET, INTENT(IN), OPTIONAL :: timefedof
    !! FEDOF in time, if initiated, `timeCompo` is its total DOF
  END SUBROUTINE obj_Initiate2
END INTERFACE

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Deallocate the data stored in the field
!
! Releases all data of the field.
!
! 1. It sets `spaceCompo` and `timeCompo` to zero.
! 2. It deallocates `idofs`, `space_idofs` and `time_idofs`.
! 3. It deallocates the data of `AbstractNodeField_`.
!
! The generic `STVectorFieldDeallocate` also calls this routine.
!
! Examples
!
! - [test 1](|classes|STVectorField/examples/Initiate_test_1.F90)
!   shows `DEALLOCATE` at the end
!
! See also: [[obj_Initiate2]], [[obj_Final]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(STVectorField_), INTENT(INOUT) :: obj
    !! space-time vector field
  END SUBROUTINE obj_Deallocate
END INTERFACE

INTERFACE STVectorFieldDeallocate
  MODULE PROCEDURE obj_Deallocate
END INTERFACE STVectorFieldDeallocate

!----------------------------------------------------------------------------
!                                             Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-09-25
! summary: Deallocate a vector of STVectorFieldPointer_
!
! Deallocates every field that the elements of `obj` point to, then
! deallocates `obj`. If `obj` is not allocated, nothing happens.
!
! For each associated pointer, the routine calls `DEALLOCATE` on the
! target and nullifies the pointer. It does not free the target itself.
!
! The generic `STVectorFieldDeallocate` also calls this routine.
!
! Examples
!
! - [test 1](|classes|STVectorField/examples/STVectorFieldSafeAllocate_test_1.F90)
!
! See also: [[obj_STVectorFieldSafeAllocate1]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate_ptr_vector(obj)
    TYPE(STVectorFieldPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! vector of space-time vector field pointers
  END SUBROUTINE obj_Deallocate_ptr_vector
END INTERFACE

INTERFACE STVectorFieldDeallocate
  MODULE PROCEDURE obj_Deallocate_ptr_vector
END INTERFACE STVectorFieldDeallocate

!----------------------------------------------------------------------------
!                                STVectorFieldSafeAllocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-09-25
! summary: Safely allocate a vector of STVectorFieldPointer_
!
! Makes sure `obj` has at least `newsize` elements.
!
! 1. If `obj` is not allocated, it allocates `obj` with `newsize`.
! 2. If `obj` has fewer than `newsize` entries, it grows to `newsize`
!    entries. The old pointers are kept and the new ones are null.
! 3. Otherwise `obj` is not changed.
!
! The routine never changes the fields of the pointers.
!
! Changes:
!   - 2026-12-20: Keep the pointers when `obj` grows. Before, the
!     routine deallocated their fields (easifem/classes#1523).
!
! Examples
!
! - [test 1](|classes|STVectorField/examples/STVectorFieldSafeAllocate_test_1.F90)
!
! See also: [[obj_Deallocate_ptr_vector]]

INTERFACE
  MODULE SUBROUTINE obj_STVectorFieldSafeAllocate1(obj, newsize)
    TYPE(STVectorFieldPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! allocatable vector of space-time vector field pointers
    INTEGER(I4B), INTENT(IN) :: newsize
    !! required size of `obj`
  END SUBROUTINE obj_STVectorFieldSafeAllocate1
END INTERFACE

INTERFACE STVectorFieldSafeAllocate
  MODULE PROCEDURE obj_STVectorFieldSafeAllocate1
END INTERFACE STVectorFieldSafeAllocate

!----------------------------------------------------------------------------
!                                                   Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Finalizer of the field
!
! Releases the data of the field when it goes out of scope.
! The compiler calls this finalizer, you do not call it yourself.
! It calls [[obj_Deallocate]].

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(STVectorField_), INTENT(INOUT) :: obj
    !! space-time vector field
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                  ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-15
! summary: Initiate a space-time vector field from a toml table
!
! Initiates the field from a toml table.
!
! 1. It reads `name`, `engine`, `fieldType`, `spaceCompo` and
!    `timeCompo` from `table`.
! 2. It initiates `fedof`, `geofedof` and `timefedof` from `table`.
!    It skips those that are already initiated. It skips `timefedof`
!    if it is absent.
! 3. It calls [[obj_Initiate2]].
! 4. It reads the boundary conditions from `table`.
!
! The table must hold `spaceCompo`. It must also hold `timeCompo`,
! unless `timefedof` is present. Debug mode checks both.
!
! The other `ImportFromToml` methods of `AbstractNodeField_` call this
! method. They read the table from a file or by table name.
!
! Examples
!
! - [test 1](|classes|STVectorField/examples/Initiate_test_1.F90)
!   reads the field `u` from `STVectorField_test.toml`
!
! See also: [[obj_Initiate2]],
! [[AbstractNodeField_:obj_ReadOptsFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table, fedof, geofedof, &
                                        timefedof, dom)
    CLASS(STVectorField_), INTENT(INOUT) :: obj
    !! space-time vector field
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table of the field
    CLASS(FEDOF_), TARGET, INTENT(INOUT) :: fedof, geofedof
    !! FEDOF of the field and of the geometry, initiated from `table`
    !! if they are not initiated
    CLASS(TimeFEDOF_), TARGET, OPTIONAL, INTENT(INOUT) :: timefedof
    !! FEDOF in time, initiated from `table` if it is not initiated.
    !! If it is absent, the routine reads `timeCompo` from `table`
    CLASS(AbstractDomain_), OPTIONAL, TARGET, INTENT(IN) :: dom
    !! domain, needed when `fedof` or `geofedof` is not initiated
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Display the content of the field
!
! Prints the content of the field.
!
! It prints the data of `AbstractNodeField_`, then `spaceCompo` and
! `timeCompo`.
!
! Examples
!
! - [test 1](|classes|STVectorField/examples/Display_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitNo)
    CLASS(STVectorField_), INTENT(INOUT) :: obj
    !! space-time vector field
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed first
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit number, default is stdout
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Import@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-16
! summary: Import the field from an HDF5 file
!
! Reads the field from the group `group` of an HDF5 file.
!
! 1. If `obj` is already initiated, it deallocates `obj`.
! 2. It reads the data of `AbstractNodeField_`.
! 3. It reads `spaceCompo` and `timeCompo`.
! 4. It sets `space_idofs`, `time_idofs` and `idofs` from them.
!
! The file must come from [[obj_Export]]. Debug mode checks that the
! datasets `spaceCompo` and `timeCompo` exist.
!
! The FEDOF arguments tell the field which FEDOFs it uses. They have a
! single-variable form (`fedof`, `geofedof`, `timefedof`) and a form with
! one entry per physical variable (`fedofs`, `geofedofs`, `timefedofs`).
!
! Examples
!
! - [test 1](|classes|STVectorField/examples/Export_test_1.F90)
!   exports a field and imports it back
!
! See also: [[obj_Export]]

INTERFACE
  MODULE SUBROUTINE obj_Import(obj, hdf5, group, fedof, fedofs, timefedof, &
                               timefedofs, geofedof, geofedofs)
    CLASS(STVectorField_), INTENT(INOUT) :: obj
    !! space-time vector field
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file, opened
    CHARACTER(*), INTENT(IN) :: group
    !! group in the HDF5 file
    CLASS(FEDOF_), TARGET, OPTIONAL, INTENT(IN) :: fedof, geofedof
    !! FEDOF of the space and of the geometry
    TYPE(FEDOFPointer_), OPTIONAL, INTENT(IN) :: fedofs(:), geofedofs(:)
    !! FEDOFs of the space and of the geometry, one per physical variable
    CLASS(TimeFEDOF_), TARGET, OPTIONAL, INTENT(IN) :: timefedof
    !! TimeFEDOF of the time
    TYPE(TimeFEDOFPointer_), OPTIONAL, INTENT(IN) :: timefedofs(:)
    !! TimeFEDOFs of the time, one per physical variable
  END SUBROUTINE obj_Import
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Export@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-16
! summary: Export the field to an HDF5 file
!
! Writes the field to the group `group` of an open HDF5 file.
!
! 1. It writes the data of `AbstractNodeField_` to `group`.
! 2. It writes `timeCompo` to `group/IntR0/timeCompo`.
! 3. It writes `spaceCompo` to `group/IntR0/spaceCompo`.
!
! If the field is not initiated, the routine writes nothing.
!
! Examples
!
! - [test 1](|classes|STVectorField/examples/Export_test_1.F90)
!   exports a field and imports it back
!
! See also: [[obj_Import]]

INTERFACE
  MODULE SUBROUTINE obj_Export(obj, hdf5, group)
    CLASS(STVectorField_), INTENT(INOUT) :: obj
    !! space-time vector field
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file, opened
    CHARACTER(*), INTENT(IN) :: group
    !! group in the HDF5 file
  END SUBROUTINE obj_Export
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Set the space-time values of one node
!
! Sets the values of all space-time components at one node.
! The entry `VALUE(s, t)` goes to space component `s` and time
! component `t` of the node `globalNode`.
!
! `SIZE(VALUE, 1)` must equal `spaceCompo` and `SIZE(VALUE, 2)` must
! equal `timeCompo`. Debug mode checks this.
!
! By default, the routine stores `scale * VALUE`. If `addContribution`
! is `.TRUE.`, it adds `scale * VALUE` to the current values instead.
! All `Set` methods follow this rule.
!
! @note
! The routine treats `globalNode` as a local node number. In debug mode
! it raises an error if `islocal` is `.FALSE.`.
! @endnote
!
! Examples
!
! - [test 1](|classes|STVectorField/examples/Set_test_1.F90)
!   sets a whole field, all nodes, one node and one entry
!
! See also: [[obj_Get6]], [[obj_Set6]], [[obj_Set7]]

INTERFACE
  MODULE SUBROUTINE obj_Set1( &
    obj, globalNode, islocal, VALUE, scale, addContribution)
    CLASS(STVectorField_), INTENT(INOUT) :: obj
    !! space-time vector field
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! local node number
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be `.TRUE.`, `globalNode` is a local node number
    REAL(DFP), INTENT(IN) :: VALUE(:, :)
    !! space-time values at the node, `SIZE(VALUE)` is
    !! `(spaceCompo, timeCompo)`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, default is 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add `scale * VALUE`, otherwise set it
  END SUBROUTINE obj_Set1
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Set every node to the same space-time values
!
! Sets the same space-time values at every node.
! The entry `VALUE(s, t)` goes to space component `s` and time
! component `t` of all nodes.
!
! `SIZE(VALUE, 1)` must equal `spaceCompo` and `SIZE(VALUE, 2)` must
! equal `timeCompo`. Debug mode checks this.
!
! Examples
!
! - [test 1](|classes|STVectorField/examples/Set_test_1.F90)
!
! See also: [[obj_Set1]]

INTERFACE
  MODULE SUBROUTINE obj_Set2(obj, VALUE, scale, addContribution)
    CLASS(STVectorField_), INTENT(INOUT) :: obj
    !! space-time vector field
    REAL(DFP), INTENT(IN) :: VALUE(:, :)
    !! space-time values, `SIZE(VALUE)` is `(spaceCompo, timeCompo)`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, default is 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add `scale * VALUE`, otherwise set it
  END SUBROUTINE obj_Set2
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Set one space-time component of all nodes to a value
!
! Sets one space-time component to the same value at all nodes.
! The arguments `spaceCompo` and `timeCompo` select the component.
!
! Both must be in range, `1` to `obj%spaceCompo` and `1` to
! `obj%timeCompo`. Debug mode checks this.
!
! Examples
!
! - [test 2](|classes|STVectorField/examples/Set_test_2.F90)
!   also sets a component from a vector ([[obj_Set5]])
!
! See also: [[obj_Get1]], [[obj_Set5]]

INTERFACE
  MODULE SUBROUTINE obj_Set3( &
    obj, VALUE, spaceCompo, timeCompo, scale, addContribution)
    CLASS(STVectorField_), INTENT(INOUT) :: obj
    !! space-time vector field
    REAL(DFP), INTENT(IN) :: VALUE
    !! value for the component at every node
    INTEGER(I4B), INTENT(IN) :: spaceCompo
    !! space component, `1` to `obj%spaceCompo`
    INTEGER(I4B), INTENT(IN) :: timeCompo
    !! time component, `1` to `obj%timeCompo`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, default is 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add `scale * VALUE`, otherwise set it
  END SUBROUTINE obj_Set3
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Set all values from a rank 3 array
!
! Sets the values of all components at all nodes from a rank 3 array.
! The entry `VALUE(s, t, i)` goes to space component `s` and time
! component `t` of node `i`.
!
! `SIZE(VALUE)` must be `(spaceCompo, timeCompo, tNodes)`. Here `tNodes`
! is the total number of nodes. Debug mode checks this.
!
! Examples
!
! - [test 3](|classes|STVectorField/examples/Set_test_3.F90)
! - [test 4](|classes|STVectorField/examples/Set_test_4.F90)
!   sets the whole field before other tests
!
! See also: [[obj_Get2]]

INTERFACE
  MODULE SUBROUTINE obj_Set4(obj, VALUE, scale, addContribution)
    CLASS(STVectorField_), INTENT(INOUT) :: obj
    !! space-time vector field
    REAL(DFP), INTENT(IN) :: VALUE(:, :, :)
    !! values, `SIZE(VALUE)` is `(spaceCompo, timeCompo, tNodes)`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, default is 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add `scale * VALUE`, otherwise set it
  END SUBROUTINE obj_Set4
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Set one space-time component of all nodes from a vector
!
! Sets one space-time component at all nodes from a vector.
! The entry `VALUE(i)` goes to the component of node `i`.
! The arguments `spaceCompo` and `timeCompo` select the component.
!
! `SIZE(VALUE)` must equal the total number of nodes. Both components
! must be in range. Debug mode checks the ranges.
!
! Examples
!
! - [test 2](|classes|STVectorField/examples/Set_test_2.F90)
!
! See also: [[obj_Set3]]

INTERFACE
  MODULE SUBROUTINE obj_Set5( &
    obj, VALUE, spaceCompo, timeCompo, scale, addContribution)
    CLASS(STVectorField_), INTENT(INOUT) :: obj
    !! space-time vector field
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! nodal values of the component, one per node
    INTEGER(I4B), INTENT(IN) :: spaceCompo
    !! space component, `1` to `obj%spaceCompo`
    INTEGER(I4B), INTENT(IN) :: timeCompo
    !! time component, `1` to `obj%timeCompo`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, default is 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add `scale * VALUE`, otherwise set it
  END SUBROUTINE obj_Set5
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Set the same space-time values at the selected nodes
!
! Sets the same space-time values at each selected node.
! The entry `VALUE(s, t)` goes to space component `s` and time
! component `t` of every node in `globalNode`.
!
! `SIZE(VALUE, 1)` must equal `spaceCompo` and `SIZE(VALUE, 2)` must
! equal `timeCompo`. Debug mode checks this.
!
! @note
! The routine treats `globalNode` as local node numbers. In debug mode
! it raises an error if `islocal` is `.FALSE.`.
! @endnote
!
! Examples
!
! - [test 3](|classes|STVectorField/examples/Set_test_3.F90)
!
! See also: [[obj_Set1]], [[obj_Set7]]

INTERFACE
  MODULE SUBROUTINE obj_Set6( &
    obj, VALUE, globalNode, islocal, scale, addContribution)
    CLASS(STVectorField_), INTENT(INOUT) :: obj
    !! space-time vector field
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! local node numbers
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be `.TRUE.`, `globalNode` holds local node numbers
    REAL(DFP), INTENT(IN) :: VALUE(:, :)
    !! space-time values given to every selected node,
    !! `SIZE(VALUE)` is `(spaceCompo, timeCompo)`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, default is 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add `scale * VALUE`, otherwise set it
  END SUBROUTINE obj_Set6
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Set the selected nodes from a rank 3 array
!
! Sets the values of all components at the selected nodes from a rank 3
! array. The entry `VALUE(s, t, j)` goes to space component `s` and time
! component `t` of node `globalNode(j)`.
!
! `SIZE(VALUE)` must be `(spaceCompo, timeCompo, SIZE(globalNode))`.
! Debug mode checks this.
!
! @note
! The routine treats `globalNode` as local node numbers. In debug mode
! it raises an error if `islocal` is `.FALSE.`.
! @endnote
!
! Examples
!
! - [test 3](|classes|STVectorField/examples/Set_test_3.F90)
!
! See also: [[obj_Set1]], [[obj_Set6]]

INTERFACE
  MODULE SUBROUTINE obj_Set7( &
    obj, globalNode, islocal, VALUE, scale, addContribution)
    CLASS(STVectorField_), INTENT(INOUT) :: obj
    !! space-time vector field
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! local node numbers
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be `.TRUE.`, `globalNode` holds local node numbers
    REAL(DFP), INTENT(IN) :: VALUE(:, :, :)
    !! space-time values, `SIZE(VALUE)` is
    !! `(spaceCompo, timeCompo, SIZE(globalNode))`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, default is 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add `scale * VALUE`, otherwise set it
  END SUBROUTINE obj_Set7
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Set one space-time component of the selected nodes
!
! Sets one space-time component at the selected nodes from a vector.
! The entry `VALUE(j)` goes to the component of node `globalNode(j)`.
! The arguments `spaceCompo` and `timeCompo` select the component.
!
! `SIZE(VALUE)` must equal `SIZE(globalNode)`. Both components must be
! in range. Debug mode checks these conditions.
!
! @note
! The routine treats `globalNode` as local node numbers. In debug mode
! it raises an error if `islocal` is `.FALSE.`.
! @endnote
!
! Examples
!
! - [test 3](|classes|STVectorField/examples/Set_test_3.F90)
!
! See also: [[obj_Set5]], [[obj_Set7]]

INTERFACE
  MODULE SUBROUTINE obj_Set8( &
    obj, VALUE, globalNode, islocal, spaceCompo, timeCompo, scale, &
    addContribution)
    CLASS(STVectorField_), INTENT(INOUT) :: obj
    !! space-time vector field
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! nodal values of the component, one per selected node
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! local node numbers
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be `.TRUE.`, `globalNode` holds local node numbers
    INTEGER(I4B), INTENT(IN) :: spaceCompo
    !! space component, `1` to `obj%spaceCompo`
    INTEGER(I4B), INTENT(IN) :: timeCompo
    !! time component, `1` to `obj%timeCompo`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, default is 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add `scale * VALUE`, otherwise set it
  END SUBROUTINE obj_Set8
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Set one space-time component of one node
!
! Sets one value at one node, for one space component and one time
! component.
!
! If `addContribution` is true, it adds `scale * VALUE` to the current
! value instead.
!
! Examples
!
! - [test 1](|classes|STVectorField/examples/Set_test_1.F90)
!   the fourth part sets one entry
!
! See also: [[obj_Get5]]

INTERFACE
  MODULE SUBROUTINE obj_Set9( &
    obj, VALUE, globalNode, islocal, spaceCompo, timeCompo, scale, &
    addContribution)
    CLASS(STVectorField_), INTENT(INOUT) :: obj
    !! space-time vector field
    REAL(DFP), INTENT(IN) :: VALUE
    !! value to set
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! local node number
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true; debug mode raises an error otherwise
    INTEGER(I4B), INTENT(IN) :: spaceCompo
    !! space component, from 1 to `obj%spaceCompo`
    INTEGER(I4B), INTENT(IN) :: timeCompo
    !! time component, from 1 to `obj%timeCompo`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, default is 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, adds `scale * VALUE` to the current values; if false,
    !! replaces them
  END SUBROUTINE obj_Set9
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Set the selected nodes from a FEVariable
!
! Sets the values at the selected nodes from a finite element variable.
! `VALUE` must be a space-time `FEVariable_`.
! Its data has shape `(obj%spaceCompo, SIZE(globalNode), obj%timeCompo)`.
! This is the shape that [[obj_Get7]] returns.
! Hence you can give a variable from `Get` to `Set` directly.
!
! If `addContribution` is true, it adds `scale * VALUE` to the current
! values instead.
!
! @note
! Debug mode raises an error if `VALUE` is not a space-time variable.
! @endnote
!
! Examples
!
! - [test 4](|classes|STVectorField/examples/Set_test_4.F90)
!   the first and second parts use a `FEVariable_`
!
! See also: [[obj_Get7]], [[obj_GetFeVariable]], [[obj_Set14]]

INTERFACE
  MODULE SUBROUTINE obj_Set10( &
    obj, VALUE, globalNode, islocal, scale, addContribution)
    CLASS(STVectorField_), INTENT(INOUT) :: obj
    !! space-time vector field
    TYPE(FEVariable_), INTENT(IN) :: VALUE
    !! space-time FE variable, shape `(obj%spaceCompo, SIZE(globalNode),
    !! obj%timeCompo)`
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! local node numbers
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true; debug mode raises an error otherwise
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, default is 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, adds `scale * VALUE` to the current values; if false,
    !! replaces them
  END SUBROUTINE obj_Set10
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Set all values to one value
!
! Sets every value of the field to `scale * VALUE`.
! This covers all space and time components at all nodes.
!
! If `addContribution` is true, it adds `scale * VALUE` to the current
! values instead.
!
! Examples
!
! - [test 1](|classes|STVectorField/examples/Set_test_1.F90)
!   the first part sets all values
!
! See also: [[AbstractNodeField_:SetAll]]

INTERFACE
  MODULE SUBROUTINE obj_Set11(obj, VALUE, scale, addContribution)
    CLASS(STVectorField_), INTENT(INOUT) :: obj
    !! space-time vector field
    REAL(DFP), INTENT(IN) :: VALUE
    !! constant value for all entries
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, default is 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, adds `scale * VALUE` to the current values; if false,
    !! replaces them
  END SUBROUTINE obj_Set11
END INTERFACE

!----------------------------------------------------------------------------
!                                                              Set@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2023-12-10
! summary: Set several space components of one time component
!
! Sets several space components of one time component at all nodes.
! The space components are `spaceCompo(:)` and the time component is
! `timeCompo`.
!
! The shape of `VALUE` depends on `storageFMT`.
! Here `tNodes` is the number of nodes.
!
! - With `NODES_FMT`, `VALUE(j, i)` is space component `spaceCompo(j)`
!   of node `i`. `VALUE` has shape `(SIZE(spaceCompo), tNodes)`.
! - With `DOF_FMT`, `VALUE` is the transpose, with shape
!   `(tNodes, SIZE(spaceCompo))`.
!
! Debug mode checks the shape of `VALUE`.
!
! Examples
!
! - [test 2](|classes|STVectorField/examples/Set_test_2.F90)
!   the third part uses both storage formats
!
! See also: [[obj_Set13]]

INTERFACE
  MODULE SUBROUTINE obj_Set12( &
    obj, VALUE, spaceCompo, timeCompo, storageFMT, scale, addContribution)
    CLASS(STVectorField_), INTENT(INOUT) :: obj
    !! space-time vector field
    REAL(DFP), INTENT(IN) :: VALUE(:, :)
    !! values to set; with `NODES_FMT` the shape is
    !! `(SIZE(spaceCompo), tNodes)` and row `i` holds space component
    !! `spaceCompo(i)`; with `DOF_FMT` it is the transpose
    INTEGER(I4B), INTENT(IN) :: spaceCompo(:)
    !! several space components, each from 1 to `obj%spaceCompo`
    INTEGER(I4B), INTENT(IN) :: timeCompo
    !! time component, from 1 to `obj%timeCompo`
    INTEGER(I4B), INTENT(IN) :: storageFMT
    !! storage format of `VALUE`, `NODES_FMT` or `DOF_FMT`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, default is 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, adds `scale * VALUE` to the current values; if false,
    !! replaces them
  END SUBROUTINE obj_Set12
END INTERFACE

!----------------------------------------------------------------------------
!                                                              Set@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2023-12-10
! summary: Set several time components of one space component
!
! Sets several time components of one space component at all nodes.
! The time components are `timeCompo(:)` and the space component is
! `spaceCompo`.
!
! The shape of `VALUE` depends on `storageFMT`.
! Here `tNodes` is the number of nodes.
!
! - With `NODES_FMT`, `VALUE(j, i)` is time component `timeCompo(j)` of
!   node `i`. `VALUE` has shape `(SIZE(timeCompo), tNodes)`.
! - With `DOF_FMT`, `VALUE` is the transpose, with shape
!   `(tNodes, SIZE(timeCompo))`.
!
! Debug mode checks the shape of `VALUE`.
!
! Examples
!
! - [test 2](|classes|STVectorField/examples/Set_test_2.F90)
!   the fourth part uses both storage formats
!
! See also: [[obj_Set12]]

INTERFACE
  MODULE SUBROUTINE obj_Set13( &
    obj, VALUE, spaceCompo, timeCompo, storageFMT, scale, addContribution)
    CLASS(STVectorField_), INTENT(INOUT) :: obj
    !! space-time vector field
    REAL(DFP), INTENT(IN) :: VALUE(:, :)
    !! values to set; with `NODES_FMT` the shape is
    !! `(SIZE(timeCompo), tNodes)` and row `i` holds time component
    !! `timeCompo(i)`; with `DOF_FMT` it is the transpose
    INTEGER(I4B), INTENT(IN) :: spaceCompo
    !! space component, from 1 to `obj%spaceCompo`
    INTEGER(I4B), INTENT(IN) :: timeCompo(:)
    !! several time components, each from 1 to `obj%timeCompo`
    INTEGER(I4B), INTENT(IN) :: storageFMT
    !! storage format of `VALUE`, `NODES_FMT` or `DOF_FMT`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, default is 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, adds `scale * VALUE` to the current values; if false,
    !! replaces them
  END SUBROUTINE obj_Set13
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-29
! summary: Copy another space-time vector field
!
! Copies all values of `VALUE` into `obj`.
! `VALUE` can be a `STVectorField_` or any child, for example a
! `STVectorFieldLis_`.
! The two fields can use different engines.
! You can copy a native field into a LIS field and the other way round.
!
! @note
! `obj` and `VALUE` must have the same size. Debug mode checks this.
! @endnote
!
! Changes:
!   - 2026-11-15: `VALUE` can be a child of `STVectorField_` and use
!     another engine. Before, the copy worked for `TYPE IS
!     (STVectorField_)` and nothing else. (#633)
!   - 2026-11-17: used for `ASSIGNMENT(=)`. Before, `obj = VALUE` was the
!     intrinsic assignment, which copied the FEDOF pointers and `lis_ptr`.
!   - 2026-11-18: no longer bound to `ASSIGNMENT(=)`, because `VALUE` is
!     `INTENT(INOUT)`. Use `CALL obj%Set(VALUE=...)`. Now `obj = VALUE`
!     is the intrinsic assignment, a shallow copy of the FEDOF pointers
!     and `lis_ptr`. Do not use it.
!
! Examples
!
! - [test 4](|classes|STVectorField/examples/Set_test_4.F90)
!   the third part copies another field
!
! See also: [[obj_Set10]]

INTERFACE
  MODULE SUBROUTINE obj_Set14(obj, VALUE)
    CLASS(STVectorField_), INTENT(INOUT) :: obj
    !! space-time vector field
    CLASS(STVectorField_), INTENT(INOUT) :: VALUE
    !! space-time vector field to copy
  END SUBROUTINE obj_Set14
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-24
! summary: Set one time component from a vector field
!
! Copies the vector field `VALUE` into time component `timeCompo` of
! `obj`.
! Component `s` of `VALUE` goes to space component `s` of `obj` at that
! time.
! `VALUE` must have `obj%spaceCompo` components and the same DOFs as
! `obj`.
!
! `VALUE` can use any engine, for example a native engine or a LIS
! engine such as `VectorFieldLis_`.
!
! Changes:
!   - 2026-11-14: `VALUE` can be a `VectorFieldLis_`. Before, `GetPointer`
!     returned NULL and `SetMultiple` dereferenced it.
!
! Examples
!
! - [test 1](|classes|STVectorField/examples/SetFromVectorField_test_1.F90)
!   native vector field
! - [test 2](|classes|STVectorField/examples/SetFromVectorField_test_2.F90)
!   `VALUE` is a `VectorFieldLis_`
!
! See also: [[obj_SetToVectorField]]

INTERFACE
  MODULE SUBROUTINE obj_SetFromVectorField( &
    obj, VALUE, timeCompo, scale, addContribution)
    CLASS(STVectorField_), INTENT(INOUT) :: obj
    !! space-time vector field
    CLASS(VectorField_), INTENT(INOUT) :: VALUE
    !! vector field, any engine (native or LIS)
    INTEGER(I4B), INTENT(IN) :: timeCompo
    !! time component of `obj`, from 1 to `obj%timeCompo`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, default is 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, adds `scale * VALUE` to the current values; if false,
    !! replaces them
  END SUBROUTINE obj_SetFromVectorField
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-12-11
! summary: Set a vector field from one time component
!
! Copies time component `timeCompo` of `obj` into the vector field
! `VALUE`.
! Space component `s` of `obj` at that time goes to component `s` of
! `VALUE`.
! `VALUE` must have `obj%spaceCompo` components and the same DOFs as
! `obj`.
!
! `obj` can use any engine, for example a native engine or a LIS engine.
!
! Changes:
!   - 2026-11-15: `obj` can be a `STVectorFieldLis_`. Before, `GetPointer`
!     raised an error. (#633)
!
! Examples
!
! - [test 1](|classes|STVectorField/examples/SetFromVectorField_test_1.F90)
!   the second part shows `SetToVectorField`
!
! See also: [[obj_SetFromVectorField]]

INTERFACE
  MODULE SUBROUTINE obj_SetToVectorField(obj, VALUE, timeCompo, &
                                         scale, addContribution)
    CLASS(STVectorField_), INTENT(INOUT) :: obj
    !! space-time vector field
    CLASS(VectorField_), INTENT(INOUT) :: VALUE
    !! vector field, set from time component `timeCompo` of `obj`
    INTEGER(I4B), INTENT(IN) :: timeCompo
    !! time component of `obj`, from 1 to `obj%timeCompo`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, default is 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, adds `scale * obj` to the values of `VALUE`; if false,
    !! replaces them
  END SUBROUTINE obj_SetToVectorField
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-06
! summary: Set the values from a user function
!
! Sets all values of the field from a vector valued function of space
! and time.
! The function `func` takes four arguments `(x, y, z, t)`.
! It returns one value for each space component of the field.
!
! In each element, it interpolates each space component of `func` in
! the space of `fedof`. This sets all DOFs, for any order and basis.
!
! The meaning of `times` depends on the time basis:
!
! - Lagrange: `times(a)` is the interpolation point of time DOF `a`. Time
!   component `a` gets the interpolation of `func` at time `times(a)`.
!   `SIZE(times)` must equal `obj%timeCompo`. For order 1 these points are
!   the ends of the time slab.
! - Hierarchical: `times = [t1, t2]` holds the ends of the time element.
!   Time components 1 and 2 are the values at `t1` and `t2`. The others are
!   the L2 projection in time of `func` minus its linear interpolation
!   between `t1` and `t2`.
!
! If `times` is absent, the field is `func` at time 0, constant in time.
! For Lagrange, all time components get the same value. For hierarchical,
! time components 1 and 2 get this value and the others are 0.
!
! @note
! Debug mode checks the size of `times`, that its values are distinct, and
! that `func` is a vector function. It raises an error for any other time
! basis.
! @endnote
!
! @note
! `ivar`, `idof`, `spaceCompo` and `timeCompo` are not used.
! @endnote
!
! Changes:
!   - 2026-12-23: support of the hierarchical time basis.
!   - 2026-12-20: It skips inactive elements.
!   - 2026-11-15: interpolate element by element. Before, the method
!     set the mesh nodes (order 1 Lagrange) and nothing else. Debug
!     checks on the time basis.
!
! Examples
!
! - [test 1](|classes|STVectorField/examples/SetByFunction_test_1.F90)
!   order 1
! - [test 2](|classes|STVectorField/examples/SetByFunction_test_2.F90)
!   order 2 in space
! - [test 3](|classes|STVectorField/examples/SetByFunction_test_3.F90)
!   hierarchical time basis

INTERFACE
  MODULE SUBROUTINE obj_SetByFunction( &
    obj, func, times, ivar, idof, spaceCompo, timeCompo)
    CLASS(STVectorField_), INTENT(INOUT) :: obj
    !! space-time vector field
    CLASS(UserFunction_), INTENT(INOUT) :: func
    !! vector function with four arguments, returning `obj%spaceCompo` values
    REAL(DFP), OPTIONAL, INTENT(IN) :: times(:)
    !! Lagrange: interpolation points of the time DOFs, size
    !! `obj%timeCompo`; hierarchical: start and end of the time element;
    !! default is time 0
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: ivar
    !! not used
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: idof
    !! not used
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: spaceCompo
    !! not used
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: timeCompo
    !! not used
  END SUBROUTINE obj_SetByFunction
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-06
! summary: Get the values of a node, a component, or both
!
! Copies values of the field into the vector `VALUE`.
! The optional arguments that are present select which values.
! `tsize` returns the number of values written.
! In the list below, `s` is a space component and `t` is a time component.
!
! - `globalNode`, `spaceCompo`, `timeCompo`: one value, `tsize = 1`.
! - `globalNode` alone: all values of the node, in the order
!   `(s, t) = (1, 1), (2, 1), ...`. Here `tsize` is the number of space
!   components times the number of time components.
! - `globalNode`, `spaceCompo`: the time components of that node and
!   space component.
! - `globalNode`, `timeCompo`: the space components of that node and
!   time component.
! - `spaceCompo`, `timeCompo`: the component `(s, t)` at all nodes.
! - `spaceCompo` alone: all time components of `s`, time 1 first.
! - `timeCompo` alone: all space components of `t`, space 1 first.
!
! `globalNode` is a local node number.
!
! @note
! If none of `globalNode`, `spaceCompo` and `timeCompo` is present,
! `VALUE` is not changed and `tsize` is 0. Debug mode raises an error.
! @endnote
!
! Examples
!
! - [test 1](|classes|STVectorField/examples/Get_test_1.F90)
!   all seven cases
!
! See also: [[obj_Set3]], [[obj_Get4]]

INTERFACE
  MODULE SUBROUTINE obj_Get1( &
    obj, VALUE, tsize, globalNode, spaceCompo, timeCompo)
    CLASS(STVectorField_), INTENT(INOUT) :: obj
    !! space-time vector field
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! values copied from `obj`, must be large enough for the selection
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `VALUE`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: globalNode
    !! local node number
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: spaceCompo
    !! space component, from 1 to `obj%spaceCompo`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: timeCompo
    !! time component, from 1 to `obj%timeCompo`
  END SUBROUTINE obj_Get1
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Get all values in a rank 3 array
!
! Copies the values of all nodes into the rank 3 array `VALUE`.
! Here `tNodes` is the number of nodes.
! The layout depends on `storageFMT`.
!
! - With `NODES_FMT`, `VALUE(s, t, i)` is space component `s` and time
!   component `t` of node `i`. Then `(dim1, dim2, dim3)` is
!   `(obj%spaceCompo, obj%timeCompo, tNodes)`.
! - With `DOF_FMT`, `VALUE(i, s, t)` holds the same value. Then
!   `(dim1, dim2, dim3)` is `(tNodes, obj%spaceCompo, obj%timeCompo)`.
!
! `VALUE` must be at least as large as these sizes.
! The nodes are in local node order.
!
! Examples
!
! - [test 3](|classes|STVectorField/examples/Set_test_3.F90)
!   the first and second parts use `NODES_FMT` and `DOF_FMT`
!
! See also: [[obj_Set4]], [[obj_Get3]]

INTERFACE
  MODULE SUBROUTINE obj_Get2(obj, VALUE, storageFMT, dim1, dim2, dim3)
    CLASS(STVectorField_), INTENT(INOUT) :: obj
    !! space-time vector field
    REAL(DFP), INTENT(INOUT) :: VALUE(:, :, :)
    !! values, the layout depends on `storageFMT`
    INTEGER(I4B), INTENT(IN) :: storageFMT
    !! storage format of `VALUE`, `NODES_FMT` or `DOF_FMT`
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3
    !! sizes of the data written in `VALUE`, see the description
  END SUBROUTINE obj_Get2
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Get the values of the selected nodes in a rank 3 array
!
! Works like [[obj_Get2]], but for the nodes in `globalNode` alone.
! The layout depends on `storageFMT`.
!
! - With `NODES_FMT`, `VALUE(s, t, j)` is space component `s` and time
!   component `t` of node `globalNode(j)`. Then `(dim1, dim2, dim3)` is
!   `(obj%spaceCompo, obj%timeCompo, SIZE(globalNode))`.
! - With `DOF_FMT`, `VALUE(j, s, t)` holds the same value. Then
!   `(dim1, dim2, dim3)` is
!   `(SIZE(globalNode), obj%spaceCompo, obj%timeCompo)`.
!
! @note
! `islocal` must be true. Debug mode raises an error otherwise.
! @endnote
!
! Examples
!
! - [test 2](|classes|STVectorField/examples/Get_test_2.F90)
!   the first part uses `DOF_FMT`
! - [test 3](|classes|STVectorField/examples/Set_test_3.F90)
!   the third and fourth parts use `NODES_FMT`
!
! See also: [[obj_Set4]], [[obj_Get2]]

INTERFACE
  MODULE SUBROUTINE obj_Get3( &
    obj, VALUE, storageFMT, globalNode, islocal, dim1, dim2, dim3)
    CLASS(STVectorField_), INTENT(INOUT) :: obj
    !! space-time vector field
    REAL(DFP), INTENT(INOUT) :: VALUE(:, :, :)
    !! values, the layout depends on `storageFMT`
    INTEGER(I4B), INTENT(IN) :: storageFMT
    !! storage format of `VALUE`, `NODES_FMT` or `DOF_FMT`
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! local node numbers
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true; debug mode raises an error otherwise
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3
    !! sizes of the data written in `VALUE`, see the description
  END SUBROUTINE obj_Get3
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Get one space-time component of the selected nodes
!
! Gets one space component and one time component at the selected nodes.
! `VALUE(j)` is the value at node `globalNode(j)`.
! `tsize` returns `SIZE(globalNode)`.
!
! @note
! `islocal` must be true. Debug mode raises an error otherwise.
! Debug mode also checks that `spaceCompo` and `timeCompo` are in range.
! @endnote
!
! Examples
!
! - [test 3](|classes|STVectorField/examples/Set_test_3.F90)
!   the fifth part gets one component of two nodes
!
! See also: [[obj_Set8]]

INTERFACE
  MODULE SUBROUTINE obj_Get4( &
    obj, VALUE, tsize, globalNode, islocal, spaceCompo, timeCompo)
    CLASS(STVectorField_), INTENT(INOUT) :: obj
    !! space-time vector field
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! values at the selected nodes, `SIZE(VALUE) >= SIZE(globalNode)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `VALUE`
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! local node numbers
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true; debug mode raises an error otherwise
    INTEGER(I4B), INTENT(IN) :: spaceCompo
    !! space component, from 1 to `obj%spaceCompo`
    INTEGER(I4B), INTENT(IN) :: timeCompo
    !! time component, from 1 to `obj%timeCompo`
  END SUBROUTINE obj_Get4
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Get one space-time component of one node
!
! Gets the value of one space component and one time component at one
! node.
!
! @note
! `islocal` must be true. Debug mode raises an error otherwise.
! Debug mode also checks that `spaceCompo` and `timeCompo` are in range.
! @endnote
!
! Examples
!
! - [test 1](|classes|STVectorField/examples/Set_test_1.F90)
!   the fourth part sets and gets one entry
!
! See also: [[obj_Set9]]

INTERFACE
  MODULE SUBROUTINE obj_Get5( &
    obj, VALUE, globalNode, islocal, spaceCompo, timeCompo)
    CLASS(STVectorField_), INTENT(INOUT) :: obj
    !! space-time vector field
    REAL(DFP), INTENT(INOUT) :: VALUE
    !! value of the space-time component at the node
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! local node number
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true; debug mode raises an error otherwise
    INTEGER(I4B), INTENT(IN) :: spaceCompo
    !! space component, from 1 to `obj%spaceCompo`
    INTEGER(I4B), INTENT(IN) :: timeCompo
    !! time component, from 1 to `obj%timeCompo`
  END SUBROUTINE obj_Get5
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Get the space-time values of one node
!
! Gets all space-time values of one node in a matrix.
! `VALUE(s, t)` is space component `s` and time component `t` of the node.
! On return, `nrow` is `obj%spaceCompo` and `ncol` is `obj%timeCompo`.
!
! @note
! `islocal` must be true. Debug mode raises an error otherwise.
! @endnote
!
! Examples
!
! - [test 1](|classes|STVectorField/examples/Set_test_1.F90)
!   the third part gets the matrix of one node
! - [test 2](|classes|STVectorField/examples/Get_test_2.F90)
!   the second part
!
! See also: [[obj_Set1]]

INTERFACE
  MODULE SUBROUTINE obj_Get6(obj, VALUE, nrow, ncol, globalNode, islocal)
    CLASS(STVectorField_), INTENT(INOUT) :: obj
    !! space-time vector field
    REAL(DFP), INTENT(INOUT) :: VALUE(:, :)
    !! space-time values of the node, at least `(obj%spaceCompo,
    !! obj%timeCompo)` in size
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `VALUE`
    !! `nrow` is `obj%spaceCompo`, `ncol` is `obj%timeCompo`
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! local node number
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true; debug mode raises an error otherwise
  END SUBROUTINE obj_Get6
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Get the values of the selected nodes in a FEVariable
!
! Returns the values of the selected nodes as a finite element variable.
! `VALUE` is a nodal, vector, space-time `FEVariable_`.
! Its data has shape `(obj%spaceCompo, SIZE(globalNode), obj%timeCompo)`.
! Entry `(s, j, t)` is space component `s` and time component `t` of node
! `globalNode(j)`.
!
! @note
! `islocal` must be true. Debug mode raises an error otherwise.
! @endnote
!
! Examples
!
! - [test 2](|classes|STVectorField/examples/Get_test_2.F90)
!   the third part
! - [test 4](|classes|STVectorField/examples/Set_test_4.F90)
!   the first part gets a variable and sets it back
!
! See also: [[obj_Set10]], [[obj_GetFeVariable]]

INTERFACE
  MODULE SUBROUTINE obj_Get7(obj, VALUE, globalNode, islocal)
    CLASS(STVectorField_), INTENT(INOUT) :: obj
    !! space-time vector field
    TYPE(FEVariable_), INTENT(INOUT) :: VALUE
    !! nodal, vector, space-time variable, with data shape
    !! `(obj%spaceCompo, SIZE(globalNode), obj%timeCompo)`
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! local node numbers
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true; debug mode raises an error otherwise
  END SUBROUTINE obj_Get7
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetFEVariable@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-28
! summary: Get the values of the selected nodes in a FEVariable
!
! Returns the values of the selected nodes as a finite element variable.
! It does the same as [[obj_Get7]] and ignores `ivar`.
!
! The generic name `STVectorFieldGetFEVariable` also refers to this
! routine.
!
! Examples
!
! - [test 4](|classes|STVectorField/examples/Set_test_4.F90)
!   the first and second parts
!
! See also: [[obj_Get7]], [[obj_Set10]]

INTERFACE
  MODULE SUBROUTINE obj_GetFeVariable(obj, globalNode, islocal, VALUE, ivar)
    CLASS(STVectorField_), INTENT(INOUT) :: obj
    !! space-time vector field
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! local node numbers
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true; debug mode raises an error otherwise
    TYPE(FEVariable_), INTENT(INOUT) :: VALUE
    !! nodal, vector, space-time variable, see [[obj_Get7]]
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: ivar
    !! not used
  END SUBROUTINE obj_GetFeVariable
END INTERFACE

INTERFACE STVectorFieldGetFEVariable
  MODULE PROCEDURE obj_GetFeVariable
END INTERFACE STVectorFieldGetFEVariable

!----------------------------------------------------------------------------
!                                               ApplyDirichletBC@DBCMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-01-22
! summary: Apply a Dirichlet boundary condition
!
! Sets the values of one space component at the nodes of the boundary
! condition `dbc`, for every time component.
!
! 1. It asks `dbc` for the node numbers and the nodal values at `times`.
!    The values form a matrix with one column for each time component.
! 2. The space component is the DOF number of `dbc`.
! 3. For each time component `a`, it sets the space component at these
!    nodes to the values of column `a`.
!
! All other values of the field stay unchanged.
!
! @note
! The DOF number of `dbc` must not exceed `obj%spaceCompo`. Debug mode
! checks this.
! @endnote
!
! Examples
!
! - [test 1](|classes|STVectorField/examples/ApplyDirichletBC_test_1.F90)
!   the third part applies one `DirichletBC_`
!
! See also: [[obj_ApplyDirichletBC2]], [[obj_ApplyDirichletBC3]]

INTERFACE
  MODULE SUBROUTINE obj_ApplyDirichletBC1(obj, dbc, times)
    CLASS(STVectorField_), INTENT(INOUT) :: obj
    !! space-time vector field
    CLASS(DirichletBC_), INTENT(INOUT) :: dbc
    !! Dirichlet boundary condition
    REAL(DFP), INTENT(IN) :: times(:)
    !! times of the time nodes, `SIZE(times) = obj%timeCompo`
  END SUBROUTINE obj_ApplyDirichletBC1
END INTERFACE

!----------------------------------------------------------------------------
!                                               ApplyDirichletBC@DBCMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-01-22
! summary: Apply a list of Dirichlet boundary conditions
!
! Applies each Dirichlet boundary condition of the list `dbc`, in order.
! It skips pointers that are not associated.
! Each condition acts as in [[obj_ApplyDirichletBC1]].
!
! Examples
!
! - [test 1](|classes|STVectorField/examples/ApplyDirichletBC_test_1.F90)
!   the second part applies a vector of `DirichletBCPointer_`
!
! See also: [[obj_ApplyDirichletBC1]], [[obj_ApplyDirichletBC3]]

INTERFACE
  MODULE SUBROUTINE obj_ApplyDirichletBC2(obj, dbc, times)
    CLASS(STVectorField_), INTENT(INOUT) :: obj
    !! space-time vector field
    TYPE(DirichletBCPointer_), INTENT(INOUT) :: dbc(:)
    !! list of pointers to Dirichlet boundary conditions
    REAL(DFP), INTENT(IN) :: times(:)
    !! times of the time nodes, `SIZE(times) = obj%timeCompo`
  END SUBROUTINE obj_ApplyDirichletBC2
END INTERFACE

!----------------------------------------------------------------------------
!                                               ApplyDirichletBC@DBCMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-01-22
! summary: Apply the Dirichlet boundary conditions of the field
!
! Applies the Dirichlet boundary conditions stored in `obj%dbc`.
! Each condition acts as in [[obj_ApplyDirichletBC1]].
!
! Changes:
!   - 2026-12-20: It does nothing if the field has no Dirichlet boundary
!     condition.
!
! Examples
!
! - [test 1](|classes|STVectorField/examples/ApplyDirichletBC_test_1.F90)
!   the first part uses the conditions read from a toml file
! - [test 2](|classes|STVectorField/examples/ApplyDirichletBC_test_2.F90)
!   a field without Dirichlet conditions keeps its values
!
! See also: [[obj_ApplyDirichletBC1]], [[obj_ApplyDirichletBC2]]

INTERFACE
  MODULE SUBROUTINE obj_ApplyDirichletBC3(obj, times)
    CLASS(STVectorField_), INTENT(INOUT) :: obj
    !! space-time vector field
    REAL(DFP), INTENT(IN) :: times(:)
    !! times of the time nodes, `SIZE(times) = obj%timeCompo`
  END SUBROUTINE obj_ApplyDirichletBC3
END INTERFACE

!----------------------------------------------------------------------------
!                                         ApplyBodySource@BodySourceMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-12-11
! summary: Add the space-time body source given by a user function
!
! Adds a space-time body source given by a user function to `obj`.
! The method adds the new values to the current values of `obj`.
!
! The time element on `times` gives the time shape functions `T_a` and
! the time quadrature points. On each element, the method evaluates the
! source at the space-time quadrature points `(x, y, z, t)`. It then
! adds `scale * integral N_I T_a f_c` to space component `c`, time
! component `a` and node `I`.
!
! The source function must return `obj%spaceCompo` values. Hence
! `obj%spaceCompo` can differ from the dimension of the mesh.
!
! Changes:
!   - 2026-12-20: It skips inactive elements.
!
! Examples
!
! - [test 1](|classes|STVectorField/examples/ApplyBodySource_test_1.F90)
!
! See also: [[obj_ApplyBodySource2]], [[obj_ApplyBodySource3]]

INTERFACE
  MODULE SUBROUTINE obj_ApplyBodySource1(obj, bodySource, scale, times)
    CLASS(STVectorField_), INTENT(INOUT) :: obj
    !! space-time vector field, it receives the body source
    CLASS(UserFunction_), INTENT(INOUT) :: bodySource
    !! body source, a vector function of four arguments `(x, y, z, t)`
    !! it returns `obj%spaceCompo` values
    REAL(DFP), INTENT(IN) :: scale
    !! scale for the body source
    REAL(DFP), INTENT(IN) :: times(:)
    !! times of the time nodes of the time element,
    !! `SIZE(times) = obj%timeCompo`
  END SUBROUTINE obj_ApplyBodySource1
END INTERFACE

!----------------------------------------------------------------------------
!                                         ApplyBodySource@BodySourceMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-12-11
! summary: Add the body source given by a space-time vector field
!
! Adds the body source given by a space-time vector field to `obj`.
! The method adds the new values to the current values of `obj`.
!
! `bodySource` must live on the same mesh as `obj` and have the same
! `spaceCompo`. Its `fedof` and `timefedof` can differ from those of
! `obj`.
!
! On each element, the method does these steps.
!
! 1. It interpolates `bodySource` at the space-time quadrature points of
!    `obj`, using the shape functions of `bodySource`.
! 2. It integrates the test functions of `obj` times this value.
! 3. It adds `scale` times the integral to `obj`.
!
! The time element on `times` gives the time shape functions and the
! time quadrature points.
!
! In detail, the method adds `scale * integral N_I T_a f_c` to space
! component `c`, time component `a` and node `I`, as in
! [[obj_ApplyBodySource1]]. Here `f_c` is the interpolated source.
!
! Changes:
!   - 2026-12-20: It skips inactive elements.
! - 2026-11-15: implemented (it was a WIP stub); times argument added.
!
! Examples
!
! - [test 3](|classes|STVectorField/examples/ApplyBodySource_test_3.F90)
!
! See also: [[obj_ApplyBodySource1]], [[obj_ApplyBodySource3]]

INTERFACE
  MODULE SUBROUTINE obj_ApplyBodySource2(obj, bodySource, scale, times)
    CLASS(STVectorField_), INTENT(INOUT) :: obj
    !! space-time vector field, it receives the body source
    !! its shape functions are the test functions
    CLASS(STVectorField_), INTENT(INOUT) :: bodySource
    !! body source as a space-time vector field on the same mesh as `obj`
    REAL(DFP), INTENT(IN) :: scale
    !! scale for the body source
    REAL(DFP), INTENT(IN) :: times(:)
    !! times of the time nodes of the time element,
    !! `SIZE(times) = obj%timeCompo`
  END SUBROUTINE obj_ApplyBodySource2
END INTERFACE

!----------------------------------------------------------------------------
!                                         ApplyBodySource@BodySourceMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-12-11
! summary: Add the body source at one time given by a user function
!
! Adds the body source of a user function, taken at one time, to `obj`.
! The method adds the new values to the current values of `obj`.
!
! The method evaluates the source at the space quadrature points of
! each element with `t = times`. It then adds
! `scale * integral N_I f_c(x, times)` to space component `c` at node `I`.
!
! The values go to time component `timeCompo`. If `timeCompo` is absent,
! they go to every time component.
!
! The source function must return `obj%spaceCompo` values. It receives
! the coordinates `(x, y, z)` of the mesh and the time. Hence
! `obj%spaceCompo` can differ from the dimension of the mesh.
!
! Changes:
!
! - 2026-11-15: new `timeCompo` argument; the old code gave the source
!   to the wrong Set routine.
!
! Examples
!
! - [test 2](|classes|STVectorField/examples/ApplyBodySource_test_2.F90)
!
! See also: [[obj_ApplyBodySource1]]

INTERFACE
  MODULE SUBROUTINE obj_ApplyBodySource3(obj, bodySource, scale, times, &
                                         timeCompo)
    CLASS(STVectorField_), INTENT(INOUT) :: obj
    !! space-time vector field, it receives the body source
    CLASS(UserFunction_), INTENT(INOUT) :: bodySource
    !! body source, a vector function of four arguments `(x, y, z, t)`
    !! it returns `obj%spaceCompo` values
    REAL(DFP), INTENT(IN) :: scale
    !! scale for the body source
    REAL(DFP), INTENT(IN) :: times
    !! time given as the fourth argument of the body source
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: timeCompo
    !! time component that receives the source
    !! range: 1 to `obj%timeCompo`, default: all time components
  END SUBROUTINE obj_ApplyBodySource3
END INTERFACE

!----------------------------------------------------------------------------
!                                      ApplySurfaceNeumannBC@SurfaceNBCMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-12-11
! summary:  Add the surface Neumann boundary conditions
!
! Adds the contribution of the surface Neumann boundary conditions of the
! field to `obj`. The method adds the new values to the current values of
! `obj`. If the field has no Neumann boundary condition, nothing happens.
!
! For each Neumann boundary condition, the method does these steps.
!
! 1. It sets `nbcField` to zero.
! 2. It applies this condition alone to `nbcField` as Dirichlet values.
!    This extends the boundary data to the whole domain.
! 3. It integrates the test functions times `nbcField` over the facets of
!    the condition and over the time interval given by `times`.
! 4. It adds `scale` times this integral to `obj`.
!
! Each facet gets the data of its own condition alone. Hence an x and a y
! condition on the same boundary do not count twice. The contributions
! of several conditions add up.
!
! @note
! `nbcField` is a work field. Its values are overwritten. Initiate it
! with the structure of `obj`, as the examples do.
! @endnote
!
! In a broken space, the integral of each facet goes to the DOFs of its
! cell. The result is zero for order 0, which has no DOF on the facet.
!
! Changes:
!   - 2026-11-02: integrate each Neumann boundary condition with its own
!     data. Before, the method used the data of all conditions.
!   - 2026-11-03: give the nodal values to the force vector as
!     `(spaceCompo, nns, nnt)`. Before, the space and time nodes
!     had swapped places.
!   - 2026-12-11: support broken spaces
!
! Examples
!
! - [test 1](|classes|STVectorField/examples/ApplySurfaceNeumannBC_test_1.F90)
! - [test 2](|classes|STVectorField/examples/ApplySurfaceNeumannBC_test_2.F90)
!
! See also: [[obj_ApplyPointNeumannBC]]

INTERFACE
  MODULE SUBROUTINE obj_ApplySurfaceNeumannBC(obj, nbcField, scale, times)
    CLASS(STVectorField_), INTENT(INOUT) :: obj
    !! space-time vector field, it receives the Neumann contribution
    CLASS(STVectorField_), INTENT(INOUT) :: nbcField
    !! work field with the same structure as `obj`
    !! it holds the extension of the boundary data to the domain
    REAL(DFP), INTENT(IN) :: scale
    !! scale for the Neumann boundary conditions
    REAL(DFP), INTENT(IN) :: times(:)
    !! times of the time nodes of the time element,
    !! `SIZE(times) = obj%timeCompo`
  END SUBROUTINE obj_ApplySurfaceNeumannBC
END INTERFACE

!----------------------------------------------------------------------------
!                                         ApplyPointNeumannBC@PointNBCMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-12-11
! summary: Add the point Neumann boundary conditions
!
! Adds the point Neumann boundary conditions of the field to `obj`.
! The method adds the new values to the current values of `obj`.
! If the field has no point Neumann boundary condition, nothing happens.
!
! For each point Neumann boundary condition, the method does these steps.
!
! 1. It reads the node numbers and the nodal values `f_b` at the time
!    nodes `b` from the condition.
! 2. It multiplies the values by the time mass matrix
!    `ct(a, b) = integral T_a T_b dt`. The time element on `times` gives
!    the time shape functions `T_a`.
! 3. It adds `scale * sum_b ct(a, b) f_b(I)` to node `I` in time
!    component `a`.
!
! The values go to the space component of the condition, which is
! `nbc%GetDOFNo()`.
!
! Examples
!
! - [test 1](|classes|STVectorField/examples/ApplyPointNeumannBC_test_1.F90)
!   with `scale` 1, then with `scale` 0.5 on top of the existing values
!
! See also: [[obj_ApplySurfaceNeumannBC]]

INTERFACE
  MODULE SUBROUTINE obj_ApplyPointNeumannBC(obj, scale, times)
    CLASS(STVectorField_), INTENT(INOUT) :: obj
    !! space-time vector field, it receives the point Neumann values
    REAL(DFP), INTENT(IN) :: scale
    !! scale for the point Neumann boundary conditions
    REAL(DFP), INTENT(IN) :: times(:)
    !! times of the time nodes, `SIZE(times) = obj%timeCompo`
  END SUBROUTINE obj_ApplyPointNeumannBC
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE STVectorField_Class

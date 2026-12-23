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
! summary: Space-time scalar field
!
! This module defines [[STScalarField_]], a scalar field for
! space-time finite elements. The field has one space component and
! several time components. It stores its values in a node field.
!
! The module also defines `STScalarFieldPointer_`, the helper
! `STScalarFieldDeallocate` and the helper `STScalarFieldSafeAllocate`.
!
! See also: [[STScalarField_]]

MODULE STScalarField_Class
USE AbstractDomain_Class, ONLY: AbstractDomain_
USE AbstractField_Class, ONLY: AbstractField_
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE AbstractNodeField_Class, ONLY: AbstractNodeField_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: math => TypeMathOpt
USE DirichletBC_Class, ONLY: DirichletBCPointer_
USE DirichletBC_Class, ONLY: DirichletBC_
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOFPointer_
USE FEDOF_Class, ONLY: FEDOF_
USE FieldOpt_Class, ONLY: TypeFieldOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: NODES_FMT
USE GlobalData, ONLY: NodesToDOF
USE HDF5File_Class, ONLY: HDF5File_
USE ScalarField_Class, ONLY: ScalarField_
USE TimeFEDOF_Class, ONLY: TimeFEDOFPointer_
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
USE TimeOpt_Class, ONLY: TimeOpt_
USE tomlf, ONLY: toml_table
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE
PRIVATE

INTEGER(I4B), PARAMETER :: MYCONVERSION = TypeFieldOpt%conversionNodesToDOF

PUBLIC :: STScalarField_
PUBLIC :: STScalarFieldPointer_
PUBLIC :: STScalarFieldDeallocate
PUBLIC :: STScalarFieldSafeAllocate

!----------------------------------------------------------------------------
!                                                            STScalarField_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Space-time scalar field
!
! A space-time scalar field has one physical variable. It has one space
! component and `timeCompo` time components.
!
! `timeCompo` is the number of DOFs of the time element `timefedof`.
! For order 1 Lagrange in time, it is two.
!
! The field keeps its values in the vector of [[AbstractNodeField_]]. It
! uses the DOF storage format. The vector holds first the values of
! all space DOFs for time component 1. Then it holds those for time
! component 2, and so on.
!
! Let `tNodes` be the number of space DOFs of `fedof`. The value of
! space DOF `i` at time component `a` is entry `(a - 1) * tNodes + i`.
! For order 1 Lagrange, the space DOF `i` is the node number `i`.
!
! You set the values with `Set`, `SetByFunction` and
! `SetFromScalarField`. The boundary condition methods, such as
! `ApplyDirichletBC`, and the methods of [[AbstractNodeField_]] also
! change them. You read the values with `Get`, `GetFEVariable` and
! `SetToScalarField`.
!
! @note
! The specific bindings of the generics `Set`, `Get`,
! `ApplyDirichletBC` and `ApplyBodySource`, such as `Set1`, are
! private. Call them through the generic.
! @endnote
!
! See also: [[ScalarField_]], [[AbstractNodeField_]]

TYPE, EXTENDS(AbstractNodeField_) :: STScalarField_
  INTEGER(I4B), PUBLIC :: timeCompo = 0_I4B
  !! number of time components, the DOFs of the time element
  INTEGER(I4B), ALLOCATABLE :: idofs(:)
  !! DOF numbers of the time components, `[1, ..., timeCompo]`
CONTAINS
  ! @ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate1 => obj_Initiate1
  !! Initiate by copying another node field
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate2 => obj_Initiate2
  !! Initiate an instance of `STScalarField_` by passing arguments
  GENERIC, PUBLIC :: Initiate => Initiate2
  !! Generic method to initiate a space-time scalar field
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Deallocate the data stored inside the `STScalarField_` object
  FINAL :: obj_Final
  !! Finalizer

  ! @IOMethods
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  !! Initiate a space-time scalar field from a toml table
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the content of `STScalarField_`
  PROCEDURE, PUBLIC, PASS(obj) :: IMPORT => obj_Import
  !! Import the content of `STScalarField_` from an HDF5 file
  PROCEDURE, PUBLIC, PASS(obj) :: Export => obj_Export
  !! Export the content of `STScalarField_` to an HDF5 file

  ! @SetMethods
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set1 => obj_Set1
  !! Set all time components of one node
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set2 => obj_Set2
  !! Set time component a of all nodes to VALUE(a)
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set3 => obj_Set3
  !! Set one time component of all nodes to one value
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set4 => obj_Set4
  !! Set all entries from a rank-2 array
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set5 => obj_Set5
  !! Set one time component of all nodes from a vector
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set6 => obj_Set6
  !! Set one time component from a time component of another field
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set7 => obj_Set7
  !! Set all time components of the selected nodes
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set8 => obj_Set8
  !! Set the selected nodes from a rank-2 array
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set9 => obj_Set9
  !! Set one time component of the selected nodes
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set10 => obj_Set10
  !! Set one time component of one node
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set11 => obj_Set11
  !! Set the selected nodes from an FEVariable
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set12 => obj_Set12
  !! Set all entries to one value
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set13 => obj_Set13
  !! Copy another space-time scalar field, `CALL obj%Set(VALUE=...)`
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set14 => obj_Set14
  !! obj = [obj +] scale * VALUE, VALUE of any engine
  GENERIC, PUBLIC :: Set => Set1, Set2, Set3, Set4, Set5, Set6, &
    Set7, Set8, Set9, Set10, Set11, Set12, Set13, Set14
  !! Generic Set Method
  PROCEDURE, PUBLIC, NON_OVERRIDABLE, PASS(obj) ::  SetByFunction => &
    obj_SetByFunction
  !! Set by user function
  PROCEDURE, PUBLIC, NON_OVERRIDABLE, PASS(obj) :: SetFromScalarField => &
    obj_SetFromScalarField
  !! Set one time component from a scalar field
  PROCEDURE, PUBLIC, NON_OVERRIDABLE, PASS(obj) :: SetToScalarField => &
    obj_SetToScalarField
  !! Set a scalar field from one time component

  ! @GetMethods
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Get1 => obj_Get1
  !! Get all time components of one node, or all nodes of one time
  !! component
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Get2 => obj_Get2
  !! Get all values in a rank-2 array
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Get3 => obj_Get3
  !! Get the values of the selected nodes in a rank-2 array
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Get4 => obj_Get4
  !! Get one time component of the selected nodes
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Get5 => obj_Get5
  !! Get single entry; call GetSingle method
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Get6 => obj_Get6
  !! Get the values of the selected nodes in an FEVariable
  GENERIC, PUBLIC :: Get => Get1, Get2, Get3, Get4, Get5, Get6
  !! Generic Get method
  PROCEDURE, PUBLIC, PASS(obj) :: GetFEVariable => obj_GetFeVariable
  !! Get Finite Element variable

  ! @DirichletBCMethods
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: ApplyDirichletBC1 => &
    obj_ApplyDirichletBC1
  !! Apply one Dirichlet boundary condition
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: ApplyDirichletBC2 => &
    obj_ApplyDirichletBC2
  !! Apply a vector of Dirichlet boundary conditions
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: ApplyDirichletBC3 => &
    obj_ApplyDirichletBC3
  !! Apply the Dirichlet boundary conditions of the field
  GENERIC, PUBLIC :: ApplyDirichletBC => ApplyDirichletBC1, &
    ApplyDirichletBC2, ApplyDirichletBC3
  !! Apply Dirichlet boundary conditions

  ! @BodySourceMethods
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: ApplyBodySource1 => &
    obj_ApplyBodySource1
  !! Add contribution of body source to the scalar field
  !! body source is given as user function
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: ApplyBodySource2 => &
    obj_ApplyBodySource2
  !! Add contribution of body source to the scalar field
  !! body source is given external scalar field
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: ApplyBodySource3 => &
    obj_ApplyBodySource3
  !! Add contribution of body source to the scalar field
  !! body source is given as user function
  GENERIC, PUBLIC :: ApplyBodySource => ApplyBodySource1, &
    ApplyBodySource2, ApplyBodySource3
  !! Generic method for setting body source

  ! @SurfaceNBCMethods
  PROCEDURE, PUBLIC, NON_OVERRIDABLE, PASS(obj) :: ApplySurfaceNeumannBC => &
    obj_ApplySurfaceNeumannBC
  !! Add the load of the surface Neumann boundary conditions

  ! @PointNBCMethods
  PROCEDURE, PUBLIC, NON_OVERRIDABLE, PASS(obj) :: ApplyPointNeumannBC => &
    obj_ApplyPointNeumannBC
  !! Add the load of the point Neumann boundary conditions
END TYPE STScalarField_

!----------------------------------------------------------------------------
!                                                     STScalarFieldPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer to a space-time scalar field
!
! This type wraps a pointer to [[STScalarField_]]. Use it to build
! arrays of pointers to space-time scalar fields.
!
! See also: [[STScalarField_]]

TYPE :: STScalarFieldPointer_
  CLASS(STScalarField_), POINTER :: ptr => NULL()
  !! pointer to a space-time scalar field
END TYPE STScalarFieldPointer_

!----------------------------------------------------------------------------
!                                               Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-29
! summary: Initiate by copying another node field
!
! Initiates `obj` as a copy of the node field `obj2`.
! If `obj` is already initiated, the routine deallocates it first.
!
! The copy covers the name, engine, sizes, DOF data, FEDOF pointers,
! boundary condition pointers and values of `obj2`.
! `obj2` must be a `STScalarField_` or a child of it. The routine copies
! `timeCompo` and `idofs` too.
!
! Changes:
!   - 2026-12-20: Debug builds raise an error if `obj2` is not a
!     `STScalarField_`, see easifem/classes#1275.
!
! Examples
!
! - [test 1](|classes|STScalarField/examples/Initiate_test_1.F90)
!   copy of a field with `copyFull`
!
! See also: [[obj_Initiate2]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate1( &
    obj, obj2, copyFull, copyStructure, usePointer)
    CLASS(STScalarField_), INTENT(INOUT) :: obj
    !! space-time scalar field to be initiated
    CLASS(AbstractField_), INTENT(INOUT) :: obj2
    !! node field to copy, a child of `AbstractNodeField_`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: copyFull
    !! passed to `AbstractNodeField_` `Initiate`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: copyStructure
    !! passed to `AbstractNodeField_` `Initiate`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: usePointer
    !! passed to `AbstractNodeField_` `Initiate`
  END SUBROUTINE obj_Initiate1
END INTERFACE

!----------------------------------------------------------------------------
!                                               Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-19
! summary: Initiates a space-time scalar field by passing arguments
!
! Initiates `obj` with one physical variable and one space component.
! If `obj` is already initiated, the routine deallocates it first.
!
! The number of time components, `timeCompo`, comes from one of two
! sources.
!
! 1. If `timefedof` is present and initiated, `timeCompo` is the total
!    DOF of `timefedof`.
! 2. Otherwise `timeCompo` is the argument `timeCompo`.
!
! The array `idofs` becomes `[1, ..., timeCompo]`.
! The size of the field is `fedof%GetTotalDOF() * timeCompo`.
! The first character of `name` names the physical variable.
!
! @note
! In debug mode, the routine raises an error if it needs `timeCompo`
! and `timeCompo` is missing.
! @endnote
!
! Examples
!
! - [test 1](|classes|STScalarField/examples/Initiate_test_1.F90)
!   with `timefedof` and with `timeCompo`
!
! See also: [[obj_Initiate1]], [[obj_ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate2(obj, name, engine, fedof, geofedof, &
                                  fieldType, comm, local_n, global_n, &
                                  timeCompo, timefedof)
    CLASS(STScalarField_), INTENT(INOUT) :: obj
    !! space-time scalar field
    CHARACTER(*), INTENT(IN) :: name
    !! name of the field
    CHARACTER(*), INTENT(IN) :: engine
    !! name of the engine
    CLASS(FEDOF_), TARGET, INTENT(IN) :: fedof
    !! FEDOF of the field
    CLASS(FEDOF_), TARGET, INTENT(IN) :: geofedof
    !! FEDOF of the geometry
    INTEGER(I4B), INTENT(IN), OPTIONAL :: fieldType
    !! field type, default `FIELD_TYPE_NORMAL`
    !! options are `FIELD_TYPE_NORMAL` and `FIELD_TYPE_CONSTANT`
    INTEGER(I4B), INTENT(IN), OPTIONAL :: comm
    !! communication group, used in a parallel environment
    INTEGER(I4B), INTENT(IN), OPTIONAL :: local_n
    !! local size of the field on each processor,
    !! used in a parallel environment
    INTEGER(I4B), INTENT(IN), OPTIONAL :: global_n
    !! global size of the field over all processors,
    !! used in a parallel environment
    INTEGER(I4B), INTENT(IN), OPTIONAL :: timeCompo
    !! number of time components, used when `timefedof` is absent
    !! or not initiated
    CLASS(TimeFEDOF_), TARGET, INTENT(IN), OPTIONAL :: timefedof
    !! FEDOF in time; if initiated, `timeCompo` is its total DOF
  END SUBROUTINE obj_Initiate2
END INTERFACE

!----------------------------------------------------------------------------
!                                             Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Deallocate the data stored inside a space-time scalar field
!
! Sets `timeCompo` to zero, frees `idofs` and frees the data of the
! parent node field.
!
! Examples
!
! - [test 1](|classes|STScalarField/examples/Deallocate_test_1.F90)
!
! See also: [[obj_Initiate2]]

INTERFACE STScalarFieldDeallocate
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(STScalarField_), INTENT(INOUT) :: obj
    !! space-time scalar field
  END SUBROUTINE obj_Deallocate
END INTERFACE STScalarFieldDeallocate

!----------------------------------------------------------------------------
!                              STScalarFieldSafeAllocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-09-25
! summary: Safely allocate a vector of STScalarFieldPointer_
!
! Makes sure `obj` has at least `newsize` entries.
!
! 1. If `obj` is not allocated, it is allocated with `newsize` entries.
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
! - [test 1](|classes|STScalarField/examples/STScalarFieldSafeAllocate_test_1.F90)
!
! See also: [[obj_Deallocate_ptr_vector]]

INTERFACE STScalarFieldSafeAllocate
  MODULE SUBROUTINE obj_STScalarFieldSafeAllocate1(obj, newsize)
    TYPE(STScalarFieldPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! allocatable scalar field pointer
    INTEGER(I4B), INTENT(IN) :: newsize
    !! new size of obj
  END SUBROUTINE obj_STScalarFieldSafeAllocate1
END INTERFACE STScalarFieldSafeAllocate

!----------------------------------------------------------------------------
!                                             Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-09-25
! summary: Deallocate a vector of STScalarFieldPointer_
!
! Deallocates each field that an entry of `obj` points to.
! Then it deallocates `obj`.
!
! Examples
!
! - [test 1](|classes|STScalarField/examples/Deallocate_test_1.F90)
!
! See also: [[obj_Deallocate]]

INTERFACE STScalarFieldDeallocate
  MODULE SUBROUTINE obj_Deallocate_ptr_vector(obj)
    TYPE(STScalarFieldPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! vector of space-time scalar field pointers
  END SUBROUTINE obj_Deallocate_ptr_vector
END INTERFACE STScalarFieldDeallocate

!----------------------------------------------------------------------------
!                                                  Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Finalizer, deallocates the field
!
! The compiler calls this routine when a `STScalarField_` is finalized.
! It does the same as [[obj_Deallocate]].
!
! See also: [[obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(STScalarField_), INTENT(INOUT) :: obj
    !! space-time scalar field
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                  ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-15
! summary: Initiate a space-time scalar field from a toml table
!
! Initiates the field from the toml table `table`.
!
! 1. It reads `name`, `engine`, `fieldType` and `timeCompo` from `table`.
! 2. It initiates `fedof`, `geofedof` and `timefedof` from `table`, if
!    they are not initiated yet.
! 3. It initiates the field with [[obj_Initiate2]].
! 4. It reads the boundary conditions from `table`.
!
! The key `spaceCompo` is not used.
!
! @note
! In debug mode, an error is raised if `table` has no `timeCompo` and
! `timefedof` is not present.
! @endnote
!
! The ImportFromToml methods of `AbstractNodeField_` that read a file or
! a table name call this method.
!
! Examples
!
! - [test 1](|classes|STScalarField/examples/ImportFromToml_test_1.F90)
!
! See also: [[obj_Initiate2]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table, fedof, geofedof, &
                                        timefedof, dom)
    CLASS(STScalarField_), INTENT(INOUT) :: obj
    !! space-time scalar field
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table of the field
    CLASS(FEDOF_), TARGET, INTENT(INOUT) :: fedof, geofedof
    !! FEDOF of the field and of the geometry, initiated from table
    !! if they are not initiated
    CLASS(TimeFEDOF_), TARGET, OPTIONAL, INTENT(INOUT) :: timefedof
    !! FEDOF in time, initiated from table if it is not initiated.
    !! If it is absent, `timeCompo` is read from table.
    CLASS(AbstractDomain_), OPTIONAL, TARGET, INTENT(IN) :: dom
    !! domain, needed when fedof or geofedof is not initiated
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Display the content of [[STScalarField_]]
!
! Prints the node field data, then `timeCompo`, to the unit `unitno`.
! The message `msg` is printed first.
!
! Examples
!
! - [test 1](|classes|STScalarField/examples/Display_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(STScalarField_), INTENT(INOUT) :: obj
    !! space-time scalar field
    CHARACTER(*), INTENT(IN) :: msg
    !! message displayed first
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number, default is stdout
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Import@HDFMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-16
! summary: Import the field from an HDF5 file
!
! Reads a field written by [[obj_Export]] from the group `group` of
! the HDF5 file `hdf5`.
! If `obj` is already initiated, it is deallocated first.
!
! 1. It reads the node field data (DOF, size and values).
!    The FEDOFs and the TimeFEDOF are not stored in the file.
!    Pass them as arguments.
! 2. It reads `timeCompo` from `group/IntR0/timeCompo`.
! 3. It reads `idofs` from `group/IntR1/idofs`.
!
! @note
! In debug mode, an error is raised if one of these datasets is missing.
! @endnote
!
! Examples
!
! - [test 1](|classes|STScalarField/examples/Import_test_1.F90)
!
! See also: [[obj_Export]]

INTERFACE
  MODULE SUBROUTINE obj_Import(obj, hdf5, group, fedof, fedofs, timefedof, &
                               timefedofs, geofedof, geofedofs)
    CLASS(STScalarField_), INTENT(INOUT) :: obj
    !! space-time scalar field
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file, opened for reading
    CHARACTER(*), INTENT(IN) :: group
    !! group in the HDF5 file
    CLASS(FEDOF_), TARGET, OPTIONAL, INTENT(IN) :: fedof, geofedof
    !! FEDOF of the field and FEDOF of the geometry
    TYPE(FEDOFPointer_), OPTIONAL, INTENT(IN) :: fedofs(:), geofedofs(:)
    !! FEDOFs for multiple physical variables
    CLASS(TimeFEDOF_), TARGET, OPTIONAL, INTENT(IN) :: timefedof
    !! TimeFEDOF of the field
    TYPE(TimeFEDOFPointer_), OPTIONAL, INTENT(IN) :: timefedofs(:)
    !! TimeFEDOFs for multiple physical variables
  END SUBROUTINE obj_Import
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Export@HDFMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-16
! summary: Export the field to an HDF5 file
!
! Writes the field to the group `group` of the HDF5 file `hdf5`.
!
! 1. It writes the node field data (DOF, size and values) in `group`.
! 2. It writes `timeCompo` in `group/IntR0/timeCompo`.
! 3. It writes `idofs` in `group/IntR1/idofs`.
!
! [[obj_Import]] reads the field back.
!
! Examples
!
! - [test 1](|classes|STScalarField/examples/Export_test_1.F90)
!
! See also: [[obj_Import]]

INTERFACE
  MODULE SUBROUTINE obj_Export(obj, hdf5, group)
    CLASS(STScalarField_), INTENT(INOUT) :: obj
    !! space-time scalar field
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file, opened for writing
    CHARACTER(*), INTENT(IN) :: group
    !! group in the HDF5 file
  END SUBROUTINE obj_Export
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Set all time components of one node
!
! Sets the values of all time components at the node `globalNode`.
! `VALUE(a)` is the value of time component `a`.
!
! By default, each entry becomes `scale * VALUE(a)`.
! If `addContribution` is true, it adds `scale * VALUE(a)` to the
! current entry instead.
!
! @note
! `islocal` must be true. In debug mode, any other value raises an error.
! @endnote
!
! In debug mode, the routine also raises an error in three cases.
! The field `obj` is not initiated.
! The field `obj` is a constant field.
! `SIZE(VALUE)` differs from `obj%timeCompo`.
!
! Examples
!
! - [test 1](|classes|STScalarField/examples/Set_test_1.F90)
!   sets one node, with and without `addContribution`
!
! See also: [[obj_Set7]], [[obj_Set10]]

INTERFACE
  MODULE SUBROUTINE obj_Set1( &
    obj, globalNode, islocal, VALUE, scale, addContribution)
    CLASS(STScalarField_), INTENT(INOUT) :: obj
    !! space-time scalar field
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! local node number
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true; the number is a local node number
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values at the node, `SIZE(VALUE) = obj%timeCompo`
    !! `VALUE(a)` is the value of time component `a`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! add (true) or set (false, default)
  END SUBROUTINE obj_Set1
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Set time component a of all nodes to VALUE(a)
!
! Sets every entry of time component `a` to one number, `VALUE(a)`.
! This is done for each time component.
!
! By default, the entries become `scale * VALUE(a)`.
! If `addContribution` is true, it adds `scale * VALUE(a)` to the
! current entries instead.
!
! In debug mode, the routine raises an error in three cases.
! The field `obj` is not initiated.
! The field `obj` is a constant field.
! `SIZE(VALUE)` differs from `obj%timeCompo`.
!
! Examples
!
! - [test 1](|classes|STScalarField/examples/Set_test_1.F90)
!   one value for each time component
!
! See also: [[obj_Set1]], [[obj_Set12]]

INTERFACE
  MODULE SUBROUTINE obj_Set2(obj, VALUE, scale, addContribution)
    CLASS(STScalarField_), INTENT(INOUT) :: obj
    !! space-time scalar field
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! one value for each time component
    !! `SIZE(VALUE) = obj%timeCompo`
    !! `VALUE(a)` is the value of time component `a`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! add (true) or set (false, default)
  END SUBROUTINE obj_Set2
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Set one time component of all nodes to one value
!
! Sets every entry of time component `timeCompo` to one number.
! The other time components stay unchanged.
!
! By default, the entries become `scale * VALUE`.
! If `addContribution` is true, it adds `scale * VALUE` to the current
! entries instead.
!
! In debug mode, the routine raises an error in three cases.
! The field `obj` is not initiated.
! The field `obj` is a constant field.
! `timeCompo` is outside `[1, obj%timeCompo]`.
!
! Examples
!
! - [test 1](|classes|STScalarField/examples/Set_test_2.F90)
!   one time component set to one value
!
! See also: [[obj_Set5]], [[obj_Set9]], [[obj_Set7]]

INTERFACE
  MODULE SUBROUTINE obj_Set3(obj, VALUE, timeCompo, scale, addContribution)
    CLASS(STScalarField_), INTENT(INOUT) :: obj
    !! space-time scalar field
    REAL(DFP), INTENT(IN) :: VALUE
    !! value to be set in every entry of the time component
    INTEGER(I4B), INTENT(IN) :: timeCompo
    !! time component, `1 <= timeCompo <= obj%timeCompo`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! add (true) or set (false, default)
  END SUBROUTINE obj_Set3
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Set all entries from a rank-2 array
!
! Sets all entries of the field from the matrix `VALUE`.
! The argument `storageFMT` tells how `VALUE` is laid out.
!
! 1. With `TypeFieldOpt%storageFormatDOF`, `VALUE(i, a)` is the value
!    at node `i` for time component `a`.
!    The shape of `VALUE` is `[tNodes, timeCompo]`.
! 2. With `TypeFieldOpt%storageFormatNodes`, `VALUE(a, i)` is the value
!    for time component `a` at node `i`.
!    The shape of `VALUE` is `[timeCompo, tNodes]`.
!
! Here `tNodes` is the number of space nodes.
! The node number `i` is a local node number.
!
! By default, the entries become `scale * VALUE`.
! If `addContribution` is true, it adds `scale * VALUE` to the current
! entries instead.
!
! In debug mode, the routine raises an error in three cases.
! The field `obj` is not initiated.
! The field `obj` is a constant field.
! The shape of `VALUE` is wrong.
!
! Examples
!
! - [test 1](|classes|STScalarField/examples/Set_test_3.F90)
!   both storage formats, with and without `addContribution`
!
! See also: [[obj_Set8]], [[obj_Get2]]

INTERFACE
  MODULE SUBROUTINE obj_Set4(obj, VALUE, storageFMT, scale, addContribution)
    CLASS(STScalarField_), INTENT(INOUT) :: obj
    !! space-time scalar field
    REAL(DFP), INTENT(IN) :: VALUE(:, :)
    !! values to be set
    !! DOF format: `SIZE(VALUE) = [tNodes, timeCompo]`
    !! NODES format: `SIZE(VALUE) = [timeCompo, tNodes]`
    INTEGER(I4B), INTENT(IN) :: storageFMT
    !! storage format of `VALUE`, either
    !! `TypeFieldOpt%storageFormatDOF` or
    !! `TypeFieldOpt%storageFormatNodes`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! add (true) or set (false, default)
  END SUBROUTINE obj_Set4
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Set one time component of all nodes from a vector
!
! Sets time component `timeCompo` from the vector `VALUE`.
! `VALUE(i)` is the value at the `i`-th space node.
! The other time components stay unchanged.
!
! By default, the entries become `scale * VALUE(i)`.
! If `addContribution` is true, it adds `scale * VALUE(i)` to the
! current entries instead.
!
! In debug mode, the routine raises an error in four cases.
! The field `obj` is not initiated.
! The field `obj` is a constant field.
! `timeCompo` is outside `[1, obj%timeCompo]`.
! `SIZE(VALUE)` differs from the number of space nodes.
!
! Examples
!
! - [test 1](|classes|STScalarField/examples/Set_test_2.F90)
!   one time component set from a vector
!
! See also: [[obj_Set3]], [[obj_Set9]]

INTERFACE
  MODULE SUBROUTINE obj_Set5(obj, VALUE, timeCompo, scale, addContribution)
    CLASS(STScalarField_), INTENT(INOUT) :: obj
    !! space-time scalar field
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values at the space nodes, one for each space node
    INTEGER(I4B), INTENT(IN) :: timeCompo
    !! time component, `1 <= timeCompo <= obj%timeCompo`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! add (true) or set (false, default)
  END SUBROUTINE obj_Set5
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Set one time component from a time component of another field
!
! Copies time component `valueTimeCompo` of `VALUE` into time component
! `objTimeCompo` of `obj`.
! The other time components of `obj` stay unchanged.
!
! By default, the entries become `scale * VALUE`.
! If `addContribution` is true, it adds `scale * VALUE` to the current
! entries of `obj` instead.
!
! @note
! The two time components must have the same number of space nodes.
! @endnote
!
! In debug mode, the routine raises an error in four cases.
! Either `obj` or `VALUE` is not initiated.
! The field `obj` is a constant field.
! A time component is out of range.
! The two time components differ in size.
!
! Examples
!
! - [test 1](|classes|STScalarField/examples/Set_test_5.F90)
!   with and without `addContribution`
!
! See also: [[obj_SetFromScalarField]], [[obj_Set13]]

INTERFACE
  MODULE SUBROUTINE obj_Set6(obj, objTimeCompo, VALUE, valueTimeCompo, &
                             scale, addContribution)
    CLASS(STScalarField_), INTENT(INOUT) :: obj
    !! space-time scalar field to be changed
    INTEGER(I4B), INTENT(IN) :: objTimeCompo
    !! time component of `obj` to be set,
    !! `1 <= objTimeCompo <= obj%timeCompo`
    CLASS(STScalarField_), INTENT(INOUT) :: VALUE
    !! space-time scalar field with the same space DOFs as `obj`
    INTEGER(I4B), INTENT(IN) :: valueTimeCompo
    !! time component of `VALUE`,
    !! `1 <= valueTimeCompo <= VALUE%timeCompo`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! add (true) or set (false, default)
  END SUBROUTINE obj_Set6
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Set all time components of the selected nodes
!
! Sets all time components at each node of `globalNode`.
! `VALUE(a)` is the value of time component `a`.
! All selected nodes get the same values.
!
! By default, each entry becomes `scale * VALUE(a)`.
! If `addContribution` is true, it adds `scale * VALUE(a)` to the
! current entry instead.
!
! @note
! `islocal` must be true. In debug mode, any other value raises an error.
! @endnote
!
! Examples
!
! - [test 1](|classes|STScalarField/examples/Set_test_2.F90)
!   selected nodes, all time components
!
! See also: [[obj_Set1]], [[obj_Set3]]

INTERFACE
  MODULE SUBROUTINE obj_Set7( &
    obj, VALUE, globalNode, islocal, scale, addContribution)
    CLASS(STScalarField_), INTENT(INOUT) :: obj
    !! space-time scalar field
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! local node numbers
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true; the numbers are local node numbers
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values to be set, `SIZE(VALUE) = obj%timeCompo`
    !! `VALUE(a)` is the value of time component `a`
    !! all selected nodes get the same values
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! add (true) or set (false, default)
  END SUBROUTINE obj_Set7
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Set the selected nodes from a rank-2 array
!
! Sets the selected nodes from the matrix `VALUE`.
! The argument `storageFMT` tells how `VALUE` is laid out.
!
! 1. With `TypeFieldOpt%storageFormatNodes`, `VALUE(a, j)` is the value
!    of time component `a` at `globalNode(j)`.
!    The shape of `VALUE` is `[timeCompo, SIZE(globalNode)]`.
! 2. With `TypeFieldOpt%storageFormatDOF`, `VALUE(j, a)` is the same
!    value.
!    The shape of `VALUE` is `[SIZE(globalNode), timeCompo]`.
!
! By default, the entries become `scale * VALUE`.
! If `addContribution` is true, it adds `scale * VALUE` to the current
! entries instead.
!
! @note
! `islocal` must be true. In debug mode, any other value raises an error.
! @endnote
!
! In debug mode, the routine also raises an error in three cases.
! The field `obj` is not initiated.
! The field `obj` is a constant field.
! The shape of `VALUE` is wrong.
!
! Examples
!
! - [test 1](|classes|STScalarField/examples/Set_test_3.F90)
!   selected nodes in both storage formats
!
! See also: [[obj_Set4]], [[obj_Get3]]

INTERFACE
  MODULE SUBROUTINE obj_Set8( &
    obj, globalNode, islocal, VALUE, storageFMT, scale, addContribution)
    CLASS(STScalarField_), INTENT(INOUT) :: obj
    !! space-time scalar field
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! local node numbers
    REAL(DFP), INTENT(IN) :: VALUE(:, :)
    !! values to be set
    !! NODES format: `SIZE(VALUE) = [timeCompo, SIZE(globalNode)]`
    !! DOF format: `SIZE(VALUE) = [SIZE(globalNode), timeCompo]`
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true; the numbers are local node numbers
    INTEGER(I4B), INTENT(IN) :: storageFMT
    !! storage format of `VALUE`
    !! `TypeFieldOpt%storageFormatNodes` or
    !! `TypeFieldOpt%storageFormatDOF`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! add (true) or set (false, default)
  END SUBROUTINE obj_Set8
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Set one time component of the selected nodes
!
! Sets time component `timeCompo` at the nodes in `globalNode`.
! `VALUE(j)` is the value at `globalNode(j)`.
! The other time components stay unchanged.
!
! By default, the entries become `scale * VALUE(j)`.
! If `addContribution` is true, it adds `scale * VALUE(j)` to the
! current entries instead.
!
! @note
! `islocal` must be true. In debug mode, any other value raises an error.
! @endnote
!
! In debug mode, the routine also raises an error in four cases.
! The field `obj` is not initiated.
! The field `obj` is a constant field.
! `timeCompo` is outside `[1, obj%timeCompo]`.
! `SIZE(VALUE)` differs from `SIZE(globalNode)`.
!
! Examples
!
! - [test 1](|classes|STScalarField/examples/Set_test_2.F90)
!   one time component at selected nodes
!
! See also: [[obj_Set3]], [[obj_Get4]]

INTERFACE
  MODULE SUBROUTINE obj_Set9( &
    obj, VALUE, globalNode, islocal, timeCompo, scale, addContribution)
    CLASS(STScalarField_), INTENT(INOUT) :: obj
    !! space-time scalar field
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values to be set, one for each node of `globalNode`
    !! `SIZE(VALUE) = SIZE(globalNode)`
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! local node numbers
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true; the numbers are local node numbers
    INTEGER(I4B), INTENT(IN) :: timeCompo
    !! time component, `1 <= timeCompo <= obj%timeCompo`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! add (true) or set (false, default)
  END SUBROUTINE obj_Set9
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Set one time component of one node
!
! Sets time component `timeCompo` at the node `globalNode` to one value.
!
! By default, the entry becomes `scale * VALUE`.
! If `addContribution` is true, it adds `scale * VALUE` to the current
! entry instead.
!
! @note
! `islocal` must be true. In debug mode, any other value raises an error.
! @endnote
!
! In debug mode, the routine also raises an error in three cases.
! The field `obj` is not initiated.
! The field `obj` is a constant field.
! `timeCompo` is outside `[1, obj%timeCompo]`.
!
! Examples
!
! - [test 1](|classes|STScalarField/examples/Set_test_1.F90)
!   one entry
!
! See also: [[obj_Set1]], [[obj_Get5]]

INTERFACE
  MODULE SUBROUTINE obj_Set10( &
    obj, VALUE, globalNode, islocal, timeCompo, scale, addContribution)
    CLASS(STScalarField_), INTENT(INOUT) :: obj
    !! space-time scalar field
    REAL(DFP), INTENT(IN) :: VALUE
    !! value to be set
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! local node number
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true; the number is a local node number
    INTEGER(I4B), INTENT(IN) :: timeCompo
    !! time component, `1 <= timeCompo <= obj%timeCompo`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! add (true) or set (false, default)
  END SUBROUTINE obj_Set10
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Set the selected nodes from an FEVariable
!
! Sets the values of all time components at the nodes `globalNode`.
! The values come from a nodal, scalar, space-time `FEVariable_`.
!
! By default, each entry becomes `scale * VALUE`.
! If `addContribution` is true, it adds `scale * VALUE` to the current
! entry instead.
!
! `VALUE%val(j, a)` is the value at `globalNode(j)` for time component
! `a`. The shape `VALUE%s` is `[SIZE(globalNode), obj%timeCompo]`.
! This is the layout that [[obj_Get6]] and [[obj_GetFeVariable]] return.
!
! @note
! `islocal` must be true. In debug mode, any other value raises an error.
! @endnote
!
! In debug mode, the routine also raises an error in four cases.
! The field `obj` is not initiated.
! The field `obj` is a constant field.
! The shape of `VALUE` does not match.
! The variable type is not space-time.
!
! Examples
!
! - [test 4](|classes|STScalarField/examples/Set_test_4.F90)
!   `FEVariable_` at two nodes
!
! See also: [[obj_Get6]], [[obj_Set9]]

INTERFACE
  MODULE SUBROUTINE obj_Set11( &
    obj, VALUE, globalNode, islocal, scale, addContribution)
    CLASS(STScalarField_), INTENT(INOUT) :: obj
    !! space-time scalar field
    TYPE(FEVariable_), INTENT(IN) :: VALUE
    !! nodal, scalar, space-time `FEVariable_`,
    !! `VALUE%s = [SIZE(globalNode), obj%timeCompo]`
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! local node numbers
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true; `globalNode` holds local node numbers
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! add (true) or set (false, default)
  END SUBROUTINE obj_Set11
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-24
! summary: Set all entries to one value
!
! Sets every entry of the field to `scale * VALUE`.
! This covers all time components at all nodes.
!
! If `addContribution` is true, it adds `scale * VALUE` to the current
! entries instead.
!
! Examples
!
! - [test 1](|classes|STScalarField/examples/Set_test_1.F90)
!   all entries to one value
!
! See also: [[obj_Set1]]

INTERFACE
  MODULE SUBROUTINE obj_Set12(obj, VALUE, scale, addContribution)
    CLASS(STScalarField_), INTENT(INOUT) :: obj
    !! space-time scalar field
    REAL(DFP), INTENT(IN) :: VALUE
    !! value for every entry
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! add (true) or set (false, default)
  END SUBROUTINE obj_Set12
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-24
! summary: Copy another space-time scalar field, obj = VALUE
!
! Copies the values of `VALUE` into `obj`.
! `VALUE` can use any engine, native or LIS.
! This is [[obj_Set14]] with `scale = 1`.
! It uses `addContribution = .FALSE.`.
!
! @warning
! Use `CALL obj%Set(VALUE=...)`. Do not write `obj = VALUE`. That is the
! intrinsic assignment. It copies the FEDOF pointers and `lis_ptr`.
! It does not copy the values.
! @endwarning
!
! In debug mode, the routine raises an error if `obj` is not initiated.
!
! Changes:
!   - 2026-11-15: `VALUE` of any engine; before, a LIS `VALUE` was
!     copied from its stale `realVec`; used for `ASSIGNMENT(=)` (#624)
!   - 2026-11-18: no longer bound to `ASSIGNMENT(=)`, because `VALUE`
!     is `INTENT(INOUT)`. The Get methods take `obj` as `INTENT(INOUT)`.
!     Use `CALL obj%Set(VALUE=...)`. Now `obj = VALUE` is the intrinsic
!     assignment. It is a shallow copy of the FEDOF pointers and
!     `lis_ptr`. Do not use it.
!
! Examples
!
! - [test 4](|classes|STScalarField/examples/Set_test_4.F90)
!   copy of another field
!
! See also: [[obj_Set14]]

INTERFACE
  MODULE SUBROUTINE obj_Set13(obj, VALUE)
    CLASS(STScalarField_), INTENT(INOUT) :: obj
    !! space-time scalar field, obj = VALUE
    CLASS(STScalarField_), INTENT(INOUT) :: VALUE
    !! space-time scalar field to copy
  END SUBROUTINE obj_Set13
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-15
! summary: obj = [obj +] scale * VALUE, another space-time scalar field
!
! Sets `obj` to `scale * VALUE`, entry by entry.
!
! If `addContribution` is true, it adds `scale * VALUE` to the current
! entries of `obj` instead.
!
! `obj` and `VALUE` can use different engines. For example, a native
! field and a `STScalarFieldLis_` can be copied into each other.
!
! In debug mode, the routine raises an error in two cases.
! Either `obj` or `VALUE` is not initiated.
! Their sizes differ.
!
! Examples
!
! - [test 4](|classes|STScalarField/examples/Set_test_4.F90)
!   `v = v + 2 * u`
!
! See also: [[obj_Set13]], [[obj_Set6]]

INTERFACE
  MODULE SUBROUTINE obj_Set14(obj, VALUE, scale, addContribution)
    CLASS(STScalarField_), INTENT(INOUT) :: obj
    !! space-time scalar field
    CLASS(STScalarField_), INTENT(INOUT) :: VALUE
    !! space-time scalar field of the same size, any engine;
    !! must not be the same object as `obj`
    REAL(DFP), INTENT(IN) :: scale
    !! scale
    LOGICAL(LGT), INTENT(IN) :: addContribution
    !! add (true) or set (false)
  END SUBROUTINE obj_Set14
END INTERFACE

!----------------------------------------------------------------------------
!                                              SetFromScalarField@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-29
! summary: Set one time component from a scalar field
!
! Sets time component `timeCompo` of `obj` from the scalar field `VALUE`.
! Other time components stay unchanged.
!
! By default, each entry becomes `scale * VALUE`.
! If `addContribution` is true, it adds `scale * VALUE` to the current
! entry instead.
!
! `VALUE` must use the same space FEDOF as `obj`.
!
! In debug mode, the routine raises an error in three cases.
! Either `obj` or `VALUE` is not initiated.
! The field `obj` is a constant field.
! `timeCompo` is outside `[1, obj%timeCompo]`.
!
! Examples
!
! - [test 4](|classes|STScalarField/examples/Set_test_4.F90)
!   time component 2 from a scalar field
!
! See also: [[obj_SetToScalarField]]

INTERFACE
  MODULE SUBROUTINE obj_SetFromScalarField( &
    obj, timeCompo, VALUE, scale, addContribution)
    CLASS(STScalarField_), INTENT(INOUT) :: obj
    !! space-time scalar field
    INTEGER(I4B), INTENT(IN) :: timeCompo
    !! time component of obj to be set
    CLASS(ScalarField_), INTENT(INOUT) :: VALUE
    !! scalar field with the same space FEDOF as obj
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! add (true) or set (false, default)
  END SUBROUTINE obj_SetFromScalarField
END INTERFACE

!----------------------------------------------------------------------------
!                                                SetToScalarField@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-29
! summary: Set a scalar field from one time component
!
! Sets the scalar field `VALUE` from time component `timeCompo` of `obj`.
!
! By default, each entry of `VALUE` becomes `scale` times the matching
! entry of the time component.
! If `addContribution` is true, it adds that product to the current
! entry of `VALUE` instead.
!
! `VALUE` must use the same space FEDOF as `obj`.
!
! In debug mode, the routine raises an error in three cases.
! Either `obj` or `VALUE` is not initiated.
! `timeCompo` is outside `[1, obj%timeCompo]`.
! The size of `VALUE` differs from the size of one time component.
!
! Changes:
!   - 2026-11-17: debug checks of the `timeCompo` range and of
!     `VALUE%SIZE()`. Before, an out-of-range `timeCompo` or a smaller
!     `VALUE` read or wrote out of bounds without an error.
!
! Examples
!
! - [test 4](|classes|STScalarField/examples/Set_test_4.F90)
!   scalar field from time component 1
!
! See also: [[obj_SetFromScalarField]]

INTERFACE
  MODULE SUBROUTINE obj_SetToScalarField( &
    obj, timeCompo, VALUE, scale, addContribution)
    CLASS(STScalarField_), INTENT(INOUT) :: obj
    !! space-time scalar field
    INTEGER(I4B), INTENT(IN) :: timeCompo
    !! time component of obj to be copied
    CLASS(ScalarField_), INTENT(INOUT) :: VALUE
    !! scalar field to be set
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! add (true) or set (false, default)
  END SUBROUTINE obj_SetToScalarField
END INTERFACE

!----------------------------------------------------------------------------
!                                                   SetByFunction@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-18
! summary: Set by a user function
!
! Sets the field from the user function `func(x, y, z, t)`.
! The routine loops over the active elements. In each element, it
! computes the space DOFs of `func` for the space FEDOF of the field. For
! a Lagrange space of any order, these DOFs are the values of `func` at
! the interpolation points.
!
! The meaning of `times` depends on the time basis:
!
! - Lagrange, or a field without a `timefedof`: time component `a` is the
!   value at `t = times(a)`. `SIZE(times)` must equal `obj%timeCompo`.
! - Hierarchical: `times = [t1, t2]` holds the ends of the time element.
!   Time components 1 and 2 are the values at `t1` and `t2`. The others are
!   the L2 projection in time of `func` minus its linear interpolation
!   between `t1` and `t2`.
!
! If `times` is absent, the field is `func` at `t = 0`, constant in time.
! For Lagrange, all time components get the same value. For hierarchical,
! time components 1 and 2 get this value and the others are 0.
!
! @note
! Debug mode checks the size of `times` and that its values are distinct.
! It raises an error for any other time basis.
! @endnote
!
! Changes:
!
! - 2026-12-23: support of the hierarchical time basis. Before, the routine
!   set every time component to a value of `func`, for any time basis.
! - 2026-12-20: The routine sets all space DOFs, for any order. Before, it
!   set only the DOFs at the mesh nodes. It skips inactive elements.
!
! Examples
!
! - [test 1](|classes|STScalarField/examples/SetByFunction_test_1.F90)
!   with and without `times`
! - [test 2](|classes|STScalarField/examples/SetByFunction_test_2.F90)
!   order 2 in space
! - [test 3](|classes|STScalarField/examples/SetByFunction_test_3.F90)
!   hierarchical time basis
! - [test 5](|classes|STScalarField/examples/ApplyBodySource_test_5.F90)
!   with an inactive element
!
! See also: [[obj_Set1]]

INTERFACE
  MODULE SUBROUTINE obj_SetByFunction( &
    obj, func, times, ivar, idof, spaceCompo, timeCompo)
    CLASS(STScalarField_), INTENT(INOUT) :: obj
    !! space-time scalar field
    CLASS(UserFunction_), INTENT(INOUT) :: func
    !! User function, scalar with 4 arguments (x, y, z, t)
    REAL(DFP), OPTIONAL, INTENT(IN) :: times(:)
    !! Lagrange: time of each time component, size `obj%timeCompo`;
    !! hierarchical: start and end of the time element
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: ivar
    !! ivar (not used)
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: idof
    !! idof (not used)
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: spaceCompo
    !! space component, not used
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: timeCompo
    !! time component, not used
  END SUBROUTINE obj_SetByFunction
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Get all time components of one node, or one time component
!
! Returns the values of one node, or of one time component, in `VALUE`.
! Pass one of `globalNode` and `timeCompo`, never both.
!
! 1. With `globalNode`, `VALUE(1:timeCompo)` holds the values of all
!    time components at that node. Then `tsize = obj%timeCompo`.
! 2. With `timeCompo`, `VALUE(1:tNodes)` holds the values of all space
!    DOFs of that time component. Then `tsize = tNodes`.
!
! `globalNode` is a local node number. If `islocal` is present, it must
! be true.
!
! In debug mode, the routine raises an error if both or neither of
! `globalNode` and `timeCompo` are present. It also raises an error if
! `VALUE` is too small or if `islocal` is false.
!
! Changes:
!   - 2026-11-15: optional argument islocal (#624)
!
! Examples
!
! - [test 1](|classes|STScalarField/examples/Get_test_1.F90)
!   one node, and one time component
!
! See also: [[obj_Get4]], [[obj_Get5]]

INTERFACE
  MODULE SUBROUTINE obj_Get1(obj, VALUE, tsize, globalNode, timeCompo, &
                             islocal)
    CLASS(STScalarField_), INTENT(INOUT) :: obj
    !! space-time scalar field
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! values returned
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `VALUE`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: globalNode
    !! local node number; returns all time components at this node,
    !! and `tsize = obj%timeCompo`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: timeCompo
    !! time component; returns all space DOFs of this component,
    !! and `tsize` is the number of space DOFs
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: islocal
    !! `globalNode` is a local node number; must be true if present
  END SUBROUTINE obj_Get1
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Get all values in a rank-2 array
!
! Returns the values of all time components at all space DOFs in the
! matrix `VALUE`. The argument `storageFMT` selects the layout.
!
! 1. With `TypeFieldOpt%storageFormatNodes`, `VALUE(a, i)` is time
!    component `a` at space DOF `i`. Then `nrow = obj%timeCompo` and
!    `ncol = tNodes`.
! 2. With `TypeFieldOpt%storageFormatDOF`, `VALUE(i, a)` is the same
!    value. Then `nrow = tNodes` and `ncol = obj%timeCompo`.
!
! In debug mode, the routine raises an error if `obj` is not initiated
! or if `VALUE` is smaller than `nrow` by `ncol`.
!
! Examples
!
! - [test 1](|classes|STScalarField/examples/Get_test_1.F90)
!   both layouts
!
! See also: [[obj_Set4]], [[obj_Get3]]

INTERFACE
  MODULE SUBROUTINE obj_Get2(obj, VALUE, nrow, ncol, storageFMT)
    CLASS(STScalarField_), INTENT(INOUT) :: obj
    !! space-time scalar field
    REAL(DFP), INTENT(INOUT) :: VALUE(:, :)
    !! values, SIZE(VALUE, 1) >= nrow, SIZE(VALUE, 2) >= ncol
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written in `VALUE`
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written in `VALUE`
    INTEGER(I4B), INTENT(IN) :: storageFMT
    !! `TypeFieldOpt%storageFormatNodes`: `nrow = obj%timeCompo`,
    !! `ncol` is the number of space DOFs.
    !! `TypeFieldOpt%storageFormatDOF`: `nrow` is the number of space
    !! DOFs, `ncol = obj%timeCompo`.
  END SUBROUTINE obj_Get2
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Get the values of the selected nodes in a rank-2 array
!
! Returns the values of all time components at the nodes `globalNode`
! in the matrix `VALUE`. The argument `storageFMT` selects the layout.
!
! 1. With `TypeFieldOpt%storageFormatNodes`, `VALUE(a, j)` is time
!    component `a` at `globalNode(j)`. Then `nrow = obj%timeCompo` and
!    `ncol = SIZE(globalNode)`.
! 2. With `TypeFieldOpt%storageFormatDOF`, `VALUE(j, a)` is the same
!    value. Then `nrow = SIZE(globalNode)` and `ncol = obj%timeCompo`.
!
! @note
! `islocal` must be true. In debug mode, any other value raises an error.
! @endnote
!
! In debug mode, the routine also raises an error if `obj` is not
! initiated or if `VALUE` is smaller than `nrow` by `ncol`.
!
! Examples
!
! - [test 1](|classes|STScalarField/examples/Get_test_1.F90)
!   selected nodes, both layouts
!
! See also: [[obj_Set8]], [[obj_Get2]]

INTERFACE
  MODULE SUBROUTINE obj_Get3( &
    obj, VALUE, nrow, ncol, globalNode, islocal, storageFMT)
    CLASS(STScalarField_), INTENT(INOUT) :: obj
    !! space-time scalar field
    REAL(DFP), INTENT(INOUT) :: VALUE(:, :)
    !! values, SIZE(VALUE, 1) >= nrow, SIZE(VALUE, 2) >= ncol
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written in `VALUE`
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written in `VALUE`
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! local node numbers
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true; `globalNode` holds local node numbers
    INTEGER(I4B), INTENT(IN) :: storageFMT
    !! `TypeFieldOpt%storageFormatNodes`: `nrow = obj%timeCompo`,
    !! `ncol = SIZE(globalNode)`.
    !! `TypeFieldOpt%storageFormatDOF`: `nrow = SIZE(globalNode)`,
    !! `ncol = obj%timeCompo`.
  END SUBROUTINE obj_Get3
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Get one time component of the selected nodes
!
! Returns one time component at the selected nodes.
!
! `VALUE(j)` is the value of time component `timeCompo` at
! `globalNode(j)`. The output `tsize` equals `SIZE(globalNode)`.
!
! @note
! `islocal` must be true. In debug mode, any other value raises an
! error.
! @endnote
!
! Examples
!
! - [test 1](|classes|STScalarField/examples/Get_test_1.F90)
!   nodes 3 and 6, time component 2
!
! See also: [[obj_Set9]]

INTERFACE
  MODULE SUBROUTINE obj_Get4( &
    obj, VALUE, globalNode, tsize, islocal, timeCompo)
    CLASS(STScalarField_), INTENT(INOUT) :: obj
    !! space-time scalar field
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! returned values, `SIZE(VALUE) >= SIZE(globalNode)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `VALUE`
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! local node numbers
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true; `globalNode` holds local node numbers
    INTEGER(I4B), INTENT(IN) :: timeCompo
    !! time component, `1 <= timeCompo <= obj%timeCompo`
  END SUBROUTINE obj_Get4
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Get one time component at one node
!
! Returns the value of time component `timeCompo` at the node
! `globalNode`.
!
! @note
! `islocal` must be true. In debug mode, any other value raises an
! error.
! @endnote
!
! Examples
!
! - [test 1](|classes|STScalarField/examples/Get_test_1.F90)
!   node 6, time component 1
!
! See also: [[obj_Set10]]

INTERFACE
  MODULE SUBROUTINE obj_Get5(obj, VALUE, globalNode, islocal, timeCompo)
    CLASS(STScalarField_), INTENT(INOUT) :: obj
    !! space-time scalar field
    REAL(DFP), INTENT(INOUT) :: VALUE
    !! returned value
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! local node number
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true; `globalNode` is a local node number
    INTEGER(I4B), INTENT(IN) :: timeCompo
    !! time component, `1 <= timeCompo <= obj%timeCompo`
  END SUBROUTINE obj_Get5
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Get the values of the selected nodes in an FEVariable
!
! Returns the values at the selected nodes as an `FEVariable_`.
!
! `VALUE` is a nodal, scalar, space-time `FEVariable_`. Its entry
! `(j, a)` is the value of time component `a` at `globalNode(j)`. Its
! shape is `[SIZE(globalNode), obj%timeCompo]`.
!
! This layout has space first. It matches the space-time routines of
! the base library, such as `STForceVector_`.
!
! @note
! `islocal` must be true. In debug mode, any other value raises an
! error.
! @endnote
!
! Examples
!
! - [test 2](|classes|STScalarField/examples/Get_test_2.F90)
!
! See also: [[obj_Set11]], [[obj_GetFeVariable]]

INTERFACE
  MODULE SUBROUTINE obj_Get6(obj, VALUE, globalNode, islocal)
    CLASS(STScalarField_), INTENT(INOUT) :: obj
    !! space-time scalar field
    TYPE(FEVariable_), INTENT(INOUT) :: VALUE
    !! returned space-time nodal values
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! local node numbers
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true; `globalNode` holds local node numbers
  END SUBROUTINE obj_Get6
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetFEVariable@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-28
! summary: Get the values of the selected nodes in an FEVariable
!
! Returns the values at the selected nodes as an `FEVariable_`.
!
! This does the same as `Get` with an `FEVariable_` argument, see
! [[obj_Get6]]. The argument `ivar` is not used.
!
! Examples
!
! - [test 2](|classes|STScalarField/examples/Get_test_2.F90)
!
! See also: [[obj_Get6]]

INTERFACE
  MODULE SUBROUTINE obj_GetFeVariable(obj, globalNode, islocal, VALUE, ivar)
    CLASS(STScalarField_), INTENT(INOUT) :: obj
    !! space-time scalar field
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! local node numbers
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true; `globalNode` holds local node numbers
    TYPE(FEVariable_), INTENT(INOUT) :: VALUE
    !! returned space-time nodal values
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: ivar
    !! not used
  END SUBROUTINE obj_GetFeVariable
END INTERFACE

!----------------------------------------------------------------------------
!                                               ApplyDirichletBC@DBCMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-01-22
! summary: Apply one Dirichlet boundary condition
!
! Sets the field values on the boundary nodes of one Dirichlet boundary
! condition.
!
! The routine takes the boundary nodes from `dbc`. It also takes the
! values of `dbc` at the time nodes `times`. For each time component,
! it then sets the field at those nodes to the values.
!
! The field values at all other nodes stay as they are.
!
! Examples
!
! - [test 1](|classes|STScalarField/examples/ApplyDirichletBC_test_1.F90)
!   one `DirichletBC_`, a vector of them, and the internal list
!
! See also: [[obj_ApplyDirichletBC2]], [[obj_ApplyDirichletBC3]]

INTERFACE
  MODULE SUBROUTINE obj_ApplyDirichletBC1(obj, dbc, times)
    CLASS(STScalarField_), INTENT(INOUT) :: obj
    !! space-time scalar field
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
! summary: Apply a vector of Dirichlet boundary conditions
!
! Sets the field values on the boundary nodes of several Dirichlet
! boundary conditions.
!
! The routine applies the conditions in the order of `dbc`, as
! [[obj_ApplyDirichletBC1]] does for one condition. It skips null
! pointers. If two conditions share a node, the later one wins.
!
! Examples
!
! - [test 1](|classes|STScalarField/examples/ApplyDirichletBC_test_1.F90)
!   a vector of `DirichletBCPointer_`
!
! See also: [[obj_ApplyDirichletBC1]]

INTERFACE
  MODULE SUBROUTINE obj_ApplyDirichletBC2(obj, dbc, times)
    CLASS(STScalarField_), INTENT(INOUT) :: obj
    !! space-time scalar field
    TYPE(DirichletBCPointer_), INTENT(INOUT) :: dbc(:)
    !! Dirichlet boundary conditions, null pointers are skipped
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
! Sets the field values on the boundary nodes of the conditions that
! the field itself holds.
!
! The field holds its conditions in `obj%dbc`. For example, it reads
! them from the `dirichletBC` tables of a toml file. The routine
! applies them as [[obj_ApplyDirichletBC2]] does.
!
! Changes:
!   - 2026-12-20: It does nothing if the field has no Dirichlet boundary
!     condition.
!
! Examples
!
! - [test 1](|classes|STScalarField/examples/ApplyDirichletBC_test_1.F90)
!   the internal list
! - [test 2](|classes|STScalarField/examples/ApplyDirichletBC_test_2.F90)
!   a field without boundary conditions
!
! See also: [[obj_ApplyDirichletBC1]], [[obj_ApplyDirichletBC2]]

INTERFACE
  MODULE SUBROUTINE obj_ApplyDirichletBC3(obj, times)
    CLASS(STScalarField_), INTENT(INOUT) :: obj
    !! space-time scalar field
    REAL(DFP), INTENT(IN) :: times(:)
    !! times of the time nodes, `SIZE(times) = obj%timeCompo`
  END SUBROUTINE obj_ApplyDirichletBC3
END INTERFACE

!----------------------------------------------------------------------------
!                                         ApplyBodySource@BodySourceMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-19
! summary: Add the body source given by a user function
!
! Adds the weighted integral of a body source to the field. The body
! source is a user function of space and time.
!
! For each element, the routine integrates the product of three
! factors over the element and the time slab. The factors are the
! space test function `N_I`, the time test function `T_a` and the body
! source. It adds `scale` times this integral to the entry of node `I`
! and time component `a`.
!
! The routine adds to the current values. It does not reset them.
!
! Changes:
!   - 2026-12-20: It skips inactive elements.
!
! Formula:
!   $$ u_{Ia} = u_{Ia} + s \int_{t} \int_{\Omega} N_I T_a f(x, y, z, t)
!      \, d\Omega \, dt $$
!
! Examples
!
! - [test 1](|classes|STScalarField/examples/ApplyBodySource_test_1.F90)
!   body sources `1` and `t`
! - [test 5](|classes|STScalarField/examples/ApplyBodySource_test_5.F90)
!   with an inactive element
!
! See also: [[obj_ApplyBodySource2]], [[obj_ApplyBodySource3]]

INTERFACE
  MODULE SUBROUTINE obj_ApplyBodySource1(obj, bodySource, scale, times)
    CLASS(STScalarField_), INTENT(INOUT) :: obj
    !! space-time scalar field (right hand side)
    CLASS(UserFunction_), INTENT(INOUT) :: bodySource
    !! body source, a scalar user function with four arguments
    !! (x, y, z, time)
    REAL(DFP), INTENT(IN) :: scale
    !! factor applied to the body source before it is added
    REAL(DFP), INTENT(IN) :: times(:)
    !! times that define the time slab
  END SUBROUTINE obj_ApplyBodySource1
END INTERFACE

!----------------------------------------------------------------------------
!                                         ApplyBodySource@BodySourceMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-19
! summary: Add the body source given by a space-time scalar field
!
! Adds the weighted integral of a body source to the field. The body
! source is itself a space-time scalar field.
!
! The routine interpolates the body source `f` from its nodal values
! in space and time. For each element and each time component `a`, it
! adds `scale * integral of N_I T_a f` to the entry of node `I` and
! time component `a`. Here `N_I` and `T_a` are the test functions of
! `obj` in space and time. The time integral runs over the slab given
! by `times`, as in [[obj_ApplyBodySource1]].
!
! The routine handles two cases.
!
! 1. `obj` and `bodySource` share the same `fedof` and `timefedof`. It
!    then uses the nodal values of `bodySource` on each element
!    directly.
! 2. They have different `fedof` or `timefedof`, for example another
!    order. It then evaluates the shape functions of `bodySource` at
!    the quadrature points of `obj`.
!
! @note
! `obj` and `bodySource` must be defined on the same mesh. In debug
! mode, any other case raises an error.
! @endnote
!
! Changes:
!   - 2026-12-20: It skips inactive elements.
!
! Examples
!
! - [test 3](|classes|STScalarField/examples/ApplyBodySource_test_3.F90)
!   same `fedof` and `timefedof`
! - [test 4](|classes|STScalarField/examples/ApplyBodySource_test_4.F90)
!   different `timefedof`
!
! See also: [[obj_ApplyBodySource1]], [[obj_ApplyBodySource3]]

INTERFACE
  MODULE SUBROUTINE obj_ApplyBodySource2(obj, bodySource, scale, times)
    CLASS(STScalarField_), INTENT(INOUT) :: obj
    !! space-time scalar field (right hand side)
    CLASS(STScalarField_), INTENT(INOUT) :: bodySource
    !! body source, a space-time scalar field on the same mesh as `obj`
    REAL(DFP), INTENT(IN) :: scale
    !! factor applied to the body source before it is added
    REAL(DFP), INTENT(IN) :: times(:)
    !! times that define the time slab
  END SUBROUTINE obj_ApplyBodySource2
END INTERFACE

!----------------------------------------------------------------------------
!                                         ApplyBodySource@BodySourceMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-19
! summary: Add the body source at one time given by a user function
!
! Adds a space load, evaluated at the single time `times`, to one time
! component of the field.
!
! For each element, the routine computes the space force vector
! `F_I = scale * integral of N_I f(x, y, z, times)` over the element.
! Here `N_I` is the shape function of node `I`.
! It adds `F_I` to the entry of node `I` and time component `timeCompo`.
!
! The other time components do not change.
! The load is not integrated in time.
! Use [[obj_ApplyBodySource1]] to integrate over a time slab.
!
! In debug mode, the routine raises an error if `timeCompo` is outside
! `1` to `obj%timeCompo`.
!
! Examples
!
! - [test 2](|classes|STScalarField/examples/ApplyBodySource_test_2.F90)
!   adds `1 + t` to one time component
!
! See also: [[obj_ApplyBodySource1]]

INTERFACE
  MODULE SUBROUTINE obj_ApplyBodySource3( &
    obj, bodySource, scale, times, timeCompo)
    CLASS(STScalarField_), INTENT(INOUT) :: obj
    !! space-time scalar field (right hand side)
    CLASS(UserFunction_), INTENT(INOUT) :: bodySource
    !! body source, a scalar user function with four arguments
    !! (x, y, z, time)
    REAL(DFP), INTENT(IN) :: scale
    !! factor applied to the body source before it is added
    REAL(DFP), INTENT(IN) :: times
    !! time passed as the fourth argument of `bodySource`
    INTEGER(I4B), INTENT(IN) :: timeCompo
    !! time component that receives the force vector,
    !! `1 <= timeCompo <= obj%timeCompo`
  END SUBROUTINE obj_ApplyBodySource3
END INTERFACE

!----------------------------------------------------------------------------
!                                     ApplySurfaceNeumannBC@SurfaceNBCMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-09-06
! summary: Add the load of the surface Neumann boundary conditions
!
! Adds the load of every Neumann boundary condition of the field to
! the field values. The load is the integral of the test functions
! times the boundary data over the facets of the boundary condition
! and over the time slab.
!
! The method does these steps for each Neumann boundary condition.
!
! 1. It sets `nbcField` to zero.
! 2. It applies only this boundary condition to `nbcField`.
!    This extends the boundary data to the whole domain.
! 3. It integrates `nbcField` over the facets of this boundary
!    condition.
! 4. It adds `scale` times the integral to `obj`.
!
! Each facet therefore sees only the data of its own boundary
! condition. This holds also at nodes shared by two boundaries. The
! loads of several boundary conditions add up.
!
! The method does nothing if the field has no Neumann boundary
! condition.
!
! In a broken space, the load of a facet goes to all DOFs of its cell.
! For order 0 the facet has no DOF, so the load is zero.
!
! @note
! `nbcField` is a work field. It must have the same structure as `obj`.
! Its values are overwritten.
! @endnote
!
! Changes:
!   - 2026-11-02: integrate each Neumann boundary condition with its own
!     data only (before, the data of all conditions was used)
!   - 2026-12-11: support broken spaces
!
! Examples
!
! - [test 1](|classes|STScalarField/examples/ApplySurfaceNeumannBC_test_1.F90)
! - [test 2](|classes|STScalarField/examples/ApplySurfaceNeumannBC_test_2.F90)
!
! See also: [[obj_ApplyPointNeumannBC]]

INTERFACE
  MODULE SUBROUTINE obj_ApplySurfaceNeumannBC(obj, nbcField, scale, times)
    CLASS(STScalarField_), INTENT(INOUT) :: obj
    !! space-time scalar field that receives the load
    CLASS(STScalarField_), INTENT(INOUT) :: nbcField
    !! work field that holds the extension of the boundary data to the
    !! whole domain
    REAL(DFP), INTENT(IN) :: scale
    !! factor that multiplies the load before it is added
    REAL(DFP), INTENT(IN) :: times(:)
    !! start and end time of the time slab
  END SUBROUTINE obj_ApplySurfaceNeumannBC
END INTERFACE

!----------------------------------------------------------------------------
!                                         ApplyPointNeumannBC@PointNBCMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-09-06
! summary: Add the load of the point Neumann boundary conditions
!
! Adds the load of every point Neumann boundary condition of the field
! to the field values. The boundary conditions are the ones stored in
! `obj%nbc_point`.
!
! The load on time component `a` of a node is the time integral of
! `T_a(t) f(t)` over the time slab. Here `T_a` is the time shape
! function `a`, and `f(t)` is the boundary data of the node.
! The method does these steps for each boundary condition.
!
! 1. It reads the node numbers and the data `f_b` at the time nodes.
! 2. It multiplies the data by the mass matrix of the time element.
! 3. It adds `scale` times the result to the entries of those nodes.
!
! The method does nothing if the field has no point Neumann boundary
! condition.
!
! Formula:
!   $$ u_{Ia} = u_{Ia} + s \sum_b \int_t T_a T_b \, dt \, f_{Ib} $$
!
! Examples
!
! - [test 1](|classes|STScalarField/examples/ApplyPointNeumannBC_test_1.F90)
! - [test 2](|classes|STScalarField/examples/ApplyDirichletBC_test_2.F90)
!   a field without boundary conditions
!
! See also: [[obj_ApplySurfaceNeumannBC]]

INTERFACE
  MODULE SUBROUTINE obj_ApplyPointNeumannBC(obj, scale, times)
    CLASS(STScalarField_), INTENT(INOUT) :: obj
    !! space-time scalar field that receives the load
    REAL(DFP), INTENT(IN) :: scale
    !! factor `s` that multiplies the load before it is added
    REAL(DFP), INTENT(IN) :: times(:)
    !! start and end time of the time slab
  END SUBROUTINE obj_ApplyPointNeumannBC
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE STScalarField_Class

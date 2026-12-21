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
! summary: Block node field data type is defined
!
! Changes:
! - 2026-11-16: Documentation and examples of all public methods

MODULE BlockNodeField_Class
USE AbstractDomain_Class, ONLY: AbstractDomain_
USE AbstractDomain_Class, ONLY: AbstractDomainPointer_
USE AbstractField_Class, ONLY: AbstractField_
USE AbstractNodeField_Class, ONLY: AbstractNodeField_
USE BaseType, ONLY: FEVariable_
USE DirichletBC_Class, ONLY: DirichletBC_
USE DirichletBC_Class, ONLY: DirichletBCPointer_
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDOF_Class, ONLY: FEDOFPointer_
USE FieldOpt_Class, ONLY: TypeFieldOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DOF_FMT
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: NodesToDOF
USE HDF5File_Class, ONLY: HDF5File_
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
USE TimeFEDOF_Class, ONLY: TimeFEDOFPointer_
USE tomlf, ONLY: toml_table
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE
PRIVATE

INTEGER(I4B), PARAMETER :: MYCONVERSION = TypeFieldOpt%conversionNodesToDOF

PUBLIC :: BlockNodeFieldPointer_
PUBLIC :: BlockNodeField_
PUBLIC :: BlockNodeFieldDeallocate

!----------------------------------------------------------------------------
!                                                           BlockNodeField_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-06
! summary: Node field with several physical variables (multiphysics)
!
! A block node field holds several physical variables in one vector,
! for example velocity and pressure.
!
! Physical variable `ivar` has `spaceCompo(ivar)` space components and
! `timeCompo(ivar)` time components. It has
! `tdof(ivar) = spaceCompo(ivar) * timeCompo(ivar)` degrees of freedom
! (DOFs) at each of its `tNodes(ivar)` nodes. The local DOF of space
! component `s` and time component `t` is `s + (t - 1) * spaceCompo(ivar)`.
!
! Each physical variable has its own FEDOF, geometry FEDOF and,
! optionally, TimeFEDOF. The field keeps them in `obj%fedofs(ivar)`,
! `obj%geofedofs(ivar)` and `obj%timefedofs(ivar)`. The single pointers
! `obj%fedof`, `obj%geofedof` and `obj%timefedof` are not used and stay
! `NULL()`.
!
! Initiate the field with `Initiate` from arguments. You pass
! `storageFMT = DOF_FMT` in most cases. Or copy another block field with
! `Initiate(obj2)`. Free it with `DEALLOCATE`.
!
! In DOF format the field stores the values DOF by DOF.
! First come all nodes of DOF 1 of variable 1.
! Then come all nodes of DOF 2 of variable 1, and so on.
! The DOFs of variable 2 follow those of variable 1.
!
! `Set` sets the values. It can set all values, the values of one
! variable or DOF, or the values of one space-time component. It can also
! copy another block field. The Dirichlet boundary condition methods
! change values too. `Get` reads them.
!
! In all `Set` and `Get` methods, `globalNode` is a local node number and
! `islocal` must be true.
!
! `Import` and `Export` are not implemented yet. They raise an error in
! debug mode.
!
! Changes:
!   - 2026-11-16: Added Initiate (`obj_Initiate1`, `obj_Initiate2`);
!     removed the unused component `idofs`.
!   - 2026-12-20: Added `ImportFromToml`.
!
! Examples
!
! - [test 1](|classes|BlockNodeField/examples/Initiate_test_1.F90)
!   initiate from arguments, copy and deallocate
! - [test 1](|classes|BlockNodeField/examples/Set_test_1.F90)
!   set all values
!
! See also: [[obj_Initiate2]], [[obj_Initiate1]]

TYPE, EXTENDS(AbstractNodeField_) :: BlockNodeField_
CONTAINS
  ! @ConstructorMethods
  FINAL :: obj_Final
  !! Finalizer
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate1 => obj_Initiate1
  !! Initiate from another node field (copy)
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate2 => obj_Initiate2
  !! Initiate from arguments
  GENERIC, PUBLIC :: Initiate => Initiate2
  !! Generic method to initiate; `Initiate1` comes from `AbstractField_`

  ! @IOMethods
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  !! Initiate from a toml table, one FEDOF for all variables
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml3 => obj_ImportFromToml3
  !! Initiate from a toml table, one FEDOF for each variable
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml5 => obj_ImportFromToml5
  !! Initiate from a toml table, one FEDOF and domain for each variable
  PROCEDURE, PUBLIC, PASS(obj) :: IMPORT => obj_Import
  !! Import from `HDF5File_` (under development)
  PROCEDURE, PUBLIC, PASS(obj) :: Export => obj_Export
  !! Export to `HDF5File_` (under development)

  ! @SetMethods
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set1 => obj_Set1
  !! Set all values to a scalar value
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set2 => obj_Set2
  !! Set all values of obj by using a rank-1 vector
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set3 => obj_Set3
  !! Set a single entry, filter: ivar, idof
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set4 => obj_Set4
  !! Set all DOFs of ivar at nodes to a scalar, filter: ivar
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set5 => obj_Set5
  !! Set all DOFs of ivar at nodes from a vector, filter: ivar
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set6 => obj_Set6
  !! Set entries at nodes to a scalar, filter: ivar, idof
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set7 => obj_Set7
  !! Set entries at nodes from a vector, filter: ivar, idof
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set8 => obj_Set8
  !! Set entries at nodes from a vector
  !! filter: `ivar`, `spaceCompo`, `timeCompo`
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set9 => obj_Set9
  !! Set entries at nodes to a scalar
  !! filter: `ivar`, `spaceCompo`, `timeCompo`
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set10 => obj_Set10
  !! Set entries at nodes from a vector
  !! filter: `ivar`, `spaceCompo`, `timeCompo(:)`
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set11 => obj_Set11
  !! Set entries at nodes to a scalar
  !! filter: `ivar`, `spaceCompo`, `timeCompo(:)`
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set12 => obj_Set12
  !! Set entries at nodes from a vector
  !! filter: `ivar`, `spaceCompo(:)`, `timeCompo`
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set13 => obj_Set13
  !! Set entries at nodes to a scalar
  !! filter: `ivar`, `spaceCompo(:)`, `timeCompo`
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set14 => obj_Set14
  !! Set a single entry, filter: `ivar`, `spaceCompo`, `timeCompo`
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set15 => obj_Set15
  !! Set entries of one node to a scalar
  !! filter: `ivar`, `spaceCompo`, `timeCompo(:)`
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set16 => obj_Set16
  !! Set entries of one node to a scalar
  !! filter: `ivar`, `spaceCompo(:)`, `timeCompo`
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set17 => obj_Set17
  !! Set (copy or add) from another block node field
  GENERIC, PUBLIC :: Set => Set1, Set2, Set3, Set4, &
    Set5, Set6, Set7, Set8, Set9, Set10, Set11, &
    Set12, Set13, Set14, Set15, Set16, Set17
  !! Generic method to set values
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: ASSIGN => obj_Assign
  !! Set all values to a scalar value
  GENERIC, PUBLIC :: ASSIGNMENT(=) => ASSIGN
  !! Assignment, obj = scalar

  ! @GetMethods
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Get1 => obj_Get1
  !! Get a single entry, filter: ivar, idof
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Get2 => obj_Get2
  !! Get all the values in a rank-1 vector
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Get3 => obj_Get3
  !! Get entries at nodes, filter: ivar, idof
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Get4 => obj_Get4
  !! Get entries at nodes in FEVariable, filter: ivar, idof
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Get5 => obj_Get5
  !! Get all DOFs of ivar at nodes in FEVariable, filter: ivar
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Get6 => obj_Get6
  !! Get entries at nodes in a rank-1 vector
  !! filter: `ivar`, `spaceCompo`, `timeCompo`
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Get7 => obj_Get7
  !! Get entries at nodes in FEVariable
  !! filter: `ivar`, `spaceCompo`, `timeCompo`
  GENERIC, PUBLIC :: Get => Get1, Get2, Get3, Get4, &
    Get5, Get6, Get7
  !! Generic method to get values
  PROCEDURE, PUBLIC, PASS(obj) :: GetFEVariable => obj_GetFEVariable
  !! Get all DOFs of ivar at nodes in FEVariable (default ivar = 1)

  ! @DirichletBCMethods
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: ApplyDirichletBC1 => &
    obj_ApplyDirichletBC1
  !! Apply one Dirichlet BC to ivar
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: ApplyDirichletBC2 => &
    obj_ApplyDirichletBC2
  !! Apply a vector of Dirichlet BCs to ivar
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: ApplyDirichletBC3 => &
    obj_ApplyDirichletBC3
  !! Apply one space-time Dirichlet BC to ivar
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: ApplyDirichletBC4 => &
    obj_ApplyDirichletBC4
  !! Apply a vector of space-time Dirichlet BCs to ivar
  GENERIC, PUBLIC :: ApplyDirichletBC => ApplyDirichletBC1, &
    ApplyDirichletBC2, ApplyDirichletBC3, ApplyDirichletBC4
  !! Generic method to apply Dirichlet BCs
END TYPE BlockNodeField_

!----------------------------------------------------------------------------
!                                                    BlockNodeFieldPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-06
! summary: Pointer to a block node field
!
! This type wraps a pointer so that you can build arrays of pointers to
! block node fields. [[BlockNodeFieldDeallocate]] frees such an array.

TYPE :: BlockNodeFieldPointer_
  CLASS(BlockNodeField_), POINTER :: ptr => NULL()
  !! pointer to a block node field
END TYPE BlockNodeFieldPointer_

!----------------------------------------------------------------------------
!                                                    Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-06
! summary: Finalizer, deallocates the field
!
! The compiler calls this routine when a `BlockNodeField_` variable goes
! out of scope. It calls `DEALLOCATE` on `obj`.
!
! See also: [[AbstractNodeField_Class:obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(BlockNodeField_), INTENT(INOUT) :: obj
    !! block node field
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-16
! summary: Initiate a block node field by copying another node field
!
! This routine makes `obj` a copy of the node field `obj2`.
!
! 1. If `obj` is already initiated, it deallocates `obj` first.
! 2. The parent routine [[AbstractNodeField_Class:obj_Initiate1]] copies
!    the data of `obj2`. This covers the general field data such as name
!    and engine, the DOF object and the values.
! 3. It also copies the pointers `fedofs`, `geofedofs` and `timefedofs`.
!    `obj` then points to the same FEDOF objects as `obj2`.
!
! `obj2` is not changed.
!
! Examples
!
! - [test 1](|classes|BlockNodeField/examples/Initiate_test_1.F90)
!
! See also: [[obj_Initiate2]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate1(obj, obj2, copyFull, copyStructure, &
                                  usePointer)
    CLASS(BlockNodeField_), INTENT(INOUT) :: obj
    !! block node field to initiate
    CLASS(AbstractField_), INTENT(INOUT) :: obj2
    !! field to copy, it must be a child of `AbstractNodeField_`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: copyFull
    !! passed on to the parent `Initiate`, which ignores it; no effect
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: copyStructure
    !! passed on to the parent `Initiate`, which ignores it; no effect
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: usePointer
    !! passed on to the parent `Initiate`, which ignores it; no effect
  END SUBROUTINE obj_Initiate1
END INTERFACE

!----------------------------------------------------------------------------
!                                                 Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-16
! summary: Initiate a block node field from arguments
!
! This routine initiates a block node field from its layout.
!
! 1. If `obj` is already initiated, it deallocates `obj` first.
! 2. The parent routine [[AbstractNodeField_Class:obj_Initiate3]] sets
!    the DOF data, the DOF object and the vector of `tSize` values.
! 3. It sets `local_n` and `global_n`.
! 4. It stores the FEDOF pointers in `obj%fedofs` and `obj%geofedofs`.
!    If `timefedof` is present, it also stores `obj%timefedofs`.
!
! The DOF arguments are all required. The arrays `spaceCompo`,
! `timeCompo`, `physicalVarNames` and `tNodes` must have size
! `tPhysicalVarNames`. The value of `tSize` must be the sum of
! `tNodes(i) * spaceCompo(i) * timeCompo(i)` over all variables.
!
! @note
! The field keeps the first character of each physical variable name.
! @endnote
!
! Changes:
!   - 2026-12-20: Removed the eight flag arguments, such as
!     `isSpaceCompo` and `isTNodesScalar`. The routine never read them.
!
! Examples
!
! - [test 1](|classes|BlockNodeField/examples/Initiate_test_1.F90)
!
! See also: [[obj_Initiate1]], [[AbstractNodeField_Class:obj_Initiate3]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate2( &
    obj, name, engine, storageFMT, spaceCompo, timeCompo, &
    tPhysicalVarNames, physicalVarNames, tNodes, tSize, fedof, geofedof, &
    fieldType, comm, local_n, global_n, timefedof)
    CLASS(BlockNodeField_), INTENT(INOUT) :: obj
    !! node field
    CHARACTER(*), INTENT(IN) :: name
    !! name of the field defined in [[AbstractField_]]
    CHARACTER(*), INTENT(IN) :: engine
    !! name of the engine, defined in [[AbstractField_]]
    INTEGER(I4B), INTENT(IN) :: storageFMT
    !! storage format, see [[FieldOpt_Class:TypeFieldOpt]]
    INTEGER(I4B), INTENT(IN) :: spaceCompo(:)
    !! space components, `SIZE(spaceCompo)` should equal
    !! `tPhysicalVarNames`
    INTEGER(I4B), INTENT(IN) :: timeCompo(:)
    !! time components
    INTEGER(I4B), INTENT(IN) :: tPhysicalVarNames
    !! total number of physical variables
    CHARACTER(*), INTENT(IN) :: physicalVarNames(:)
    !! names of the physical variables, `SIZE(physicalVarNames)` should
    !! equal `tPhysicalVarNames`
    INTEGER(I4B), INTENT(IN)  :: tNodes(:)
    !! total number of nodes in each physical variable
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
    !! communication group.
    !! Needed in a parallel environment, defined in [[AbstractField_]]
    INTEGER(I4B), INTENT(IN), OPTIONAL :: local_n
    !! local size of field on each processor.
    !! Needed in a parallel environment.
    !! Defined in [[AbstractField_]]
    INTEGER(I4B), INTENT(IN), OPTIONAL :: global_n
    !! global size of field on distributed on processors.
    !! Needed in a parallel environment.
    !! Defined in [[AbstractField_]]
    TYPE(TimeFEDOFPointer_), INTENT(IN), OPTIONAL :: timefedof(:)
    !! TimeFEDOF of each physical variable, size 1 or
    !! `tPhysicalVarNames`
  END SUBROUTINE obj_Initiate2
END INTERFACE

!----------------------------------------------------------------------------
!                                             Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-06
! summary: Deallocate a vector of block node field pointers
!
! This routine frees a vector of block node field pointers.
! It does nothing if `obj` is not allocated.
!
! 1. For each entry with an associated pointer, it calls `DEALLOCATE`
!    on the field and nullifies the pointer.
! 2. It deallocates the vector `obj`.
!
! The routine does not free the memory that the pointers point to.
!
! Examples
!
! - [test 1](|classes|BlockNodeField/examples/Deallocate_test_1.F90)

INTERFACE BlockNodeFieldDeallocate
  MODULE SUBROUTINE obj_Deallocate_ptr_vector(obj)
    TYPE(BlockNodeFieldPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! vector of pointers; deallocated on return
  END SUBROUTINE obj_Deallocate_ptr_vector
END INTERFACE BlockNodeFieldDeallocate

!----------------------------------------------------------------------------
!                                                   ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-15
! summary: Initiate a block node field from a toml table
!
! All physical variables share the FEDOF, the geometry FEDOF and the time
! FEDOF. The routine initiates an empty FEDOF from the tables `fedofName`,
! `geofedofName` and `timefedofName`.
!
! The other keys are `name`, `engine`, `fieldType`, `physicalVarNames`,
! `spaceCompo` and `timeCompo`, see
! [[AbstractNodeField_Class:obj_ReadOptsFromToml2]]. If `timefedof` is
! present, the number of time components is the number of DOFs of
! `timefedof`.
!
! @note
! The routine does not read boundary conditions.
! @endnote
!
! Changes:
!   - 2026-12-20: Implemented. It raised an error before.
!
! Examples
!
! - [test 1](|classes|BlockNodeField/examples/ImportFromToml_test_1.F90)
!
! See also: [[obj_ImportFromToml3]], [[obj_ImportFromToml5]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table, fedof, geofedof, &
                                        timefedof, dom)
    CLASS(BlockNodeField_), INTENT(INOUT) :: obj
    !! block node field
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table of the field
    CLASS(FEDOF_), TARGET, INTENT(INOUT) :: fedof, geofedof
    !! FEDOF of the field and of the geometry
    CLASS(TimeFEDOF_), TARGET, OPTIONAL, INTENT(INOUT) :: timefedof
    !! FEDOF in time
    CLASS(AbstractDomain_), OPTIONAL, TARGET, INTENT(IN) :: dom
    !! domain
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                    ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Initiate a block node field from a toml table
!
! Each physical variable has its own FEDOF. The routine does the
! following.
!
! 1. It reads the FEDOFs of each variable from the subtable with the name
!    of the variable, see [[AbstractNodeField_Class:obj_ReadFEDOFFromToml2]].
!    An initiated FEDOF stays unchanged.
! 2. It reads `name`, `engine`, `fieldType`, `physicalVarNames`,
!    `spaceCompo` and `timeCompo`, see
!    [[AbstractNodeField_Class:obj_ReadOptsFromToml2]].
! 3. It calls `Initiate`. If `timefedof` is present, the number of time
!    components is the number of DOFs of the time FEDOF.
!
! The caller must free the FEDOFs that the routine allocates.
!
! @note
! The routine does not read boundary conditions.
! @endnote
!
! Examples
!
! - [test 1](|classes|BlockNodeField/examples/ImportFromToml_test_1.F90)
!
! See also: [[obj_ImportFromToml1]], [[obj_Initiate2]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml3(obj, table, fedof, geofedof, &
                                        timefedof, dom)
    CLASS(BlockNodeField_), INTENT(INOUT) :: obj
    !! block node field
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table of the field
    TYPE(FEDOFPointer_), ALLOCATABLE, INTENT(INOUT) :: fedof(:), geofedof(:)
    !! FEDOF of each variable and of its geometry
    TYPE(TimeFEDOFPointer_), OPTIONAL, ALLOCATABLE, INTENT(INOUT) :: &
      timefedof(:)
    !! time FEDOF of each variable
    CLASS(AbstractDomain_), OPTIONAL, TARGET, INTENT(IN) :: dom
    !! domain shared by all variables
    !! The routine needs it when a FEDOF is not initiated.
  END SUBROUTINE obj_ImportFromToml3
END INTERFACE

!----------------------------------------------------------------------------
!                                                    ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Initiate a block node field from a toml table, one
! domain per variable
!
! Each physical variable has its own FEDOF. The routine does the
! following.
!
! 1. It reads the FEDOFs of each variable from the subtable with the name
!    of the variable, see [[AbstractNodeField_Class:obj_ReadFEDOFFromToml3]].
!    An initiated FEDOF stays unchanged.
! 2. It reads `name`, `engine`, `fieldType`, `physicalVarNames`,
!    `spaceCompo` and `timeCompo`, see
!    [[AbstractNodeField_Class:obj_ReadOptsFromToml2]].
! 3. It calls `Initiate`. If `timefedof` is present, the number of time
!    components is the number of DOFs of the time FEDOF.
!
! The caller must free the FEDOFs that the routine allocates.
!
! @note
! The routine does not read boundary conditions.
! @endnote
!
! Examples
!
! - [test 2](|classes|BlockNodeField/examples/ImportFromToml_test_2.F90)
!
! See also: [[obj_ImportFromToml1]], [[obj_Initiate2]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml5(obj, table, fedof, geofedof, &
                                        timefedof, dom)
    CLASS(BlockNodeField_), INTENT(INOUT) :: obj
    !! block node field
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table of the field
    TYPE(FEDOFPointer_), ALLOCATABLE, INTENT(INOUT) :: fedof(:), geofedof(:)
    !! FEDOF of each variable and of its geometry
    TYPE(AbstractDomainPointer_), INTENT(IN) :: dom(:)
    !! domain of each variable
    TYPE(TimeFEDOFPointer_), OPTIONAL, ALLOCATABLE, INTENT(INOUT) :: &
      timefedof(:)
    !! time FEDOF of each variable
  END SUBROUTINE obj_ImportFromToml5
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Import@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-16
! summary: Import the field from HDF5File_
!
! @warning
! This routine is under construction. In debug mode it always raises an
! error. Otherwise it does nothing.
! @endwarning

INTERFACE
  MODULE SUBROUTINE obj_Import(obj, hdf5, group, fedof, fedofs, timefedof, &
                               timefedofs, geofedof, geofedofs)
    CLASS(BlockNodeField_), INTENT(INOUT) :: obj
    !! block node field
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file
    CHARACTER(*), INTENT(IN) :: group
    !! group name in the file
    CLASS(FEDOF_), TARGET, OPTIONAL, INTENT(IN) :: fedof, geofedof
    !! FEDOF of the field and of the geometry (not used)
    TYPE(FEDOFPointer_), OPTIONAL, INTENT(IN) :: fedofs(:), geofedofs(:)
    !! FEDOF of each physical variable and of its geometry (not used)
    CLASS(TimeFEDOF_), TARGET, OPTIONAL, INTENT(IN) :: timefedof
    !! FEDOF in time (not used)
    TYPE(TimeFEDOFPointer_), OPTIONAL, INTENT(IN) :: timefedofs(:)
    !! FEDOF in time of each physical variable (not used)
  END SUBROUTINE obj_Import
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Export@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-24
! summary: Export data into HDF5File_
!
! @warning
! This routine is under development. In debug mode it always raises an
! error. Otherwise it does nothing.
! @endwarning

INTERFACE
  MODULE SUBROUTINE obj_Export(obj, hdf5, group)
    CLASS(BlockNodeField_), INTENT(INOUT) :: obj
    !! block node field
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file
    CHARACTER(*), INTENT(IN) :: group
    !! group name in the file
  END SUBROUTINE obj_Export
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-06
! summary: Set all values to a scalar
!
! Sets every value of the field to `VALUE`.
! This covers all components at all nodes.
!
! If `addContribution` is true, it adds `scale * VALUE` to the current
! values instead.
!
! Examples
!
! - [test 1](|classes|BlockNodeField/examples/Set_test_1.F90)
!
! See also: [[obj_Assign]], [[obj_Set2]], [[obj_Get2]]

INTERFACE
  MODULE SUBROUTINE obj_Set1(obj, VALUE, scale, addContribution)
    CLASS(BlockNodeField_), INTENT(INOUT) :: obj
    !! block node field
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar value
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, used only if `addContribution` is true; default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add `scale * VALUE`; otherwise set; default false
  END SUBROUTINE obj_Set1
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-06
! summary: Set all values from a vector
!
! Sets every value of the field from the vector `VALUE`.
! Entry `i` of `VALUE` becomes entry `i` of the field, in the storage
! order of the field. See [[BlockNodeField_]].
!
! `SIZE(VALUE)` must equal `obj%SIZE()`.
!
! If `addContribution` is true, it adds `scale * VALUE` to the current
! values instead.
!
! Examples
!
! - [test 1](|classes|BlockNodeField/examples/Set_test_1.F90)
!
! See also: [[obj_Set1]], [[obj_Get2]]

INTERFACE
  MODULE SUBROUTINE obj_Set2(obj, VALUE, scale, addContribution)
    CLASS(BlockNodeField_), INTENT(INOUT) :: obj
    !! block node field
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values, `SIZE(VALUE) = obj%SIZE()`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, used only if `addContribution` is true; default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add `scale * VALUE`; otherwise set; default false
  END SUBROUTINE obj_Set2
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-06
! summary: Set a single entry by ivar and idof
!
! Sets one entry at one node.
! The entry is local DOF `idof` of physical variable `ivar` at the node
! `globalNode`.
!
! If `addContribution` is true, it adds `scale * VALUE` to the current
! entry instead.
!
! Examples
!
! - [test 2](|classes|BlockNodeField/examples/Set_test_2.F90)
! - [test 7](|classes|BlockNodeField/examples/Set_test_7.F90)
!
! See also: [[obj_Set6]], [[obj_Set7]], [[obj_Get1]]

INTERFACE
  MODULE SUBROUTINE obj_Set3( &
    obj, globalNode, islocal, VALUE, ivar, idof, scale, addContribution)
    CLASS(BlockNodeField_), INTENT(INOUT) :: obj
    !! block node field
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! local node number
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true, as `globalNode` is a local node number
    REAL(DFP), INTENT(IN) :: VALUE
    !! value
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: idof
    !! local degree of freedom number in `ivar`, 1 to `tdof(ivar)`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, used only if `addContribution` is true; default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add `scale * VALUE`; otherwise set; default false
  END SUBROUTINE obj_Set3
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-06
! summary: Set all DOFs of a physical variable at nodes to a scalar
!
! Sets every DOF of physical variable `ivar` to `VALUE` at each node in
! `globalNode`.
!
! If `addContribution` is true, it adds `scale * VALUE` to the current
! entries instead.
!
! @note
! A physical variable can have at most 128 DOFs here.
! @endnote
!
! Examples
!
! - [test 3](|classes|BlockNodeField/examples/Set_test_3.F90)
! - [test 7](|classes|BlockNodeField/examples/Set_test_7.F90)
!
! See also: [[obj_Set5]]

INTERFACE
  MODULE SUBROUTINE obj_Set4( &
    obj, globalNode, islocal, VALUE, ivar, scale, addContribution)
    CLASS(BlockNodeField_), INTENT(INOUT) :: obj
    !! block node field
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! local node numbers
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true, as `globalNode` is a local node number
    REAL(DFP), INTENT(IN) :: VALUE
    !! value to set
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, used only if `addContribution` is true; default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add `scale * VALUE`; otherwise set; default false
  END SUBROUTINE obj_Set4
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-06
! summary: Set all DOFs of a physical variable at nodes from a vector
!
! Sets every DOF of physical variable `ivar` at the nodes in
! `globalNode` from the vector `VALUE`.
!
! `VALUE` is in DOF order. It holds all nodes of DOF 1, then all nodes
! of DOF 2, and so on. The value of local DOF `k` at `globalNode(i)` is
! `VALUE((k - 1) * SIZE(globalNode) + i)`.
!
! If `addContribution` is true, it adds `scale * VALUE` to the current
! entries instead.
!
! @note
! In this method `VALUE` comes before `islocal`. The other `Set`
! methods take `islocal` first. Use keyword arguments.
! @endnote
!
! Examples
!
! - [test 3](|classes|BlockNodeField/examples/Set_test_3.F90)
! - [test 7](|classes|BlockNodeField/examples/Set_test_7.F90)
!
! See also: [[obj_Set4]]

INTERFACE
  MODULE SUBROUTINE obj_Set5( &
    obj, globalNode, VALUE, islocal, ivar, scale, addContribution)
    CLASS(BlockNodeField_), INTENT(INOUT) :: obj
    !! block node field
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! local node numbers
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true, as `globalNode` is a local node number
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values of all DOFs of `ivar` at `globalNode`, in DOF order,
    !! `SIZE(VALUE) = SIZE(globalNode) * tdof(ivar)`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, used only if `addContribution` is true; default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add `scale * VALUE`; otherwise set; default false
  END SUBROUTINE obj_Set5
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-06
! summary: Set one DOF of a physical variable at nodes to a scalar
!
! Sets local DOF `idof` of physical variable `ivar` to `VALUE` at each
! node in `globalNode`.
!
! If `addContribution` is true, it adds `scale * VALUE` to the current
! entries instead.
!
! Examples
!
! - [test 2](|classes|BlockNodeField/examples/Set_test_2.F90)
! - [test 7](|classes|BlockNodeField/examples/Set_test_7.F90)
!
! See also: [[obj_Set3]], [[obj_Set7]]

INTERFACE
  MODULE SUBROUTINE obj_Set6( &
    obj, globalNode, islocal, VALUE, ivar, idof, scale, addContribution)
    CLASS(BlockNodeField_), INTENT(INOUT) :: obj
    !! block node field
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! local node numbers
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true, as `globalNode` is a local node number
    REAL(DFP), INTENT(IN) :: VALUE
    !! value to set at each node
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: idof
    !! local degree of freedom number in `ivar`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, used only if `addContribution` is true; default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add `scale * VALUE`; otherwise set; default false
  END SUBROUTINE obj_Set6
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-06
! summary: Set one DOF of a physical variable at nodes from a vector
!
! Sets local DOF `idof` of physical variable `ivar` at `globalNode(i)`
! to `VALUE(i)`.
!
! If `addContribution` is true, it adds `scale * VALUE` to the current
! entries instead.
!
! Examples
!
! - [test 2](|classes|BlockNodeField/examples/Set_test_2.F90)
! - [test 7](|classes|BlockNodeField/examples/Set_test_7.F90)
!
! See also: [[obj_Set3]], [[obj_Set6]], [[obj_Get3]]

INTERFACE
  MODULE SUBROUTINE obj_Set7( &
    obj, globalNode, islocal, VALUE, ivar, idof, scale, addContribution)
    CLASS(BlockNodeField_), INTENT(INOUT) :: obj
    !! block node field
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! local node numbers
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true, as `globalNode` is a local node number
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values, `SIZE(VALUE) = SIZE(globalNode)`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: idof
    !! local degree of freedom number in `ivar`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, used only if `addContribution` is true; default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add `scale * VALUE`; otherwise set; default false
  END SUBROUTINE obj_Set7
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-06
! summary: Set one space-time component at nodes from a vector
!
! Sets one space-time component of physical variable `ivar` at
! `globalNode(i)` to `VALUE(i)`.
! The component has space component `spaceCompo` and time component
! `timeCompo`.
!
! If `addContribution` is true, it adds `scale * VALUE` to the current
! entries instead.
!
! Examples
!
! - [test 4](|classes|BlockNodeField/examples/Set_test_4.F90)
!
! See also: [[obj_Set9]], [[obj_Get6]]

INTERFACE
  MODULE SUBROUTINE obj_Set8( &
    obj, globalNode, islocal, VALUE, ivar, spaceCompo, timeCompo, scale, &
    addContribution)
    CLASS(BlockNodeField_), INTENT(INOUT) :: obj
    !! block node field
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! local node numbers
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true, as `globalNode` is a local node number
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values, `SIZE(VALUE) = SIZE(globalNode)`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spaceCompo
    !! space component number in the physical variable
    INTEGER(I4B), INTENT(IN) :: timeCompo
    !! time component number in the physical variable
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, used only if `addContribution` is true; default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add `scale * VALUE`; otherwise set; default false
  END SUBROUTINE obj_Set8
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-06
! summary: Set one space-time component at nodes to a scalar
!
! Sets one space-time component of physical variable `ivar` to `VALUE`
! at each node in `globalNode`.
! The component has space component `spaceCompo` and time component
! `timeCompo`.
!
! If `addContribution` is true, it adds `scale * VALUE` to the current
! entries instead.
!
! Examples
!
! - [test 4](|classes|BlockNodeField/examples/Set_test_4.F90)
!
! See also: [[obj_Set8]]

INTERFACE
  MODULE SUBROUTINE obj_Set9( &
    obj, globalNode, islocal, VALUE, ivar, spaceCompo, timeCompo, scale, &
    addContribution)
    CLASS(BlockNodeField_), INTENT(INOUT) :: obj
    !! block node field
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! local node numbers
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true, as `globalNode` is a local node number
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar value
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spaceCompo
    !! space component number in the physical variable
    INTEGER(I4B), INTENT(IN) :: timeCompo
    !! time component number in the physical variable
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, used only if `addContribution` is true; default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add `scale * VALUE`; otherwise set; default false
  END SUBROUTINE obj_Set9
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-06
! summary: Set several time components at nodes from a vector
!
! Sets the time components `timeCompo(:)` of space component
! `spaceCompo` of physical variable `ivar` at the nodes in `globalNode`.
! The values come from the vector `VALUE`.
!
! `VALUE` is in node order. The value of time component `timeCompo(j)`
! at `globalNode(i)` is `VALUE((i - 1) * SIZE(timeCompo) + j)`.
!
! If `addContribution` is true, it adds `scale * VALUE` to the current
! entries instead.
!
! Examples
!
! - [test 5](|classes|BlockNodeField/examples/Set_test_5.F90)
!
! See also: [[obj_Set11]], [[obj_Set15]]

INTERFACE
  MODULE SUBROUTINE obj_Set10( &
    obj, globalNode, islocal, VALUE, ivar, spaceCompo, timeCompo, scale, &
    addContribution)
    CLASS(BlockNodeField_), INTENT(INOUT) :: obj
    !! block node field
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! local node numbers
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true, as `globalNode` is a local node number
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values in node order,
    !! `SIZE(VALUE) = SIZE(globalNode) * SIZE(timeCompo)`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spaceCompo
    !! space component number in the physical variable
    INTEGER(I4B), INTENT(IN) :: timeCompo(:)
    !! time component numbers in the physical variable
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, used only if `addContribution` is true; default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add `scale * VALUE`; otherwise set; default false
  END SUBROUTINE obj_Set10
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-06
! summary: Set several time components at nodes to a scalar
!
! Sets several time components at several nodes to a scalar.
! The components are the space component `spaceCompo` at the time
! components `timeCompo(:)` of the physical variable `ivar`. Each one
! becomes `VALUE` at every node in `globalNode`.
!
! If `addContribution` is true, it adds `scale * VALUE` instead.
!
! @note
! `islocal` must be true. `globalNode` holds local node numbers.
! @endnote
!
! Examples
!
! - [test 5](|classes|BlockNodeField/examples/Set_test_5.F90)
!
! See also: [[obj_Set10]]

INTERFACE
  MODULE SUBROUTINE obj_Set11( &
    obj, globalNode, islocal, VALUE, ivar, spaceCompo, timeCompo, scale, &
    addContribution)
    CLASS(BlockNodeField_), INTENT(INOUT) :: obj
    !! block node field
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! local node numbers
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true, `globalNode` holds local node numbers
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar value
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spaceCompo
    !! space component in the physical variable
    INTEGER(I4B), INTENT(IN) :: timeCompo(:)
    !! time components in the physical variable
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, used if `addContribution` is true, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add `scale * VALUE`, else set; default false
  END SUBROUTINE obj_Set11
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-06
! summary: Set several space components at nodes from a vector
!
! Sets several space components at several nodes from a vector.
! The components are `spaceCompo(:)` at the time component `timeCompo`
! of the physical variable `ivar`.
!
! `VALUE` is in node order. The value of `spaceCompo(j)` at
! `globalNode(i)` is `VALUE((i - 1) * SIZE(spaceCompo) + j)`.
!
! If `addContribution` is true, it adds `scale * VALUE` instead.
!
! @note
! `islocal` must be true. `globalNode` holds local node numbers.
! @endnote
!
! Examples
!
! - [test 5](|classes|BlockNodeField/examples/Set_test_5.F90)
!
! See also: [[obj_Set13]], [[obj_Set16]]

INTERFACE
  MODULE SUBROUTINE obj_Set12( &
    obj, globalNode, islocal, VALUE, ivar, spaceCompo, timeCompo, scale, &
    addContribution)
    CLASS(BlockNodeField_), INTENT(INOUT) :: obj
    !! block node field
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! local node numbers
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true, `globalNode` holds local node numbers
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values in node order,
    !! `SIZE(VALUE) = SIZE(globalNode) * SIZE(spaceCompo)`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spaceCompo(:)
    !! space components in the physical variable
    INTEGER(I4B), INTENT(IN) :: timeCompo
    !! time component in the physical variable
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, used if `addContribution` is true, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add `scale * VALUE`, else set; default false
  END SUBROUTINE obj_Set12
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-06
! summary: Set several space components at nodes to a scalar
!
! Sets several space components at several nodes to a scalar.
! The components are `spaceCompo(:)` at the time component `timeCompo`
! of the physical variable `ivar`. Each one becomes `VALUE` at every node
! in `globalNode`.
!
! If `addContribution` is true, it adds `scale * VALUE` instead.
!
! @note
! `islocal` must be true. `globalNode` holds local node numbers.
! @endnote
!
! Examples
!
! - [test 5](|classes|BlockNodeField/examples/Set_test_5.F90)
!
! See also: [[obj_Set12]]

INTERFACE
  MODULE SUBROUTINE obj_Set13( &
    obj, globalNode, islocal, VALUE, ivar, spaceCompo, timeCompo, scale, &
    addContribution)
    CLASS(BlockNodeField_), INTENT(INOUT) :: obj
    !! block node field
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! local node numbers
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true, `globalNode` holds local node numbers
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar value
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spaceCompo(:)
    !! space components in the physical variable
    INTEGER(I4B), INTENT(IN) :: timeCompo
    !! time component in the physical variable
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, used if `addContribution` is true, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add `scale * VALUE`, else set; default false
  END SUBROUTINE obj_Set13
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-06
! summary: Set a single entry by space and time components
!
! Sets one entry at one node to a scalar.
! The entry is the space component `spaceCompo` at the time component
! `timeCompo` of the physical variable `ivar`.
!
! If `addContribution` is true, it adds `scale * VALUE` instead.
!
! @note
! This method has no `islocal` argument. `globalNode` is a local node
! number.
! @endnote
!
! Examples
!
! - [test 4](|classes|BlockNodeField/examples/Set_test_4.F90)
!
! See also: [[obj_Set8]], [[obj_Set3]]

INTERFACE
  MODULE SUBROUTINE obj_Set14( &
    obj, globalNode, VALUE, ivar, spaceCompo, timeCompo, scale, &
    addContribution)
    CLASS(BlockNodeField_), INTENT(INOUT) :: obj
    !! block node field
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! local node number
    REAL(DFP), INTENT(IN) :: VALUE
    !! value
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spaceCompo
    !! space component in the physical variable
    INTEGER(I4B), INTENT(IN) :: timeCompo
    !! time component in the physical variable
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, used if `addContribution` is true, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add `scale * VALUE`, else set; default false
  END SUBROUTINE obj_Set14
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-06
! summary: Set several time components of one node to a scalar
!
! Sets several time components of one node to a scalar.
! The components are the space component `spaceCompo` at the time
! components `timeCompo(:)` of the physical variable `ivar`. Each one
! becomes `VALUE`.
!
! If `addContribution` is true, it adds `scale * VALUE` instead.
!
! @note
! This method has no `islocal` argument. `globalNode` is a local node
! number.
! @endnote
!
! Examples
!
! - [test 5](|classes|BlockNodeField/examples/Set_test_5.F90)
!
! See also: [[obj_Set10]], [[obj_Set16]]

INTERFACE
  MODULE SUBROUTINE obj_Set15( &
    obj, globalNode, VALUE, ivar, spaceCompo, timeCompo, scale, &
    addContribution)
    CLASS(BlockNodeField_), INTENT(INOUT) :: obj
    !! block node field
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! local node number
    REAL(DFP), INTENT(IN) :: VALUE
    !! value
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spaceCompo
    !! space component in the physical variable
    INTEGER(I4B), INTENT(IN) :: timeCompo(:)
    !! time components in the physical variable
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, used if `addContribution` is true, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add `scale * VALUE`, else set; default false
  END SUBROUTINE obj_Set15
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-06
! summary: Set several space components of one node to a scalar
!
! Sets several space components of one node to a scalar.
! The components are `spaceCompo(:)` at the time component `timeCompo`
! of the physical variable `ivar`. Each one becomes `VALUE`.
!
! If `addContribution` is true, it adds `scale * VALUE` instead.
!
! @note
! This method has no `islocal` argument. `globalNode` is a local node
! number.
! @endnote
!
! Examples
!
! - [test 5](|classes|BlockNodeField/examples/Set_test_5.F90)
!
! See also: [[obj_Set12]], [[obj_Set15]]

INTERFACE
  MODULE SUBROUTINE obj_Set16( &
    obj, globalNode, VALUE, ivar, spaceCompo, timeCompo, scale, &
    addContribution)
    CLASS(BlockNodeField_), INTENT(INOUT) :: obj
    !! block node field
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! local node number
    REAL(DFP), INTENT(IN) :: VALUE
    !! value
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spaceCompo(:)
    !! space component numbers in `ivar`
    INTEGER(I4B), INTENT(IN) :: timeCompo
    !! time component number in `ivar`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, used if `addContribution` is true, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add `scale * VALUE`, else set; default false
  END SUBROUTINE obj_Set16
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-06
! summary: Set a block node field from another block node field
!
! Copies the values of another block node field into `obj`.
! If `addContribution` is true, it adds `scale * VALUE` to `obj` instead.
!
! Both fields must have the same layout and the same size.
! They can use different engines, for example a LIS and a native field.
! `scale` has no effect when `addContribution` is false.
!
! Changes:
!   - 2026-11-16: Uses SetMultiple instead of COPY and AXPY, so it
!     works between engines (issue #612).
!
! Examples
!
! - [test 6](|classes|BlockNodeField/examples/Set_test_6.F90)
!
! See also: [[AbstractNodeField_Class:obj_SetMultiple5]]

INTERFACE
  MODULE SUBROUTINE obj_Set17(obj, VALUE, scale, addContribution)
    CLASS(BlockNodeField_), INTENT(INOUT) :: obj
    !! block node field
    CLASS(BlockNodeField_), INTENT(INOUT) :: VALUE
    !! block node field with the same layout as `obj`, any engine
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale, used if `addContribution` is true, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, `obj = obj + scale * VALUE`, else copy; default false
  END SUBROUTINE obj_Set17
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-29
! summary: Set one DOF from another node field (disabled)

! INTERFACE
!   MODULE SUBROUTINE obj_Set18( &
!     obj, ivar, idof, VALUE, ivar_value, idof_value, scale, addContribution)
!     CLASS(BlockNodeField_), INTENT(INOUT) :: obj
!     INTEGER(I4B), INTENT(IN) :: ivar
!     !! physical variable number
!     INTEGER(I4B), INTENT(IN) :: idof
!     !! local degree of freedom number in ivar
!     CLASS(AbstractNodeField_), INTENT(IN) :: VALUE
!     !! AbstractNodeField_
!     INTEGER(I4B), INTENT(IN) :: ivar_value
!     !! physical variable number in value
!     INTEGER(I4B), INTENT(IN) :: idof_value
!     !! local degree of freedom number in value
!     REAL(DFP), OPTIONAL, INTENT(IN) :: scale
!     !! scale
!     LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
!     !! add or set
!   END SUBROUTINE obj_Set18
! END INTERFACE

!----------------------------------------------------------------------------
!                                                           Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-06
! summary: Assignment, set all values to a scalar (obj = VALUE)
!
! This routine sets all values of `obj` to the scalar `VALUE`.
! It is the assignment `obj = VALUE`.
!
! Examples
!
! - [test 1](|classes|BlockNodeField/examples/Set_test_1.F90)
!
! See also: [[obj_Set1]]

INTERFACE
  MODULE SUBROUTINE obj_Assign(obj, VALUE)
    CLASS(BlockNodeField_), INTENT(INOUT) :: obj
    !! block node field
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar value
  END SUBROUTINE obj_Assign
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-06
! summary: Get a single entry by ivar and idof
!
! Returns the value of one degree of freedom at one node.
! The degree of freedom is the local DOF `idof` of the physical variable
! `ivar`, taken at the node `globalNode`.
!
! @note
! `islocal` must be true. `globalNode` is a local node number.
! @endnote
!
! Examples
!
! - [test 2](|classes|BlockNodeField/examples/Get_test_2.F90)
!
! See also: [[obj_Set3]], [[obj_Get3]]

INTERFACE
  MODULE SUBROUTINE obj_Get1(obj, VALUE, globalNode, islocal, ivar, idof)
    CLASS(BlockNodeField_), INTENT(INOUT) :: obj
    !! block node field
    REAL(DFP), INTENT(INOUT) :: VALUE
    !! value of the entry
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! local node number
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true, `globalNode` is a local node number
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: idof
    !! local degree of freedom number in ivar
  END SUBROUTINE obj_Get1
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-06
! summary: Get all values
!
! Returns all values of the field in storage order.
! [[BlockNodeField_]] explains the storage order.
!
! Examples
!
! - [test 2](|classes|BlockNodeField/examples/Get_test_2.F90)
!
! See also: [[obj_Set2]]

INTERFACE
  MODULE SUBROUTINE obj_Get2(obj, VALUE, tsize)
    CLASS(BlockNodeField_), INTENT(INOUT) :: obj
    !! block node field
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! all values, `SIZE(VALUE)` must be at least `obj%SIZE()`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written to `VALUE`, equal to `obj%SIZE()`
  END SUBROUTINE obj_Get2
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-06
! summary: Get one DOF of a physical variable at nodes
!
! Returns one degree of freedom of a physical variable at several nodes.
! The degree of freedom is the local DOF `idof` of the physical variable
! `ivar`. `VALUE(i)` holds its value at `globalNode(i)`.
!
! @note
! `islocal` must be true. `globalNode` holds local node numbers.
! @endnote
!
! Examples
!
! - [test 2](|classes|BlockNodeField/examples/Get_test_2.F90)
!
! See also: [[obj_Set7]], [[obj_Get4]]

INTERFACE
  MODULE SUBROUTINE obj_Get3( &
    obj, VALUE, tsize, globalNode, islocal, ivar, idof)
    CLASS(BlockNodeField_), INTENT(INOUT) :: obj
    !! block node field
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! values, `SIZE(VALUE) = SIZE(globalNode)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written to `VALUE`, equal to `SIZE(globalNode)`
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! local node numbers
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true, `globalNode` holds local node numbers
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: idof
    !! local degree of freedom number in ivar
  END SUBROUTINE obj_Get3
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-06
! summary: Get one DOF of a physical variable at nodes in FEVariable
!
! Returns one degree of freedom of a physical variable at several nodes.
! The degree of freedom is the local DOF `idof` of the physical variable
! `ivar`.
!
! The result is a nodal FEVariable of type scalar, space.
! Its entry `i` holds the value at `globalNode(i)`.
!
! @note
! `islocal` must be true. `globalNode` holds local node numbers.
! @endnote
!
! Examples
!
! - [test 1](|classes|BlockNodeField/examples/Get_test_1.F90)
!
! See also: [[obj_Get3]], [[obj_Get5]]

INTERFACE
  MODULE SUBROUTINE obj_Get4(obj, VALUE, globalNode, islocal, ivar, idof)
    CLASS(BlockNodeField_), INTENT(INOUT) :: obj
    !! block node field
    TYPE(FEVariable_), INTENT(INOUT) :: VALUE
    !! nodal FEVariable of type `TypeFEVariableScalar` and
    !! `TypeFEVariableSpace`
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! local node numbers
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true, `globalNode` holds local node numbers
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: idof
    !! local degree of freedom number in ivar
  END SUBROUTINE obj_Get4
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-06
! summary: Get all DOFs of a physical variable at nodes in FEVariable
!
! Returns all DOFs of the physical variable `ivar` at the nodes in
! `globalNode`. The result is a nodal FEVariable.
!
! Its type depends on the number of space and time components of `ivar`.
! Here `i` is the position in `globalNode`, `s` is the space component
! and `t` is the time component.
!
! - One space and one time component: scalar, space. Entry `val(i)`.
! - Several space, one time component: vector, space. Entry `val(s, i)`.
! - One space, several time components: scalar, space-time.
!   Entry `val(i, t)`.
! - Several space and time components: vector, space-time.
!   Entry `val(s, i, t)`.
!
! @note
! `islocal` must be true. `globalNode` holds local node numbers.
! @endnote
!
! Examples
!
! - [test 1](|classes|BlockNodeField/examples/Get_test_1.F90)
!
! See also: [[obj_GetFEVariable]], [[obj_Get4]], [[obj_Get7]]

INTERFACE
  MODULE SUBROUTINE obj_Get5(obj, VALUE, globalNode, islocal, ivar)
    CLASS(BlockNodeField_), INTENT(INOUT) :: obj
    !! block node field
    TYPE(FEVariable_), INTENT(INOUT) :: VALUE
    !! nodal FEVariable. It is scalar if `ivar` has one space component,
    !! otherwise vector. It is space if `ivar` has one time component,
    !! otherwise space-time.
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! local node numbers
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true, `globalNode` holds local node numbers
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
  END SUBROUTINE obj_Get5
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-06
! summary: Get one space-time component at nodes
!
! Returns one space-time component of a physical variable at several
! nodes. The component is given by `spaceCompo` and `timeCompo` of the
! physical variable `ivar`. `VALUE(i)` holds its value at `globalNode(i)`.
!
! @note
! `islocal` must be true. `globalNode` holds local node numbers.
! @endnote
!
! Examples
!
! - [test 4](|classes|BlockNodeField/examples/Set_test_4.F90)
!   with `obj_Set8`, one time component
! - [test 2](|classes|BlockNodeField/examples/Get_test_2.F90)
!   space-time field
!
! See also: [[obj_Set8]], [[obj_Get7]]

INTERFACE
  MODULE SUBROUTINE obj_Get6( &
    obj, VALUE, tsize, globalNode, islocal, ivar, spaceCompo, timeCompo)
    CLASS(BlockNodeField_), INTENT(INOUT) :: obj
    !! block node field
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! values, `SIZE(VALUE) = SIZE(globalNode)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written to `VALUE`, equal to `SIZE(globalNode)`
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! local node numbers
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true, `globalNode` holds local node numbers
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spaceCompo
    !! space component in the physical variable
    INTEGER(I4B), INTENT(IN) :: timeCompo
    !! time component in the physical variable
  END SUBROUTINE obj_Get6
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-06
! summary: Get one space-time component at nodes in FEVariable
!
! Returns one space-time component of a physical variable at several
! nodes. The component is given by `spaceCompo` and `timeCompo` of the
! physical variable `ivar`.
!
! The result is a nodal FEVariable of type scalar, space.
! Its entry `i` holds the value at `globalNode(i)`.
!
! @note
! `islocal` must be true. `globalNode` holds local node numbers.
! @endnote
!
! Examples
!
! - [test 1](|classes|BlockNodeField/examples/Get_test_1.F90)
!
! See also: [[obj_Get6]], [[obj_Get4]]

INTERFACE
  MODULE SUBROUTINE obj_Get7( &
    obj, VALUE, globalNode, islocal, ivar, spaceCompo, timeCompo)
    CLASS(BlockNodeField_), INTENT(INOUT) :: obj
    !! block node field
    TYPE(FEVariable_), INTENT(INOUT) :: VALUE
    !! nodal FEVariable of type `TypeFEVariableScalar` and
    !! `TypeFEVariableSpace`
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! local node numbers
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true, `globalNode` holds local node numbers
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spaceCompo
    !! space component in the physical variable
    INTEGER(I4B), INTENT(IN) :: timeCompo
    !! time component in the physical variable
  END SUBROUTINE obj_Get7
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-06
! summary: Get one DOF into another node field (disabled)

! INTERFACE
!   MODULE SUBROUTINE obj_Get8(obj, ivar, idof, VALUE, ivar_value, idof_value)
!     CLASS(BlockNodeField_), INTENT(IN) :: obj
!     CLASS(AbstractNodeField_), INTENT(INOUT) :: VALUE
!     INTEGER(I4B), INTENT(IN) :: ivar
!     INTEGER(I4B), INTENT(IN) :: idof
!     INTEGER(I4B), INTENT(IN) :: ivar_value
!     INTEGER(I4B), INTENT(IN) :: idof_value
!   END SUBROUTINE obj_Get8
! END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetFEVariable@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-28
! summary: Get all DOFs of a physical variable at nodes in FEVariable
!
! Returns all DOFs of the physical variable `ivar` at the nodes in
! `globalNode` as a nodal FEVariable. If `ivar` is absent, it uses the
! first physical variable. The type of the result is the same as in
! [[obj_Get5]].
!
! @note
! `islocal` must be true. `globalNode` holds local node numbers.
! @endnote
!
! Examples
!
! - [test 1](|classes|BlockNodeField/examples/Get_test_1.F90)
!
! See also: [[obj_Get5]]

INTERFACE
  MODULE SUBROUTINE obj_GetFEVariable(obj, globalNode, islocal, VALUE, ivar)
    CLASS(BlockNodeField_), INTENT(INOUT) :: obj
    !! block node field
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! local node numbers
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true, `globalNode` holds local node numbers
    TYPE(FEVariable_), INTENT(INOUT) :: VALUE
    !! nodal FEVariable, see [[obj_Get5]]
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: ivar
    !! physical variable number, default 1
  END SUBROUTINE obj_GetFEVariable
END INTERFACE

!----------------------------------------------------------------------------
!                                               ApplyDirichletBC@DBCMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-01-22
! summary: Apply one Dirichlet boundary condition to a physical variable
!
! Sets the values of one Dirichlet boundary condition in the field.
!
! 1. It gets the boundary nodes and nodal values from `dbc`.
! 2. It sets them in the space component `dbc%GetDOFNo()` of the
!    physical variable `ivar`.
!
! All other entries stay unchanged.
!
! @note
! `ivar` must have one time component. For several time components, use
! [[obj_ApplyDirichletBC3]].
! @endnote
!
! Examples
!
! - [test 1](|classes|BlockNodeField/examples/ApplyDirichletBC_test_1.F90)
!
! See also: [[obj_ApplyDirichletBC2]]

INTERFACE
  MODULE SUBROUTINE obj_ApplyDirichletBC1(obj, dbc, ivar, times)
    CLASS(BlockNodeField_), INTENT(INOUT) :: obj
    !! block node field
    CLASS(DirichletBC_), INTENT(INOUT) :: dbc
    !! Dirichlet BC, `dbc%GetDOFNo()` is the space component of `ivar`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    REAL(DFP), OPTIONAL, INTENT(IN) :: times
    !! time, used when the BC values depend on time
  END SUBROUTINE obj_ApplyDirichletBC1
END INTERFACE

!----------------------------------------------------------------------------
!                                               ApplyDirichletBC@DBCMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-01-22
! summary: Apply a vector of Dirichlet boundary conditions to a
!   physical variable
!
! Sets the values of several Dirichlet boundary conditions in the field.
! It applies each condition as [[obj_ApplyDirichletBC1]] does.
! It skips the entries of `dbc` that are not associated.
!
! @note
! `ivar` must have one time component. For several time components, use
! [[obj_ApplyDirichletBC4]].
! @endnote
!
! Examples
!
! - [test 1](|classes|BlockNodeField/examples/ApplyDirichletBC_test_1.F90)
!
! See also: [[obj_ApplyDirichletBC1]]

INTERFACE
  MODULE SUBROUTINE obj_ApplyDirichletBC2(obj, dbc, ivar, times)
    CLASS(BlockNodeField_), INTENT(INOUT) :: obj
    !! block node field
    TYPE(DirichletBCPointer_), INTENT(INOUT) :: dbc(:)
    !! Dirichlet BCs, `dbc(i)%ptr%GetDOFNo()` is the space component
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    REAL(DFP), OPTIONAL, INTENT(IN) :: times
    !! time, used when the BC values depend on time
  END SUBROUTINE obj_ApplyDirichletBC2
END INTERFACE

!----------------------------------------------------------------------------
!                                               ApplyDirichletBC@DBCMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-01-22
! summary: Apply one space-time Dirichlet boundary condition to a
!   physical variable
!
! Sets the values of one space-time Dirichlet boundary condition in the
! field.
!
! 1. It gets the boundary nodes and the nodal values at each time
!    component from `dbc`.
! 2. It sets them in the space component `dbc%GetDOFNo()` of every time
!    component of the physical variable `ivar`.
!
! @note
! The field must be initiated with `timefedof`.
! @endnote
!
! Changes:
!   - 2026-11-16: Bound to the generic ApplyDirichletBC (issue #645).
!
! Examples
!
! - [test 2](|classes|BlockNodeField/examples/ApplyDirichletBC_test_2.F90)
!
! See also: [[obj_ApplyDirichletBC1]], [[obj_ApplyDirichletBC4]]

INTERFACE
  MODULE SUBROUTINE obj_ApplyDirichletBC3(obj, dbc, ivar, times)
    CLASS(BlockNodeField_), INTENT(INOUT) :: obj
    !! block node field
    CLASS(DirichletBC_), INTENT(INOUT) :: dbc
    !! Dirichlet BC, `dbc%GetDOFNo()` is the space component of `ivar`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    REAL(DFP), INTENT(IN) :: times(:)
    !! times, size is the number of time components of `ivar`
  END SUBROUTINE obj_ApplyDirichletBC3
END INTERFACE

!----------------------------------------------------------------------------
!                                               ApplyDirichletBC@DBCMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-01-22
! summary: Apply a vector of space-time Dirichlet boundary conditions
!   to a physical variable
!
! Sets the values of several space-time Dirichlet boundary conditions in
! the field. It applies each condition as [[obj_ApplyDirichletBC3]] does.
! It skips the entries of `dbc` that are not associated.
!
! @note
! The field must be initiated with `timefedof`.
! @endnote
!
! Changes:
!   - 2026-11-16: Bound to the generic ApplyDirichletBC (issue #645).
!
! Examples
!
! - [test 2](|classes|BlockNodeField/examples/ApplyDirichletBC_test_2.F90)
!
! See also: [[obj_ApplyDirichletBC2]], [[obj_ApplyDirichletBC3]]

INTERFACE
  MODULE SUBROUTINE obj_ApplyDirichletBC4(obj, dbc, ivar, times)
    CLASS(BlockNodeField_), INTENT(INOUT) :: obj
    !! block node field
    TYPE(DirichletBCPointer_), INTENT(INOUT) :: dbc(:)
    !! Dirichlet BCs, `dbc(i)%ptr%GetDOFNo()` is the space component
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    REAL(DFP), INTENT(IN) :: times(:)
    !! times, size is the number of time components of `ivar`
  END SUBROUTINE obj_ApplyDirichletBC4
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE BlockNodeField_Class

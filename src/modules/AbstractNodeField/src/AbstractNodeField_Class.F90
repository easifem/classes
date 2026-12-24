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

MODULE AbstractNodeField_Class
USE AbstractBC_Class, ONLY: AbstractBC_
USE AbstractDomain_Class, ONLY: AbstractDomainPointer_
USE AbstractDomain_Class, ONLY: AbstractDomain_
USE AbstractField_Class, ONLY: AbstractField_
USE Basetype, ONLY: DOF_
USE Basetype, ONLY: FEVariable_
USE Basetype, ONLY: RealVector_
USE BaseType, ONLY: math => TypeMathOpt
USE DirichletBC_Class, ONLY: DirichletBCPointer_
USE DirichletBC_Class, ONLY: DirichletBC_
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDOF_Class, ONLY: FEDOFPointer_
USE FieldOpt_Class, ONLY: TypeFieldOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: INT8
USE HDF5File_Class, ONLY: HDF5File_
#ifdef USE_LIS
USE lis, ONLY: LIS_VECTOR
#endif
USE NeumannBC_Class, ONLY: NeumannBCPointer_
USE NeumannBC_Class, ONLY: NeumannBC_
USE String_Class, ONLY: String
USE TimeFEDOF_Class, ONLY: TimeFEDOFPointer_
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
USE TimeOpt_Class, ONLY: TimeOpt_
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE
PRIVATE

PUBLIC :: AbstractNodeFieldDisplay
PUBLIC :: AbstractNodeField_
PUBLIC :: AbstractNodeFieldPointer_
PUBLIC :: AbstractNodeFieldImport
PUBLIC :: AbstractNodeFieldExport
PUBLIC :: AbstractNodeFieldGetPointer
PUBLIC :: AbstractNodeFieldDeallocate
PUBLIC :: AbstractNodeFieldSetSingle
PUBLIC :: AbstractNodeFieldGetSingle
PUBLIC :: AbstractNodeFieldInitiate
PUBLIC :: AbstractNodeFieldReadBCFromToml
PUBLIC :: AbstractNodeFieldReadFEDOFFromToml
PUBLIC :: AbstractNodeFieldReadOptsFromToml
PUBLIC :: AbstractNodeFieldSetParam
PUBLIC :: AbstractNodeFieldGetFEVariable

INTEGER(I4B), PARAMETER :: MYSTORAGEFORMAT = TypeFieldOpt%storageFormatDOF

!----------------------------------------------------------------------------
!                                                         AbstractNodeField_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-24
! summary: Abstract node field
!
! A node field stores one value for each DOF of each component of
! each physical variable. The values are in the vector `realVec`, in
! the DOF storage format. The field groups them by physical variable and
! component. Inside a group they follow the DOF numbers of `fedof`.
! The `DOF_` object `dof` and the components below give the layout.
!
! Child classes such as `ScalarField_` and `VectorField_` set the DOF
! data in `Initiate`. They also provide the methods that use node
! numbers, such as `Set` and `Get`.
!
! This class provides these methods.
!
! - Methods that use the index of a value: `SetSingle`, `SetMultiple`,
!   `GetSingle` and `GetMultiple`.
! - The BLAS methods: `AXPY`, `SCAL`, `COPY`, `Swap`, norms and so on.
! - HDF5 and VTK output.
!
! Each engine, such as `NATIVE_SERIAL` or `LIS_OMP`, implements the
! storage methods and the BLAS methods for its own storage. The BLAS
! methods work on fields of the same engine. Debug mode checks
! this. To move values between fields of different engines, call
! `Set(VALUE=field)`. It uses the storage methods, so a new engine
! works with all others.
!
! The main components follow.
!
! - `dof_tPhysicalVars`: number of physical variables.
! - `dof_storageFMT`: storage format, the DOF format.
! - `tSize`: number of values, equal to `SIZE(realVec)`.
! - `dof_spaceCompo`, `dof_timeCompo`: space and time components of each
!   physical variable.
! - `dof_tNodes`: number of nodes of each physical variable.
! - `dof_names_char`: one character name of each physical variable.
! - `realVec`: vector of values.
! - `dof`: DOF object.
! - `fedof`, `geofedof`, `fedofs`, `geofedofs`, `timefedof`,
!   `timefedofs`: FEDOF pointers.
! - `dbc`, `nbc`, `nbc_point`: boundary conditions.
! - `isBCOwner`: true when the field owns the boundary conditions.
!
! Changes:
!   - 2026-11-11: Moved dof, the FEDOF pointers, the boundary conditions
!     and the methods that use them from [[AbstractField_]].
!   - 2026-11-11: Added `SetLocal_n` and `SetGlobal_n`.
!   - 2026-11-12: The specific bindings behind the `SetMultiple`,
!     `GetMultiple` and `AXPY` generics are `PUBLIC`.
!     Child types in other modules, such as `ScalarFieldLis_`, can then
!     override them. A `PRIVATE` binding cannot be overridden from
!     another module. Call the generics.
!   - 2026-11-15: BLAS methods check that the fields have the same
!     engine (#617).
!   - 2026-12-22: Added `isBCOwner`. `Deallocate` frees the boundary
!     conditions that the field owns.
!   - 2026-12-24: Added `lis_ptr`, a LIS vector. It was an integer in
!     [[AbstractField_]].

TYPE, ABSTRACT, EXTENDS(AbstractField_) :: AbstractNodeField_
#ifdef USE_LIS
  TYPE(LIS_VECTOR) :: lis_ptr
  !! LIS vector, used only by the engines `LIS_OMP` and `LIS_MPI`
  !! `Initiate(obj2=...)` does not copy it, a LIS child makes its own
#endif
  LOGICAL(LGT) :: isMaxTotalNodeNumForBCSet = math%no
  !! true after the field gets a value for `maxTotalNodeNumForBC`
  !! see `nodeNum`, `nodalValue` and `GetMaxTotalNodeNumForBC`
  INTEGER(I4B) :: maxTotalNodeNumForBC = math%zero_i
  !! maximum total node number for applying boundary conditions
  !! see `nodeNum`, `nodalValue` and `GetMaxTotalNodeNumForBC`
  TYPE(DOF_) :: dof
  !! Degree of freedom object.
  !! It holds how the components of the field sit inside `realVec`
  !! or the column space of the matrix.
  !! note: for internal use
  CLASS(FEDOF_), POINTER :: fedof => NULL(), geofedof => NULL()
  !! pointer to fedof and geometric fedof
  TYPE(FEDOFPointer_), ALLOCATABLE :: fedofs(:), geofedofs(:)
  !! pointer to fedof
  CLASS(TimeFEDOF_), POINTER :: timefedof => NULL()
  !! pointer to time fedof
  TYPE(TimeFEDOFPointer_), ALLOCATABLE :: timefedofs(:)
  !! pointer to time fedofs
  TYPE(DirichletBCPointer_), ALLOCATABLE :: dbc(:)
  !! Dirichlet boundary conditions
  TYPE(NeumannBCPointer_), ALLOCATABLE :: nbc(:)
  !! Neumann boundary conditions on surfaces and edges
  TYPE(NeumannBCPointer_), ALLOCATABLE :: nbc_point(:)
  !! Neumann boundary conditions for point
  LOGICAL(LGT) :: isBCOwner = math%no
  !! True when the field owns the objects in `dbc`, `nbc` and
  !! `nbc_point`. `ReadBCFromToml` sets it. A field made by
  !! `Initiate(obj2=...)` shares the objects and does not own them.
  !! `Deallocate` frees the objects only when it is true.
  REAL(DFP), ALLOCATABLE :: nodalValue(:, :)
  !! Internal array of nodal values for the Dirichlet and Neumann
  !! boundary conditions.
  !! The `Get` method of `AbstractBC` fills the entries.
  !! The number of rows is `maxTotalNodeNumForBC`.
  INTEGER(I4B), ALLOCATABLE :: nodeNum(:)
  !! Internal vector for applying boundary conditions.
  !! It stores the node numbers (`fedof`) where the `dbc`, `nbc`
  !! or `nbc_point` apply.
  INTEGER(I4B) :: dof_tPhysicalVars = math%zero_i
  !! Total number of physical variables
  !! note: for internal use
  INTEGER(I4B) :: dof_storageFMT = MYSTORAGEFORMAT
  !! Storage format
  !! note: for internal use
  INTEGER(I4B) :: tSize = math%zero_i
  !! Total length of the nodal field, `tdof * tNodes`
  !! note: for internal use
  INTEGER(I4B), ALLOCATABLE :: dof_spaceCompo(:)
  !! Spatial components
  !! note: for internal use
  INTEGER(I4B), ALLOCATABLE :: dof_timeCompo(:)
  !! Time components
  !! note: for internal use
  INTEGER(I4B), ALLOCATABLE :: dof_tNodes(:)
  !! Total number of nodes
  !! note: for internal use
  CHARACTER(1), ALLOCATABLE :: dof_names_char(:)
  !! Single character name of physical variable
  !! note: for internal use
  TYPE(RealVector_) :: realVec
  !! Vector of reals
  !! note: for internal use
  REAL(DFP), ALLOCATABLE :: tempVec(:)
  !! Workspace that Set methods reuse instead of allocating a local
  !! temporary array on each call.
  !! It grows (`Reallocate` with `isExpand`) and never shrinks.
  !! Its size can exceed the data it holds, so always pass
  !! `tempVec(1:tsize)`.
  !! Rules for using it:
  !!
  !! - Do not call another method of `obj` that may also use
  !!   `tempVec` while its data is still needed.
  !! - Do not use it when the source argument can be `obj` itself
  !!   (aliasing).
  !! - Pass `obj%tempVec` to a method of the same `obj` when that
  !!   method never uses `tempVec`, for example the native
  !!   `SetMultiple`. The LIS `GetMultiple4` (`addContribution`) and the
  !!   LIS `SetMultiple5` reallocate it.
  !! - In DEBUG mode, set `isTempVecInUse` while it holds data, and
  !!   check that it is false before filling it.
  !! - It is not thread safe: do not share one field across threads.
  !! - `Copy` does not copy it; `Deallocate` frees it.
  !!
  !! note: for internal use
  LOGICAL(LGT) :: isTempVecInUse = .FALSE.
  !! True while `tempVec` holds data that is still needed.
  !! DEBUG mode sets and checks it, to catch nested use.
  !! note: for internal use
  INTEGER(I4B), ALLOCATABLE :: intTempVec(:)
  !! Integer workspace that Set methods reuse for the DOF indices
  !! that they pass to `SetMultiple`, instead of a module buffer.
  !! It grows (`Reallocate` with `isExpand`) and never shrinks.
  !! Its size can exceed the data it holds, so always pass
  !! `intTempVec(1:tsize)`.
  !! Rules for using it:
  !!
  !! - A high-level Set method may fill it and pass it as `indx`
  !!   to `SetMultiple` or `SetSingle` of the same `obj`.
  !! - Leaf methods (`SetMultiple`, `SetSingle`, `GetMultiple`, and
  !!   their LIS versions) must never use it: it may be their `indx`.
  !! - In DEBUG mode, set `isIntTempVecInUse` while it holds data,
  !!   and check that it is false before filling it.
  !! - It is not thread safe: do not share one field across threads.
  !! - `Copy` does not copy it; `Deallocate` frees it.
  !!
  !! note: for internal use
  LOGICAL(LGT) :: isIntTempVecInUse = .FALSE.
  !! True while `intTempVec` holds data that is still needed.
  !! DEBUG mode sets and checks it, to catch nested use.
  !! note: for internal use

CONTAINS
  ! @ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate1 => obj_Initiate1
  !! Initiate from another node field (copy)
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Deallocate the data stored inside

  ! @IOMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the content of AbstractNodeField

  !@HDF5Methods
  PROCEDURE, PUBLIC, PASS(obj) :: IMPORT => obj_Import
  !! Import the field from an `HDF5File_`
  PROCEDURE, PUBLIC, PASS(obj) :: Export => obj_Export
  !! Export the field to an `HDF5File_`

  ! @TomlMethods
  PROCEDURE(obj_ImportFromToml1), DEFERRED, PUBLIC, PASS(obj) :: &
    ImportFromToml1
  !! Import data From toml table, defined by the child classes
  PROCEDURE, PRIVATE, PASS(obj) :: ImportFromToml2 => obj_ImportFromToml2
  !! Import data From toml file
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml3 => obj_ImportFromToml3
  !! Import a block field from a toml table, defined by the child classes
  PROCEDURE, PRIVATE, PASS(obj) :: ImportFromToml4 => obj_ImportFromToml4
  !! Import data From toml file
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml5 => obj_ImportFromToml5
  !! Import a block field from a toml table, defined by the child classes
  PROCEDURE, PRIVATE, PASS(obj) :: ImportFromToml6 => obj_ImportFromToml6
  !! Import data From toml file
  GENERIC, PUBLIC :: ImportFromToml => ImportFromToml1, ImportFromToml2, &
    ImportFromToml3, ImportFromToml4, ImportFromToml5, ImportFromToml6
  !! Generic method to import data From toml file

  ! @DOFMethods
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: GetFEDOFPointer1 => &
    obj_GetFEDOFPointer1
  !! Get the FEDOF pointer; returns a single pointer
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: GetFEDOFPointer2 => &
    obj_GetFEDOFPointer2
  !! Get the fedof pointer; returns a vector of pointers
  GENERIC, PUBLIC :: GetFEDOFPointer => GetFEDOFPointer1, &
    GetFEDOFPointer2
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: GetTimeFEDOFPointer1 => &
    obj_GetTimeFEDOFPointer1
  !! Get the timefedof pointer; returns a single pointer
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: GetTimeFEDOFPointer2 => &
    obj_GetTimeFEDOFPointer2
  !! Get the TimeFEDOF pointer; returns a vector of pointers
  GENERIC, PUBLIC :: GetTimeFEDOFPointer => GetTimeFEDOFPointer1, &
    GetTimeFEDOFPointer2
  !! Generic method to get the `TimeFEDOF_` pointer
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: GetTotalNodeLoc1 => &
    obj_GetTotalNodeLoc1
  !! Get size of `NodeLoc(globalNode, spaceCompo, timeCompo, ivar)`
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: GetTotalNodeLoc2 => &
    obj_GetTotalNodeLoc2
  !! Get size of NodeLoc(AbstractBC, ivar)
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: GetTotalNodeLoc3 => &
    obj_GetTotalNodeLoc3
  !! Get size of NodeLoc(Vector of AbstractBCPointer, ivar)
  GENERIC, PRIVATE :: GetTotalNodeLoc => GetTotalNodeLoc1, GetTotalNodeLoc2, &
    GetTotalNodeLoc3
  !! Generic method to get the size of NodeLoc
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: GetNodeLoc1 => &
    obj_GetNodeLoc1
  !! Get location of global node number
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: GetNodeLoc2 => &
    obj_GetNodeLoc2
  !! Get location of global node number from AbstractBC
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: GetNodeLoc3 => &
    obj_GetNodeLoc3
  !! Get location of global node number from DirichletBCPointer
  GENERIC, PRIVATE :: GetNodeLoc => GetNodeLoc1, GetNodeLoc2, &
    GetNodeLoc3
  !! Generic method for getting location of nodes

  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: GetNodeLoc_1 => &
    obj_GetNodeLoc_1
  !! Like GetNodeLoc1 but without allocation
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: GetNodeLoc_2 => &
    obj_GetNodeLoc_2
  !! Like GetNodeLoc1 but without allocation
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: GetNodeLoc_3 => &
    obj_GetNodeLoc_3
  !! Like GetNodeLoc1 but without allocation
  GENERIC, PRIVATE :: GetNodeLoc_ => GetNodeLoc_1, GetNodeLoc_2, &
    GetNodeLoc_3
   !! Generic method to get node location

  ! @BCMethods
  PROCEDURE, PUBLIC, NON_OVERRIDABLE, PASS(obj) :: GetTotalNBC => &
    obj_GetTotalNBC
  !! Get size of nbc
  PROCEDURE, PUBLIC, NON_OVERRIDABLE, PASS(obj) :: GetTotalPointNBC => &
    obj_GetTotalPointNBC
  !! Get the size of `nbc_point`
  PROCEDURE, PUBLIC, NON_OVERRIDABLE, PASS(obj) :: GetNBCPointer => &
    obj_GetNBCPointer
  !! Get the pointer to `nbc`
  PROCEDURE, PUBLIC, NON_OVERRIDABLE, PASS(obj) :: GetPointNBCPointer => &
    obj_GetPointNBCPointer
  !! Get the pointer to `nbc_point`
  PROCEDURE, PRIVATE, PASS(obj) :: GetMaxTotalNodeNumForBC1 => &
    obj_GetMaxTotalNodeNumForBC1
  PROCEDURE, PRIVATE, PASS(obj) :: GetMaxTotalNodeNumForBC2 => &
    obj_GetMaxTotalNodeNumForBC2
  !! Get the maximum node number for applying boundary conditions
  !! It calls `GetTotalNodeNum` on every `dbc`, `nbc` and `nbc_point`
  !! and returns the maximum value. Allocating the `nodeNum` and
  !! `nodalValue` arrays needs this value.
  GENERIC, PUBLIC :: GetMaxTotalNodeNumForBC => &
    GetMaxTotalNodeNumForBC1, GetMaxTotalNodeNumForBC2
   !! Generic method to get total number of nodes for boundary conditions
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetDirichletBCIndex => &
    obj_GetDirichletBCIndex
  !! Get the Dirichlet BC indices
  PROCEDURE, PRIVATE, PASS(obj) :: GetDirichletBCIndex1_ => &
    obj_GetDirichletBCIndex1_
  !! Get the Dirichlet BC indices from dbc stored internally
  PROCEDURE, PRIVATE, PASS(obj) :: GetDirichletBCIndex2_ => &
    obj_GetDirichletBCIndex2_
  !! Get the Dirichlet BC indices from a given `DirichletBCPointer_`
  GENERIC, PUBLIC :: GetDirichletBCIndex_ => GetDirichletBCIndex1_, &
    GetDirichletBCIndex2_
  PROCEDURE, PRIVATE, PASS(obj) :: &
    GetTotalDirichletBCIndex1 => obj_GetTotalDirichletBCIndex1, &
    GetTotalDirichletBCIndex2 => obj_GetTotalDirichletBCIndex2
  !! Get the size of Dirichlet BC indices
  GENERIC, PUBLIC :: GetTotalDirichletBCIndex => &
    GetTotalDirichletBCIndex1, GetTotalDirichletBCIndex2
  !! Generic method to get total number of dirichlet boundary condition
  !! indices
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: &
    SetMaxTotalNodeNumForBC1 => obj_SetMaxTotalNodeNumForBC1, &
    SetMaxTotalNodeNumForBC2 => obj_SetMaxTotalNodeNumForBC2
  GENERIC, PUBLIC :: SetMaxTotalNodeNumForBC => &
    SetMaxTotalNodeNumForBC1, SetMaxTotalNodeNumForBC2
  !! Set maximum total node numbers for boundary conditions

  !@VTKMethods
  PROCEDURE, PRIVATE, PASS(obj) :: GetVtkUnstructuredGridData1 => &
    obj_GetVtkUnstructuredGridData1
  !! Get vtk data for unstructured grid
  PROCEDURE, PRIVATE, PASS(obj) :: GetVtkUnstructuredGridData2 => &
    obj_GetVtkUnstructuredGridData2
  !! Get vtk data for unstructured grid
  GENERIC, PUBLIC :: GetVtkUnstructuredGridData => &
    GetVtkUnstructuredGridData1, GetVtkUnstructuredGridData2
  !! VTK unstructured grid of Lagrange cells of the field

  ! @GetMethods, deferred methods from AbstractField_
  PROCEDURE, PUBLIC, PASS(obj) :: GetStorageFMT => obj_GetStorageFMT
  !! Get storage format of the field

  ! @GetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: GetPointer => obj_GetPointer
  !! Pointer to the vector of values (`NATIVE_SERIAL` engine)
  PROCEDURE, PUBLIC, PASS(obj) :: Size => obj_Size
  !! Returns the length of data stored inside the fortran vector
  PROCEDURE, PUBLIC, PASS(obj) :: GetSingle => obj_GetSingle
  !! Get single entry
  PROCEDURE, PUBLIC, PASS(obj) :: GetMultiple1 => obj_GetMultiple1
  !! get values from indices
  PROCEDURE, PUBLIC, PASS(obj) :: GetMultiple2 => obj_GetMultiple2
  !! get values in a range
  PROCEDURE, PUBLIC, PASS(obj) :: GetMultiple3 => obj_GetMultiple3
  !! get values in a range into a range of `VALUE`
  PROCEDURE, PUBLIC, PASS(obj) :: GetMultiple4 => obj_GetMultiple4
  !! `VALUE(range) = [VALUE(range) +] scale * obj(range)`
  GENERIC, PUBLIC :: GetMultiple => GetMultiple1, GetMultiple2, &
    GetMultiple3, GetMultiple4
  !! get several values
  PROCEDURE, PUBLIC, PASS(obj) :: GetFEVariable => obj_GetFeVariable
  !! Get Finite Element variable
  PROCEDURE, PUBLIC, PASS(obj) :: GetPhysicalNames => obj_GetPhysicalNames
  !! Get physical names
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalPhysicalVars => &
    obj_GetTotalPhysicalVars
  !! Get total physical variables
  PROCEDURE, PUBLIC, PASS(obj) :: GetSpaceCompo => obj_GetSpaceCompo
  !! Get the space components
  PROCEDURE, PUBLIC, PASS(obj) :: GetTimeCompo => obj_GetTimeCompo
  !! Get the time components

  ! SET:
  ! @SetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: SetFromHDF5 => obj_SetFromHDF5
  !! Set values from hdf5
  PROCEDURE, PUBLIC, PASS(obj) :: SetLocal_n => obj_SetLocal_n
  !! Set the local size, `local_n`
  PROCEDURE, PUBLIC, PASS(obj) :: SetGlobal_n => obj_SetGlobal_n
  !! Set the global size, `global_n`
  PROCEDURE, PUBLIC, PASS(obj) :: SetSingle => obj_SetSingle
  !! Set single entry
  PROCEDURE, PUBLIC, PASS(obj) :: SetAll => obj_SetAll
  !! Set all the values to a constant scalar value
  PROCEDURE, PUBLIC, PASS(obj) :: SetRandom => obj_SetRandom
  !! Set all the values to random numbers
  PROCEDURE, PUBLIC, PASS(obj) :: SetMultiple1 => obj_SetMultiple1
  !! Set multiple entries using indices
  PROCEDURE, PUBLIC, PASS(obj) :: SetMultiple2 => obj_SetMultiple2
  !! Set multiple entries using range
  PROCEDURE, PUBLIC, PASS(obj) :: SetMultiple3 => obj_SetMultiple3
  !! Set multiple entries in a range from a range of value
  PROCEDURE, PUBLIC, PASS(obj) :: SetMultiple4 => obj_SetMultiple4
  !! Set multiple entries in a range to one value
  PROCEDURE, PUBLIC, PASS(obj) :: SetMultiple5 => obj_SetMultiple5
  !! Set multiple entries in a range from a range of another field
  GENERIC, PUBLIC :: SetMultiple => SetMultiple1, SetMultiple2, &
    SetMultiple3, SetMultiple4, SetMultiple5
  !! Set multiple entries

  ! @BlasMethods
  PROCEDURE, PUBLIC, PASS(obj) :: AXPY1 => obj_AXPY1
  !! obj = obj + scale * x
  PROCEDURE, PUBLIC, PASS(obj) :: AXPY2 => obj_AXPY2
  !! obj = obj + a1 * x1 + a2 * x2
  PROCEDURE, PUBLIC, PASS(obj) :: AXPY3 => obj_AXPY3
  !! obj = obj + a1 * x1 + a2 * x2 + a3 * x3
  GENERIC, PUBLIC :: AXPY => AXPY1, AXPY2, AXPY3
  !! Y = Y + scale * X ...
  PROCEDURE, PUBLIC, PASS(obj) :: SCAL => obj_SCAL
  !! X = scale * X
  PROCEDURE, PUBLIC, PASS(obj) :: COPY => obj_Copy
  !! Y = X
  PROCEDURE, PUBLIC, PASS(obj) :: Swap => obj_Swap
  !! Swap the values of obj and obj2
  PROCEDURE, PUBLIC, PASS(obj) :: Norm2 => obj_Norm2
  !! Returns the L2 norm
  PROCEDURE, PUBLIC, PASS(obj) :: Norm1 => obj_Norm1
  !! Returns the L1 norm
  PROCEDURE, PUBLIC, PASS(obj) :: Normi => obj_Normi
  !! Returns the infinity norm
  PROCEDURE, PUBLIC, PASS(obj) :: Norm => obj_Norm
  !! Returns the L2, L1, LInfinity norm
  PROCEDURE, PUBLIC, PASS(obj) :: DOT_PRODUCT => obj_DOT_PRODUCT
  !! dot product
  PROCEDURE, PUBLIC, PASS(obj) :: PMUL => obj_PMUL
  !! z = x * y
  PROCEDURE, PUBLIC, PASS(obj) :: Reciprocal => obj_Reciprocal
  !! y = 1/x
END TYPE AbstractNodeField_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

TYPE :: AbstractNodeFieldPointer_
  CLASS(AbstractNodeField_), POINTER :: ptr => NULL()
END TYPE AbstractNodeFieldPointer_

!----------------------------------------------------------------------------
!                                               CheckError@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-28
! summary: Check the DOF data of a node field
!
! Checks that the DOF data of `obj` are consistent.
! It raises an error in these cases.
!
! - `dof_tPhysicalVars` is zero.
! - `dof_spaceCompo`, `dof_timeCompo`, `dof_tNodes` or `dof_names_char`
!   is not allocated.
! - One of these arrays does not have the size `dof_tPhysicalVars`.
!
! @note
! The checks run in debug mode. In release mode the routine does
! nothing.
! @endnote

INTERFACE
  MODULE SUBROUTINE AbstractNodeFieldCheckError(obj)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! node field
  END SUBROUTINE AbstractNodeFieldCheckError
END INTERFACE

!----------------------------------------------------------------------------
!                                                 Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-25
! summary: Initiate a node field from another node field
!
! Makes `obj` a copy of the node field `obj2`.
!
! 1. It copies the data of `AbstractField_` (name, engine, ...).
! 2. If `obj2` is a node field, it copies the DOF object, the DOF data,
!    `tSize` and the values.
! 3. It copies the arrays `nodalValue` and `nodeNum` if they exist.
! 4. It shares the FEDOFs and the boundary conditions with `obj2`. The
!    pointers `fedof`, `geofedof` and `timefedof` and the pointers in
!    `fedofs`, `geofedofs`, `timefedofs`, `dbc`, `nbc` and `nbc_point`
!    point to the same objects as in `obj2`. `obj` does not own the
!    boundary conditions: `obj%isBCOwner` is false, and deallocating
!    `obj` keeps them. Deallocate `obj` before `obj2`.
!
! The routine passes `copyFull`, `copyStructure` and `usePointer` to
! `AbstractField_`. They have no effect now.
!
! @note
! The caller must deallocate `obj` before the call. The routine does not
! do it.
! @endnote
!
! Changes:
!   - 2026-11-16: The routine copies `geofedofs` too. Before, it left
!     `geofedofs` unallocated.
!   - 2026-12-22: `obj` does not own the shared boundary conditions
!     (`isBCOwner` is false).
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/Initiate_test_1.F90)
! - [test 3](|classes|ScalarField/examples/Initiate_test_3.F90)
!   deallocating the copy keeps the boundary conditions of `obj2`
!
! See also: [[obj_Deallocate]], [[obj_Copy]]

INTERFACE AbstractNodeFieldInitiate
  MODULE SUBROUTINE obj_Initiate1(obj, obj2, copyFull, copyStructure, &
                                  usePointer)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! node field
    CLASS(AbstractField_), INTENT(INOUT) :: obj2
    !! It should be a child of `AbstractNodeField_`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: copyFull
    !! not used
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: copyStructure
    !! not used
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: usePointer
    !! not used
  END SUBROUTINE obj_Initiate1
END INTERFACE AbstractNodeFieldInitiate

!----------------------------------------------------------------------------
!                                                 Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-19
! summary: Initiate a node field by passing arguments
!
! Initiates a node field from the DOF data given in the arguments.
!
! 1. It sets the data of `AbstractField_`.
! 2. It stores the pointers `fedof`, `geofedof` and, if present,
!    `timefedof`.
! 3. It stores the DOF data for `tPhysicalVarNames` physical variables.
!    This covers the first character of each name, the space components,
!    the time components and the number of nodes.
! 4. It makes the DOF object and the vector of values. The size of the
!    vector is `tSize`.
! 5. If `local_n` or `global_n` of the field is zero, it sets it to
!    `tSize`.
!
! The DOF arguments are mandatory. In debug mode, the routine raises an
! error if `spaceCompo`, `timeCompo`, `physicalVarNames` or `tNodes` does
! not have the size `tPhysicalVarNames`. It also raises an error if the
! size of the vector differs from `tSize`.
!
! @note
! The caller must deallocate `obj` before the call. The routine does not
! do it.
! @endnote
!
! This routine is not a type-bound method. Each child class, such as
! `ScalarField_`, has its own `Initiate2` with the arguments it needs.
! That method computes the DOF arguments and calls this routine
! through the generic `AbstractNodeFieldInitiate`.
!
! Changes:
!   - 2026-12-20: Removed the eight flag arguments, such as
!     `isSpaceCompo` and `isTNodesScalar`. The routine never read them.
!
! See also: [[ScalarField_:obj_Initiate2]], [[obj_Initiate3]]

INTERFACE AbstractNodeFieldInitiate
  MODULE SUBROUTINE obj_Initiate2( &
    obj, name, engine, storageFMT, spaceCompo, timeCompo, &
    tPhysicalVarNames, physicalVarNames, tNodes, tSize, fedof, geofedof, &
    fieldType, comm, local_n, global_n, timefedof)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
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
    !! time components, size `tPhysicalVarNames`
    INTEGER(I4B), INTENT(IN) :: tPhysicalVarNames
    !! total number of physical variables
    CHARACTER(*), INTENT(IN) :: physicalVarNames(:)
    !! Names of the physical variables, `SIZE(physicalVarNames)` should
    !! equal `tPhysicalVarNames`
    INTEGER(I4B), INTENT(IN)  :: tNodes(:)
    !! total number of nodes in each physical variable
    INTEGER(I4B), INTENT(IN) :: tSize
    !! total size of node field
    CLASS(FEDOF_), TARGET, INTENT(IN) :: fedof, geofedof
    !! FEDOF object
    INTEGER(I4B), INTENT(IN), OPTIONAL :: fieldType
    !! field type, see `TypeFieldOpt` for the names, default is
    !! `TypeFieldOpt%normal`, defined in [[AbstractField_]]
    INTEGER(I4B), INTENT(IN), OPTIONAL :: comm
    !! communication group
    !! Needed in a parallel environment, defined in [[AbstractField_]]
    INTEGER(I4B), INTENT(IN), OPTIONAL :: local_n
    !! local size of field on each processor
    !! Needed in a parallel environment
    !! Defined in [[AbstractField_]]
    INTEGER(I4B), INTENT(IN), OPTIONAL :: global_n
    !! global size of the field, distributed on processors
    !! Needed in a parallel environment
    !! Defined in [[AbstractField_]]
    CLASS(TimeFEDOF_), TARGET, INTENT(IN), OPTIONAL :: timefedof
    !! TimeFEDOF object
  END SUBROUTINE obj_Initiate2
END INTERFACE AbstractNodeFieldInitiate

!----------------------------------------------------------------------------
!                                                 Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-29
! summary: Initiate a node field with a FEDOF for each variable
!
! Initiates a node field in which each physical variable has its own
! FEDOF, geometry FEDOF and, optionally, TimeFEDOF.
!
! The routine sets the data of `AbstractField_`, the DOF data, the DOF
! object and the vector of values as [[obj_Initiate2]] does. Then it
! stores the FEDOF pointers in `obj%fedofs`, `obj%geofedofs` and
! `obj%timefedofs`. Each array has the size `tPhysicalVarNames`.
!
! The routine treats the arrays `fedof`, `geofedof` and `timefedof`
! alike.
! If the array has size one, all variables share its first entry.
! Otherwise the size must be `tPhysicalVarNames`, and variable `ii` uses
! entry `ii`. If `timefedof` is absent, `obj%timefedofs` stays
! unallocated.
!
! In debug mode, the routine raises an error in these cases.
!
! - A size of `spaceCompo`, `timeCompo`, `physicalVarNames`, `tNodes`,
!   `fedof`, `geofedof` or `timefedof` is wrong.
! - A pointer in use is not associated.
!
! This routine is mainly for [[BlockNodeField_]]. It leaves the single
! pointers `obj%fedof`, `obj%geofedof` and `obj%timefedof` null.
!
! @note
! The caller must deallocate `obj` before the call. The routine does not
! do it, and it fails if a component is already allocated.
! @endnote
!
! This routine is not a type-bound method. Child classes call it
! through the generic `AbstractNodeFieldInitiate`.
!
! Changes:
!   - 2026-11-16: Implemented (it raised a WIP error before).
!   - 2026-12-20: Removed the eight flag arguments, such as
!     `isSpaceCompo` and `isTNodesScalar`. The routine never read them.
!
! See also: [[obj_Initiate2]]

INTERFACE AbstractNodeFieldInitiate
  MODULE SUBROUTINE obj_Initiate3( &
    obj, name, engine, storageFMT, spaceCompo, timeCompo, &
    tPhysicalVarNames, physicalVarNames, tNodes, tSize, fedof, geofedof, &
    fieldType, comm, local_n, global_n, timefedof)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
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
    !! time components, size `tPhysicalVarNames`
    INTEGER(I4B), INTENT(IN) :: tPhysicalVarNames
    !! total number of physical variables
    CHARACTER(*), INTENT(IN) :: physicalVarNames(:)
    !! Names of the physical variables, `SIZE(physicalVarNames)` should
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
    !! communication group
    !! Needed in a parallel environment, defined in [[AbstractField_]]
    INTEGER(I4B), INTENT(IN), OPTIONAL :: local_n
    !! local size of field on each processor
    !! Needed in a parallel environment
    !! Defined in [[AbstractField_]]
    INTEGER(I4B), INTENT(IN), OPTIONAL :: global_n
    !! global size of the field, distributed on processors
    !! Needed in a parallel environment
    !! Defined in [[AbstractField_]]
    TYPE(TimeFEDOFPointer_), INTENT(IN), OPTIONAL :: timefedof(:)
    !! TimeFEDOF of each physical variable, size 1 or
    !! `tPhysicalVarNames`
  END SUBROUTINE obj_Initiate3
END INTERFACE AbstractNodeFieldInitiate

!----------------------------------------------------------------------------
!                                               Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-21
! summary: Deallocate the data of a node field
!
! Releases all data of the field and returns it to the empty state.
!
! 1. It deallocates the data of `AbstractField_`.
! 2. It nullifies the FEDOF pointers and deallocates their arrays. It
!    does not touch the FEDOF objects.
! 3. It deallocates `dbc`, `nbc` and `nbc_point`. When the field owns
!    the boundary conditions (`isBCOwner`, set by `ReadBCFromToml`), it
!    deallocates each boundary condition too. Otherwise it only
!    nullifies the pointers, because another field owns them.
! 4. It deallocates the DOF object, the DOF data, the vector of values
!    and the work arrays.
!
! After the call, `obj%IsInitiated()` is false and `obj%Size()` is zero.
!
! Changes:
!   - 2026-12-22: It frees the boundary conditions that the field owns.
!     Before, it only nullified the pointers, so the boundary
!     conditions read from toml leaked.
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/Initiate_test_1.F90)
!   shows `DEALLOCATE` after `Initiate`
! - [test 1](|classes|AbstractNodeField/examples/GetMaxTotalNodeNumForBC_test_1.F90)
!   frees the boundary conditions read from toml
!
! See also: [[obj_Initiate1]]

INTERFACE AbstractNodeFieldDeallocate
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! node field
  END SUBROUTINE obj_Deallocate
END INTERFACE AbstractNodeFieldDeallocate

!----------------------------------------------------------------------------
!                                                           Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-26
! summary: Display the content of a node field
!
! Prints the content of the field after the message `msg`.
!
! 1. It prints `msg` and the initiation state of the field.
! 2. If the field is not initiated, it stops here.
! 3. Otherwise it prints the data of `AbstractField_`.
! 4. It prints which FEDOF pointers, boundary conditions and work arrays
!    exist, and their sizes.
! 5. It prints the DOF object, the DOF data and the values.
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/Display_test_1.F90)

INTERFACE AbstractNodeFieldDisplay
  MODULE SUBROUTINE obj_Display(obj, msg, unitNo)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! node field
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before the content
    INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
    !! unit number, default is stdout
  END SUBROUTINE obj_Display
END INTERFACE AbstractNodeFieldDisplay

!----------------------------------------------------------------------------
!                                                    GetStorageFMT@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-07
! summary: Returns the storage format of a node field
!
! Returns the storage format of the field, `obj%dof_storageFMT`. The
! default is `TypeFieldOpt%storageFormatDOF`. In this format the field
! groups the values by physical variable and component.
!
! This routine implements the deferred method `GetStorageFMT` of
! `AbstractField_`.
!
! Returns:
!   ans : INTEGER(I4B) - storage format
!
! Changes:
!   - 2026-12-20: Returns the stored format instead of a constant.
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/SetParam_test_1.F90)
!
! See also: [[obj_GetPhysicalNames]]

INTERFACE
  MODULE FUNCTION obj_GetStorageFMT(obj) RESULT(ans)
    CLASS(AbstractNodeField_), INTENT(IN) :: obj
    !! node field
    INTEGER(I4B) :: ans
    !! storage format
  END FUNCTION obj_GetStorageFMT
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetPointer@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-20
! summary: Pointer to the vector of values
!
! Returns a pointer to the vector that stores the values of `obj`.
! Changing `ans` changes the field.
!
! @note
! This function works with the `NATIVE_SERIAL` engine. The caller
! must give `obj` the `TARGET` attribute.
! @endnote
!
! Returns:
!   ans : REAL(DFP), POINTER - vector of values, `SIZE(ans) = obj%Size()`
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/GetPointer_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetPointer(obj) RESULT(ans)
    CLASS(AbstractNodeField_), TARGET, INTENT(IN) :: obj
    !! node field
    REAL(DFP), POINTER :: ans(:)
    !! pointer to the values
  END FUNCTION obj_GetPointer
END INTERFACE

INTERFACE AbstractNodeFieldGetPointer
  MODULE PROCEDURE obj_GetPointer
END INTERFACE AbstractNodeFieldGetPointer

!----------------------------------------------------------------------------
!                                                         SetParam@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-10-25
! summary: Set the DOF data of a node field
!
! Copies each present argument into the matching component of `obj`.
! Absent arguments leave their components unchanged.
!
! The routine does not change the DOF object `obj%dof` or the vector of
! values `obj%realVec`. It does not check the sizes of the arrays.
!
! @note
! `dof_names_char` keeps the first character of each name and drops
! the rest.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/SetParam_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetParam(obj, dof_tPhysicalVars, dof_storageFMT, &
                                 dof_spaceCompo, dof_timeCompo, dof_tNodes, &
                                 dof_names_char, tSize)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! node field
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dof_tPhysicalVars
    !! total number of physical variables
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dof_storageFMT
    !! storage format of the DOF data
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dof_spaceCompo(:)
    !! space components of each physical variable
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dof_timeCompo(:)
    !! time components of each physical variable
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dof_tNodes(:)
    !! total number of nodes in each physical variable
    CHARACTER(*), INTENT(IN), OPTIONAL :: dof_names_char(:)
    !! names of the physical variables, the first character counts
    INTEGER(I4B), INTENT(IN), OPTIONAL :: tSize
    !! total size of the field
  END SUBROUTINE obj_SetParam
END INTERFACE

INTERFACE AbstractNodeFieldSetParam
  MODULE PROCEDURE obj_SetParam
END INTERFACE AbstractNodeFieldSetParam

!----------------------------------------------------------------------------
!                                                       SetLocal_n@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-11
! summary: Set the local size of a node field
!
! Sets the local size `obj%local_n` of the node field.
! This is the number of entries of `obj` on this process.
!
! [[obj_Initiate2]] sets it to `tSize` when it is zero.
! For a scalar field, `SIZE` returns `local_n`.
! This routine does not change the vector of values or `global_n`.
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/SetLocal_n_test_1.F90)
!   also sets `global_n`
!
! See also: [[obj_SetGlobal_n]]

INTERFACE
  MODULE SUBROUTINE obj_SetLocal_n(obj, local_n)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! node field
    INTEGER(I4B), INTENT(IN) :: local_n
    !! local size
  END SUBROUTINE obj_SetLocal_n
END INTERFACE

!----------------------------------------------------------------------------
!                                                      SetGlobal_n@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-11
! summary: Set the global size of a node field
!
! Sets the global size `obj%global_n` of the node field.
! This is the number of entries of `obj` on all processes.
!
! [[obj_Initiate2]] sets it to `tSize` when it is zero.
! This routine does not change the vector of values or `local_n`.
!
! See also: [[obj_SetLocal_n]]

INTERFACE
  MODULE SUBROUTINE obj_SetGlobal_n(obj, global_n)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! node field
    INTEGER(I4B), INTENT(IN) :: global_n
    !! global size
  END SUBROUTINE obj_SetGlobal_n
END INTERFACE

!----------------------------------------------------------------------------
!                                                      SetFromHDF5@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-11
! summary: Set the values from an HDF5 file
!
! Reads the vector of values of `obj` from an HDF5 file.
! The dataset is `group/RealVectorR0/realVec`, written by [[obj_Export]].
! The other data of `obj` stay unchanged.
!
! In debug mode, the routine raises an error in these cases.
!
! 1. `hdf5` is not initiated.
! 2. `hdf5` is not open.
! 3. `hdf5` has no read access.
! 4. The dataset does not exist.
!
! Without debug mode, the routine skips a missing dataset.
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/SetFromHDF5_test_1.F90)
!
! See also: [[obj_Import]], [[obj_Export]]

INTERFACE
  MODULE SUBROUTINE obj_SetFromHDF5(obj, hdf5, group)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! node field
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file
    CHARACTER(*), INTENT(IN) :: group
    !! group in the HDF5 file
  END SUBROUTINE obj_SetFromHDF5
END INTERFACE

!----------------------------------------------------------------------------
!                                                        SetSingle@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-28
! summary: Set a single value
!
! Sets the value with index `indx` to `scale * VALUE`.
!
! If `addContribution` is true, it adds `scale * VALUE` to the current
! value instead.
! The default of `scale` is 1.
! The default of `addContribution` is false.
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/SetSingle_test_1.F90)
!
! See also: [[obj_GetSingle]], [[obj_SetAll]], [[obj_SetMultiple1]]

INTERFACE
  MODULE SUBROUTINE obj_SetSingle(obj, indx, VALUE, scale, addContribution)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! node field
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the value
    REAL(DFP), INTENT(IN) :: VALUE
    !! value to set or add
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! scale factor of `VALUE`, default is 1
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! if true, add to the current value; default is false (set)
  END SUBROUTINE obj_SetSingle
END INTERFACE

INTERFACE AbstractNodeFieldSetSingle
  MODULE PROCEDURE obj_SetSingle
END INTERFACE AbstractNodeFieldSetSingle

!----------------------------------------------------------------------------
!                                                           SetAll@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-03
! summary: Set all the values
!
! Sets every value of the field to `scale * VALUE`.
!
! If `addContribution` is true, it adds `scale * VALUE` to the current
! values instead.
! The default of `scale` is 1.
! The default of `addContribution` is false.
!
! See also: [[obj_SetSingle]], [[obj_SetMultiple4]]

INTERFACE
  MODULE SUBROUTINE obj_SetAll(obj, VALUE, scale, addContribution)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! node field
    REAL(DFP), INTENT(IN) :: VALUE
    !! value to set or add
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! scale factor of `VALUE`, default is 1
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! if true, add to the current values; default is false (set)
  END SUBROUTINE obj_SetAll
END INTERFACE

!----------------------------------------------------------------------------
!                                                        SetRandom@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-24
! summary: Set all the values to random numbers
!
! Sets every value of the field to a random number in `[lower, upper)`.
! The default range is `[0, 1)`.
! It is useful for tests and demonstrations.
!
! The numbers come from the intrinsic `RANDOM_NUMBER`.
! To get the same values again, set the seed with `RANDOM_SEED` before
! the call.
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/SetRandom_test_1.F90)
! - [test 2](|classes|VectorFieldLis/examples/SetRandom_test_1.F90)
!   with a LIS field
!
! See also: [[obj_SetAll]], [[obj_SetMultiple2]]

INTERFACE
  MODULE SUBROUTINE obj_SetRandom(obj, lower, upper)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! node field
    REAL(DFP), INTENT(IN), OPTIONAL :: lower
    !! lower end of the range, default is 0
    REAL(DFP), INTENT(IN), OPTIONAL :: upper
    !! upper end of the range, default is 1
  END SUBROUTINE obj_SetRandom
END INTERFACE

!----------------------------------------------------------------------------
!                                                      SetMultiple@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-28
! summary: Set multiple values by indices
!
! Sets the values with indices `indx(i)` from `VALUE(i)`.
! Without `addContribution`, the value becomes `scale * VALUE(i)`.
!
! If `addContribution` is true, it adds `scale * VALUE(i)` to the
! current value instead.
! The default of `scale` is 1.
!
! `SetMultiple` also works on a range `istart:iend:stride`.
! See [[obj_SetMultiple2]] and [[obj_SetMultiple4]].
! It can read from a range of `VALUE` too.
! See [[obj_SetMultiple3]] and [[obj_SetMultiple5]].
!
! Changes:
!   - 2026-10-29: without `addContribution`, the routine applies `scale`
!     (`obj = scale * VALUE`), as in `SetSingle` and `SetAll`;
!     before, `scale` was not used
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/SetMultiple_test_1.F90)
! - [test 2](|classes|AbstractNodeField/examples/SetMultiple_test_2.F90)
!   with `scale`
!
! See also: [[obj_GetMultiple1]], [[obj_SetSingle]]

INTERFACE
  MODULE SUBROUTINE obj_SetMultiple1(obj, indx, VALUE, scale, addContribution)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! node field
    INTEGER(I4B), INTENT(IN) :: indx(:)
    !! indices of the values to set, `SIZE(indx) = SIZE(VALUE)`
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values to set or add
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! scale
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! add or set
  END SUBROUTINE obj_SetMultiple1
END INTERFACE

!----------------------------------------------------------------------------
!                                                      SetMultiple@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-28
! summary: Set multiple values in a range
!
! Sets the values with indices `istart:iend:stride` from `VALUE`, in
! order.
! Without `addContribution`, the values become `scale * VALUE`.
!
! If `addContribution` is true, it adds `scale * VALUE` to the current
! values instead.
! The default of `scale` is 1.
!
! Changes:
!   - 2026-10-29: without `addContribution`, the routine applies `scale`
!     (`obj = scale * VALUE`), as in `SetSingle` and `SetAll`;
!     before, `scale` was not used
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/SetMultiple_test_1.F90)
! - [test 2](|classes|AbstractNodeField/examples/SetMultiple_test_2.F90)
!   with `scale`
!
! See also: [[obj_SetMultiple1]]

INTERFACE
  MODULE SUBROUTINE obj_SetMultiple2(obj, istart, iend, stride, VALUE, &
                                     scale, addContribution)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! node field
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! range of the indices of `obj`
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values to set or add, in the order of the range
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! scale
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! add or set
  END SUBROUTINE obj_SetMultiple2
END INTERFACE

!----------------------------------------------------------------------------
!                                                      SetMultiple@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-02
! summary: Set multiple values in a range from a range of VALUE
!
! Sets the range `istart:iend:stride` of `obj` from a range of `VALUE`.
! The range of `VALUE` is `istart_value:iend_value:stride_value`.
! The range of `obj` decides the number of values it uses.
!
! Without `addContribution`, the values become `scale * VALUE`.
! If `addContribution` is true, it adds `scale * VALUE` to the current
! values instead.
! The default of `scale` is 1.
!
! Changes:
!   - 2026-10-29: without `addContribution`, the routine applies `scale`
!     (`obj = scale * VALUE`), as in `SetSingle` and `SetAll`;
!     before, `scale` was not used
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/SetMultiple_test_1.F90)
! - [test 2](|classes|AbstractNodeField/examples/SetMultiple_test_2.F90)
!   with `scale`
!
! See also: [[obj_SetMultiple1]]

INTERFACE
  MODULE SUBROUTINE obj_SetMultiple3(obj, istart, iend, stride, VALUE, &
                                     istart_value, iend_value, stride_value, &
                                     scale, addContribution)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! node field
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! range of the indices of `obj`
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values to set or add
    INTEGER(I4B), INTENT(IN) :: istart_value, iend_value, stride_value
    !! range of the indices of `VALUE`
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! scale
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! add or set
  END SUBROUTINE obj_SetMultiple3
END INTERFACE

!----------------------------------------------------------------------------
!                                                      SetMultiple@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-28
! summary: Set multiple values in a range to one value
!
! Sets the values with indices `istart:iend:stride` to one value.
! Without `addContribution`, each value becomes `scale * VALUE`.
!
! If `addContribution` is true, it adds `scale * VALUE` to each value
! instead.
! The default of `scale` is 1.
!
! Changes:
!   - 2026-10-29: without `addContribution`, the routine applies `scale`
!     (`obj = scale * VALUE`), as in `SetSingle` and `SetAll`;
!     before, `scale` was not used
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/SetMultiple_test_1.F90)
! - [test 2](|classes|AbstractNodeField/examples/SetMultiple_test_2.F90)
!   with `scale`
!
! See also: [[obj_SetMultiple1]]

INTERFACE
  MODULE SUBROUTINE obj_SetMultiple4(obj, istart, iend, stride, VALUE, &
                                     scale, addContribution)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! node field
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! range of the indices of `obj`
    REAL(DFP), INTENT(IN) :: VALUE
    !! value to set or add
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! scale
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! add or set
  END SUBROUTINE obj_SetMultiple4
END INTERFACE

!----------------------------------------------------------------------------
!                                                      SetMultiple@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: Set multiple values in a range from a range of another field
!
! Sets the range `istart:iend:stride` of `obj` from a range of the node
! field `VALUE`.
! The range of `VALUE` is `istart_value:iend_value:stride_value`.
! The range of `obj` decides the number of values it uses.
!
! Without `addContribution`, the values become `scale * VALUE`.
! If `addContribution` is true, it adds `scale * VALUE` to the current
! values instead.
! The default of `scale` is 1.
!
! The method needs no temporary array.
! An engine that does not store its values in `realVec` must override
! this method.
! `LIS` is an example of such an engine.
!
! @note
! `obj` and `VALUE` can be the same field.
! The two ranges must not overlap.
! @endnote
!
! Examples
!
! - [test 3](|classes|AbstractNodeField/examples/SetMultiple_test_3.F90)
!
! See also: [[obj_SetMultiple3]], [[obj_GetMultiple4]]

INTERFACE
  MODULE SUBROUTINE obj_SetMultiple5(obj, istart, iend, stride, VALUE, &
                                     istart_value, iend_value, stride_value, &
                                     scale, addContribution)
    CLASS(AbstractNodeField_), TARGET, INTENT(INOUT) :: obj
    !! node field
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! range of obj
    CLASS(AbstractNodeField_), TARGET, INTENT(INOUT) :: VALUE
    !! node field that supplies the values
    INTEGER(I4B), INTENT(IN) :: istart_value, iend_value, stride_value
    !! range of `VALUE`
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! scale, default is 1
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! add or replace, default is replace
  END SUBROUTINE obj_SetMultiple5
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetMultiple@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-28
! summary: Get multiple values by indices
!
! Copies the values at the indices `indx` into `VALUE`.
! The entry `VALUE(i)` holds the value at index `indx(i)`.
! The routine sets `tsize` to `SIZE(indx)`.
!
! See also: [[obj_SetMultiple1]] (contains an example)

INTERFACE
  MODULE SUBROUTINE obj_GetMultiple1(obj, indx, VALUE, tsize)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! node field
    INTEGER(I4B), INTENT(IN) :: indx(:)
    !! indices of the values to read
    REAL(DFP), INTENT(OUT) :: VALUE(:)
    !! values read from the field, `SIZE(VALUE) >= SIZE(indx)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `VALUE`
  END SUBROUTINE obj_GetMultiple1
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetMultiple@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-28
! summary: Get multiple values in a range
!
! Copies the values at the indices `istart:iend:stride` into `VALUE`.
! The routine writes them to `VALUE(1:tsize)`.
! Here `tsize` is the number of indices in the range.
!
! See also: [[obj_SetMultiple1]] (contains an example)

INTERFACE
  MODULE SUBROUTINE obj_GetMultiple2(obj, istart, iend, stride, VALUE, tsize)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! node field
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! range of indices to read, from `istart` to `iend` with step `stride`
    REAL(DFP), INTENT(OUT) :: VALUE(:)
    !! values read from the field, `SIZE(VALUE) >= tsize`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `VALUE`
  END SUBROUTINE obj_GetMultiple2
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetMultiple@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-02
! summary: Get multiple values in a range into a range of VALUE
!
! Copies the values at the indices `istart:iend:stride` of the field
! into a range of `VALUE`.
! The range of `VALUE` starts at `istart_value` and has step
! `stride_value`.
! Here `tsize` is the number of indices in the range of the field.
!
! The routine does not change the other entries of `VALUE`.
!
! Changes:
!   - 2026-11-18: `VALUE` is `INTENT(INOUT)`, it was `INTENT(OUT)`.
!     The entries outside the range keep their values (#620).
!
! See also: [[obj_SetMultiple1]] (contains an example)

INTERFACE
  MODULE SUBROUTINE obj_GetMultiple3(obj, istart, iend, stride, VALUE, &
                                     istart_value, iend_value, stride_value, &
                                     tsize)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! node field
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! range of indices to read, from `istart` to `iend` with step `stride`
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! array that receives the values
    INTEGER(I4B), INTENT(IN) :: istart_value, iend_value, stride_value
    !! range of `VALUE` to write, with step `stride_value`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `VALUE`
  END SUBROUTINE obj_GetMultiple3
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetMultiple@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-14
! summary: Scale values in a range and set or add them to VALUE
!
! Copies the values at the indices `istart:iend:stride` of the field
! into a range of `VALUE`, after multiplying them by `scale`.
! The range of `VALUE` starts at `istart_value` and has step
! `stride_value`.
!
! If `addContribution` is true, the routine adds the scaled values to
! the current entries of `VALUE`.
! Otherwise it replaces those entries.
!
! The routine does not change the other entries of `VALUE`.
! The number of values follows from the range of the field.
!
! [[obj_SetMultiple5]] uses this routine to copy a range of one field
! into another field without a temporary array.
!
! Examples
!
! - [test 3](|classes|AbstractNodeField/examples/SetMultiple_test_3.F90)
!
! See also: [[obj_GetMultiple3]], [[obj_SetMultiple5]]

INTERFACE
  MODULE SUBROUTINE obj_GetMultiple4(obj, istart, iend, stride, VALUE, &
                                     istart_value, iend_value, stride_value, &
                                     scale, addContribution)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! node field
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! range of indices to read, from `istart` to `iend` with step `stride`
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! array that receives the scaled values
    INTEGER(I4B), INTENT(IN) :: istart_value, iend_value, stride_value
    !! range of `VALUE` to write, with step `stride_value`
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! factor applied to the values, default is 1
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! if true, add to `VALUE`; if false, replace it; default is false
  END SUBROUTINE obj_GetMultiple4
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetSingle@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-28
! summary: Get a single value
!
! Returns the value at the index `indx` in `VALUE`.
!
! See also: [[obj_SetSingle]] (contains an example)

INTERFACE
  MODULE SUBROUTINE obj_GetSingle(obj, indx, VALUE)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! node field
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the value
    REAL(DFP), INTENT(OUT) :: VALUE
    !! value at the index `indx`
  END SUBROUTINE obj_GetSingle
END INTERFACE

INTERFACE AbstractNodeFieldGetSingle
  MODULE PROCEDURE obj_GetSingle
END INTERFACE AbstractNodeFieldGetSingle

!----------------------------------------------------------------------------
!                                                    GetFEVariable@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-28
! summary: Get the values of nodes in an FEVariable
!
! Child classes must provide this method.
! In `AbstractNodeField_` it does nothing.
! A debug build raises an error when you call it.
!
! See also: [[ScalarField_:obj_GetFeVariable]]

INTERFACE
  MODULE SUBROUTINE obj_GetFeVariable(obj, globalNode, islocal, VALUE, ivar)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! abstract node field
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! global or local node numbers
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! if true, `globalNode` holds local node numbers
    TYPE(FEVariable_), INTENT(INOUT) :: VALUE
    !! variable that receives the nodal values
    INTEGER(I4B), INTENT(IN), OPTIONAL :: ivar
    !! physical variable number
  END SUBROUTINE obj_GetFeVariable
END INTERFACE

INTERFACE AbstractNodeFieldGetFEVariable
  MODULE PROCEDURE obj_GetFeVariable
END INTERFACE AbstractNodeFieldGetFEVariable

!----------------------------------------------------------------------------
!                                                 GetPhysicalNames@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-22
! summary: Returns the names of the physical variables
!
! Returns the name of each physical variable in `ans`.
! Each name is one character, and `ans(i)` is the name of variable `i`.
!
! In a debug build the routine raises an error in two cases.
! The names may be missing.
! Or `SIZE(ans)` may differ from the number of physical variables.
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/GetPhysicalNames_test_1.F90)
!
! See also: [[obj_GetTotalPhysicalVars]], [[obj_GetSpaceCompo]],
! [[obj_GetTimeCompo]]

INTERFACE
  MODULE SUBROUTINE obj_GetPhysicalNames(obj, ans)
    CLASS(AbstractNodeField_), INTENT(IN) :: obj
    !! node field
    CHARACTER(1), INTENT(INOUT) :: ans(:)
    !! names of physical variables
  END SUBROUTINE obj_GetPhysicalNames
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetTotalPhysicalVars@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-10-03
! summary: Returns the number of physical variables
!
! Returns the number of physical variables of the field.
!
! In a debug build the routine raises an error in two cases.
! The names of the variables may be missing.
! Or the number of names may differ from the stored number of variables.
!
! Returns:
!   ans : INTEGER(I4B) - number of physical variables
!
! See also: [[obj_GetPhysicalNames]] (contains an example)

INTERFACE
  MODULE FUNCTION obj_GetTotalPhysicalVars(obj) RESULT(ans)
    CLASS(AbstractNodeField_), INTENT(IN) :: obj
    !! node field
    INTEGER(I4B) :: ans
    !! number of physical variables
  END FUNCTION obj_GetTotalPhysicalVars
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GetSpaceCompo@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-22
! summary: Returns the space components of the physical variables
!
! Returns the number of space components of each physical variable.
! The result has one entry for each variable.
!
! In a debug build the routine raises an error in two cases.
! The space components may be missing.
! Or their number may differ from `tPhysicalVars`.
!
! Returns:
!   ans : INTEGER(I4B) - space components, `SIZE(ans) = tPhysicalVars`
!
! See also: [[obj_GetPhysicalNames]] (contains an example)

INTERFACE
  MODULE FUNCTION obj_GetSpaceCompo(obj, tPhysicalVars) RESULT(ans)
    CLASS(AbstractNodeField_), INTENT(IN) :: obj
    !! node field
    INTEGER(I4B), INTENT(IN) :: tPhysicalVars
    !! number of physical variables
    !! Get it from `GetTotalPhysicalVars`
    INTEGER(I4B) :: ans(tPhysicalVars)
    !! space components
  END FUNCTION obj_GetSpaceCompo
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetTimeCompo@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-22
! summary: Returns the time components of the physical variables
!
! Returns the number of time components of each physical variable.
! The result has one entry for each variable.
!
! In a debug build the routine raises an error in two cases.
! The time components may be missing.
! Or their number may differ from `tPhysicalVars`.
!
! Returns:
!   ans : INTEGER(I4B) - time components, `SIZE(ans) = tPhysicalVars`
!
! See also: [[obj_GetPhysicalNames]] (contains an example)

INTERFACE
  MODULE FUNCTION obj_GetTimeCompo(obj, tPhysicalVars) RESULT(ans)
    CLASS(AbstractNodeField_), INTENT(IN) :: obj
    !! node field
    INTEGER(I4B), INTENT(IN) :: tPhysicalVars
    !! number of physical variables
    !! Get it from `GetTotalPhysicalVars`
    INTEGER(I4B) :: ans(tPhysicalVars)
    !! time components
  END FUNCTION obj_GetTimeCompo
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Size@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-25
! summary: Returns the number of values of a node field
!
! Returns the total number of values of the field.
! This counts all components at all nodes.
!
! Returns:
!   ans : INTEGER(I4B) - number of values, `obj%tSize`
!
! See also: [[obj_GetPhysicalNames]]

INTERFACE
  MODULE FUNCTION obj_Size(obj, dims) RESULT(ans)
    CLASS(AbstractNodeField_), INTENT(IN) :: obj
    !! node field
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dims
    !! not used
    INTEGER(I4B) :: ans
    !! number of values
  END FUNCTION obj_Size
END INTERFACE

!----------------------------------------------------------------------------
!                                                            AXPY@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-17
! summary: obj = obj + scale * x
!
! Adds the scaled node field `x` to `obj`.
! The fields `obj` and `x` must have the same size.
!
! @note
! In debug mode, the routine raises an error when `x` uses another
! engine than `obj`.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/AXPY_test_1.F90)
!   covers [[obj_AXPY1]], [[obj_AXPY2]] and [[obj_AXPY3]]
!
! See also: [[obj_AXPY2]], [[obj_AXPY3]], [[obj_SCAL]]

INTERFACE
  MODULE SUBROUTINE obj_AXPY1(obj, x, scale)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! node field, updated in place
    CLASS(AbstractNodeField_), INTENT(INOUT) :: x
    !! node field to add
    REAL(DFP), INTENT(IN) :: scale
    !! factor that multiplies `x`
  END SUBROUTINE obj_AXPY1
END INTERFACE

!----------------------------------------------------------------------------
!                                                            AXPY@BlasMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2023-12-29
! summary: obj = obj + a1 * x1 + a2 * x2
!
! Adds two scaled node fields to `obj`.
! The fields `obj`, `x1` and `x2` must have the same size.
!
! @note
! In debug mode, the routine raises an error when `x1` or `x2` uses
! another engine than `obj`.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/AXPY_test_1.F90)
!
! See also: [[obj_AXPY1]], [[obj_AXPY3]]

INTERFACE
  MODULE SUBROUTINE obj_AXPY2(obj, x1, x2, a1, a2)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! node field, updated in place
    CLASS(AbstractNodeField_), INTENT(INOUT) :: x1
    !! first node field
    CLASS(AbstractNodeField_), INTENT(INOUT) :: x2
    !! second node field
    REAL(DFP), INTENT(IN) :: a1
    !! factor that multiplies `x1`
    REAL(DFP), INTENT(IN) :: a2
    !! factor that multiplies `x2`
  END SUBROUTINE obj_AXPY2
END INTERFACE

!----------------------------------------------------------------------------
!                                                            AXPY@BlasMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2023-12-29
! summary: obj = obj + a1 * x1 + a2 * x2 + a3 * x3
!
! Adds three scaled node fields to `obj`.
! The fields `obj`, `x1`, `x2` and `x3` must have the same size.
!
! @note
! In debug mode, the routine raises an error when `x1`, `x2` or `x3`
! uses another engine than `obj`.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/AXPY_test_1.F90)
!
! See also: [[obj_AXPY1]], [[obj_AXPY2]]

INTERFACE
  MODULE SUBROUTINE obj_AXPY3(obj, x1, x2, x3, a1, a2, a3)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! node field, updated in place
    CLASS(AbstractNodeField_), INTENT(INOUT) :: x1
    !! first node field
    CLASS(AbstractNodeField_), INTENT(INOUT) :: x2
    !! second node field
    CLASS(AbstractNodeField_), INTENT(INOUT) :: x3
    !! third node field
    REAL(DFP), INTENT(IN) :: a1
    !! factor that multiplies `x1`
    REAL(DFP), INTENT(IN) :: a2
    !! factor that multiplies `x2`
    REAL(DFP), INTENT(IN) :: a3
    !! factor that multiplies `x3`
  END SUBROUTINE obj_AXPY3
END INTERFACE

!----------------------------------------------------------------------------
!                                                            SCAL@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-17
! summary: obj = scale * obj
!
! Multiplies every value of the field by `scale`.
! This covers all components at all nodes.
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/SCAL_test_1.F90)
!
! See also: [[obj_AXPY1]]

INTERFACE
  MODULE SUBROUTINE obj_SCAL(obj, scale)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! node field, scaled in place
    REAL(DFP), INTENT(IN) :: scale
    !! factor that multiplies the values
  END SUBROUTINE obj_SCAL
END INTERFACE

!----------------------------------------------------------------------------
!                                                            COPY@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-17
! summary: Copies the values of a node field, obj = obj2
!
! Copies the values of `obj2` into `obj`.
! The routine copies the values and nothing else.
! `obj2` stays unchanged.
!
! Both fields must have the same size and the same engine.
! To copy a field of another engine, use `Set(VALUE=obj2)`.
!
! @note
! In debug mode, the routine raises an error when the engines differ.
! @endnote
!
! Changes:
!   - 2026-11-15: debug check of the engine of obj2 (#617)
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/COPY_test_1.F90)
!
! See also: [[obj_Swap]], [[obj_Initiate1]]

INTERFACE
  MODULE SUBROUTINE obj_Copy(obj, obj2)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! node field, receives the values
    CLASS(AbstractNodeField_), INTENT(IN) :: obj2
    !! node field to copy from, same size and engine as `obj`
  END SUBROUTINE obj_Copy
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Swap@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Swaps the values of two node fields, obj <=> obj2
!
! Exchanges the nodal values of `obj` and `obj2`.
! All other data of the two fields stay unchanged.
! This includes the name, the `fedof` and the dof data.
!
! Both fields must have the same size and hold values already.
!
! @note
! In debug mode, the routine raises an error when the two fields use
! different engines or have different sizes.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/Swap_test_1.F90)
!
! See also: [[obj_Copy]], [[obj_AXPY1]]

INTERFACE
  MODULE SUBROUTINE obj_Swap(obj, obj2)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! first node field, on return it holds the values of `obj2`
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj2
    !! second node field, on return it holds the values of `obj`
  END SUBROUTINE obj_Swap
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Norm2@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-24
! summary: Returns the Euclidean norm of the values
!
! Returns the square root of the sum of the squared values.
! It covers all components at all nodes.
!
! Returns:
!   ans : REAL(DFP) - Euclidean norm, `SQRT(SUM(obj**2))`
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/Norm_test_1.F90)
!
! See also: [[obj_Norm]], [[obj_Norm1]], [[obj_Normi]]

INTERFACE
  MODULE FUNCTION obj_Norm2(obj) RESULT(ans)
    CLASS(AbstractNodeField_), INTENT(IN) :: obj
    !! node field
    REAL(DFP) :: ans
    !! Euclidean norm
  END FUNCTION obj_Norm2
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Norm1@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-24
! summary: Returns the sum of absolute values
!
! Returns the sum of the absolute values of the field.
! It covers all components at all nodes.
!
! Returns:
!   ans : REAL(DFP) - sum of absolute values, `SUM(ABS(obj))`
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/Norm_test_1.F90)
!
! See also: [[obj_Norm]], [[obj_Norm2]], [[obj_Normi]]

INTERFACE
  MODULE FUNCTION obj_Norm1(obj) RESULT(ans)
    CLASS(AbstractNodeField_), INTENT(IN) :: obj
    !! node field
    REAL(DFP) :: ans
    !! sum of absolute values
  END FUNCTION obj_Norm1
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Normi@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-24
! summary: Returns the infinity norm of the values
!
! Returns the largest absolute value of the field.
! It covers all components at all nodes.
!
! Returns:
!   ans : REAL(DFP) - largest absolute value, `MAXVAL(ABS(obj))`
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/Norm_test_1.F90)
!
! See also: [[obj_Norm]], [[obj_Norm1]], [[obj_Norm2]]

INTERFACE
  MODULE FUNCTION obj_Normi(obj) RESULT(ans)
    CLASS(AbstractNodeField_), INTENT(IN) :: obj
    !! node field
    REAL(DFP) :: ans
    !! largest absolute value
  END FUNCTION obj_Normi
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Norm@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-24
! summary: Returns the L1, L2 or infinity norm of the values
!
! Returns the norm of the values selected by `normType`.
! The choices are:
!
! - `TypeConvergenceOpt%normL1`, see [[obj_Norm1]]
! - `TypeConvergenceOpt%normL2`, see [[obj_Norm2]]
! - `TypeConvergenceOpt%normInfinity`, see [[obj_Normi]]
!
! For any other value, the routine does not set `ans`. In debug mode,
! it raises an error.
!
! Returns:
!   ans : REAL(DFP) - norm
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/Norm_test_1.F90)
!
! See also: [[obj_Norm1]], [[obj_Norm2]], [[obj_Normi]]

INTERFACE
  MODULE FUNCTION obj_Norm(obj, normType) RESULT(ans)
    CLASS(AbstractNodeField_), INTENT(IN) :: obj
    !! node field
    INTEGER(I4B), INTENT(IN) :: normType
    !! type of the norm, a constant of `TypeConvergenceOpt` in `BaseType`
    REAL(DFP) :: ans
    !! norm
  END FUNCTION obj_Norm
END INTERFACE

!----------------------------------------------------------------------------
!                                                     DOT_PRODUCT@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-27
! summary: Returns the dot product of two node fields
!
! Returns the sum of `obj * obj2` over all the values of the fields.
!
! @note
! `obj` and `obj2` must have the same size and the same engine.
! In debug mode, the routine raises an error if the engines differ.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - dot product
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/DOT_PRODUCT_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_DOT_PRODUCT(obj, obj2) RESULT(ans)
    CLASS(AbstractNodeField_), INTENT(IN) :: obj
    !! node field
    CLASS(AbstractNodeField_), INTENT(IN) :: obj2
    !! other node field
    REAL(DFP) :: ans
    !! dot product
  END FUNCTION obj_DOT_PRODUCT
END INTERFACE

!----------------------------------------------------------------------------
!                                                            PMUL@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-27
! summary: Pointwise product: obj = obj1 * obj2
!
! Sets each value of `obj` to the product of the matching values of
! `obj1` and `obj2`.
!
! @note
! The three fields must have the same size and the same engine.
! In debug mode, the routine raises an error if the engines differ.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/PMUL_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_PMUL(obj, obj1, obj2)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! node field, obj = obj1 * obj2
    CLASS(AbstractNodeField_), INTENT(IN) :: obj1
    !! first node field
    CLASS(AbstractNodeField_), INTENT(IN) :: obj2
    !! second node field
  END SUBROUTINE obj_PMUL
END INTERFACE

!----------------------------------------------------------------------------
!                                                      Reciprocal@BlasMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-27
! summary: obj = 1 / obj
!
! Replaces each value of `obj` by its reciprocal.
!
! @warning
! The values must not be zero. The routine does not check this.
! @endwarning
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/Reciprocal_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Reciprocal(obj)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! node field, obj = 1 / obj
  END SUBROUTINE obj_Reciprocal
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Import@HDFMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-24
! summary: Import a node field from an HDF5 file
!
! Reads a node field from `group` of `hdf5`.
! The file must come from [[obj_Export]].
!
! 1. It reads the data of the abstract field.
! 2. It stores each FEDOF argument that is present in `obj`.
! 3. It reads the DOF data and the values.
!
! Some datasets are optional, such as the boundary data. In debug
! mode, the routine raises an error if one of the other datasets is
! missing.
!
! @note
! The file does not hold the FEDOFs. Pass them as arguments, so that
! `obj` can use them.
! @endnote
!
! Examples
!
! The test of [[obj_Export]] also reads the field back.
!
! - [test 1](|classes|AbstractNodeField/examples/Export_test_1.F90)
!
! See also: [[obj_Export]], [[obj_SetFromHDF5]]

INTERFACE
  MODULE SUBROUTINE obj_Import(obj, hdf5, group, fedof, fedofs, timefedof, &
                               timefedofs, geofedof, geofedofs)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! node field
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file
    CHARACTER(*), INTENT(IN) :: group
    !! group in the HDF5 file
    CLASS(FEDOF_), TARGET, INTENT(IN), OPTIONAL :: fedof, geofedof
    !! FEDOFs of the field and of the geometry
    TYPE(FEDOFPointer_), INTENT(IN), OPTIONAL :: fedofs(:), geofedofs(:)
    !! FEDOFs of the physical variables
    CLASS(TimeFEDOF_), TARGET, INTENT(IN), OPTIONAL :: timefedof
    !! FEDOF in time
    TYPE(TimeFEDOFPointer_), INTENT(IN), OPTIONAL :: timefedofs(:)
    !! FEDOFs in time of the physical variables
  END SUBROUTINE obj_Import
END INTERFACE

INTERFACE AbstractNodeFieldImport
  MODULE PROCEDURE obj_Import
END INTERFACE AbstractNodeFieldImport

!----------------------------------------------------------------------------
!                                                           Export@HDFMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-24
! summary: Export a node field to an HDF5 file
!
! Writes the abstract field data, the DOF data and the values of `obj`
! to `group` of `hdf5`.
! If `obj` is not initiated, the routine does nothing.
!
! Use [[obj_Import]] to read the field back.
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/Export_test_1.F90)
!
! See also: [[obj_Import]]

INTERFACE
  MODULE SUBROUTINE obj_Export(obj, hdf5, group)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! node field
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file
    CHARACTER(*), INTENT(IN) :: group
    !! group in the HDF5 file
  END SUBROUTINE obj_Export
END INTERFACE

INTERFACE AbstractNodeFieldExport
  MODULE PROCEDURE obj_Export
END INTERFACE AbstractNodeFieldExport

!----------------------------------------------------------------------------
!                                       GetVtkUnstructuredGridData@VTKMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu and Vikas Sharma
! date: 2026-10-24
! summary: VTK unstructured grid of Lagrange cells of the field
!
! Returns the points and the cells of the field as a VTK unstructured
! grid. The routine reallocates the arrays to the needed size.
!
! For each active element of the mesh, the routine does these steps.
!
! 1. It gets the cell order \(p\) from the FEDOF.
! 2. It gets the VTK cell type and the node ordering for the element
!    topology and \(p\).
!    A triangle with \(p=2\) gives `VTK_QUADRATIC_TRIANGLE`.
!    A quadrangle with \(p \ge 3\) gives `VTK_LAGRANGE_QUADRILATERAL`.
! 3. It computes the equidistant points of order \(p\) on the
!    reference element.
! 4. It maps these points to the physical element with the shape
!    functions of the geometry FEDOF.
!
! The cells do not share points, so the grid is discontinuous. The
! number of points, `nPoints`, is `fedof%GetSumElemTotalDOF()`.
!
! For a block node field, `ivar` selects the FEDOF `obj%fedofs(ivar)`
! and the geometry FEDOF `obj%geofedofs(ivar)`.
!
! @note
! The sizes of the arrays always come from `obj%fedof`, also when
! `ivar` is present.
! @endnote
!
! The routine raises an error if no VTK cell type exists for the
! topology and order. A triangle with \(p \ge 3\) is an example.
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/GetVtkUnstructuredGridData_test_1.F90)
!
! See also: [[obj_GetVtkUnstructuredGridData2]],
! [[VtkHDF5File_:obj_WriteUnstructuredGrid]],
! [[ScalarField_:obj_GetVtkUnstructuredValue1]]

INTERFACE
  MODULE SUBROUTINE obj_GetVtkUnstructuredGridData1(obj, points, &
                                                    connectivity, offsets, &
                                                    types, ivar)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! AbstractNodeField obj
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: points(:, :)
    !! coordinates of points, shape `(3, nPoints)`
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: connectivity(:)
    !! zero based point ids of cells
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: offsets(:)
    !! offsets of cells in `connectivity`.
    !! `SIZE(offsets)` is `nCells + 1` and `offsets(1)` is 0.
    INTEGER(INT8), ALLOCATABLE, INTENT(INOUT) :: types(:)
    !! VTK cell types, `SIZE(types)` is `nCells`
    INTEGER(I4B), INTENT(IN), OPTIONAL :: ivar
    !! physical variable, needed for a block node field
  END SUBROUTINE obj_GetVtkUnstructuredGridData1
END INTERFACE

!----------------------------------------------------------------------------
!                                       GetVtkUnstructuredGridData@VTKMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu and Vikas Sharma
! date: 2026-10-24
! summary: VTK unstructured grid of Lagrange cells, without allocation
!
! Works like [[obj_GetVtkUnstructuredGridData1]], but the caller
! provides all the arrays, so the routine allocates nothing.
! The caller also provides the work arrays `refElemCoord`, `xij`,
! `elemCoord` and `vtkindx`.
!
! The arrays must be large enough. The routine returns the used sizes
! in `points_nrow`, `points_ncol`, `con_tsize`, `offsets_tsize` and
! `types_tsize`.
!
! Examples
!
! The test of [[obj_GetVtkUnstructuredGridData1]] shows the grid data.
!
! - [test 1](|classes|AbstractNodeField/examples/GetVtkUnstructuredGridData_test_1.F90)
!
! See also: [[obj_GetVtkUnstructuredGridData1]]

INTERFACE
  MODULE SUBROUTINE obj_GetVtkUnstructuredGridData2(obj, points, &
                                                    connectivity, offsets, &
                                                    types, refElemCoord, &
                                                    xij, elemCoord, vtkindx, &
                                                    points_nrow, &
                                                    points_ncol, con_tsize, &
                                                    offsets_tsize, &
                                                    types_tsize, ivar)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! AbstractNodeField obj
    REAL(DFP), INTENT(INOUT) :: points(:, :)
    !! coordinates of points, shape `(3, nPoints)`.
    !! `nPoints` is `fedof%GetSumElemTotalDOF()`.
    !! `SIZE(points, 2)` must be at least `nPoints`.
    INTEGER(I4B), INTENT(INOUT) :: connectivity(:)
    !! zero based point ids of cells.
    !! The size comes from `fedof%GetSumElemTotalDOF()`.
    INTEGER(I4B), INTENT(INOUT) :: offsets(:)
    !! offsets of cells in `connectivity`.
    !! `SIZE(offsets)` must be at least `nCells + 1`.
    INTEGER(INT8), INTENT(INOUT) :: types(:)
    !! VTK cell types.
    !! `SIZE(types)` must be at least `nCells`.
    REAL(DFP), INTENT(INOUT) :: refElemCoord(:, :)
    !! work array for the nodal coordinates of the reference element.
    !! The size must be at least `(3, maxNNE)`.
    REAL(DFP), INTENT(INOUT) :: xij(:, :)
    !! work array for the nodal coordinates of the interpolation points.
    !! The size must be at least `(4, maxCon)`.
    REAL(DFP), INTENT(INOUT) :: elemCoord(:, :)
    !! work array for the nodal coordinates of the physical element.
    !! The size must be at least `(3, maxNNE)`.
    INTEGER(I4B), INTENT(INOUT) :: vtkindx(:)
    !! work array, the size must be at least `maxCon`
    INTEGER(I4B), INTENT(OUT) :: points_nrow, points_ncol, &
                                 con_tsize, offsets_tsize, &
                                 types_tsize
    !! `points_nrow` and `points_ncol` give the shape of `points`.
    !! `con_tsize` gives the used size of `connectivity`.
    !! `offsets_tsize` gives the used size of `offsets`.
    !! `types_tsize` gives the used size of `types`.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: ivar
    !! physical variable, needed for a block node field
  END SUBROUTINE obj_GetVtkUnstructuredGridData2
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!----------------------------------------------------------------------------
!                                                   ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-13
! summary: Import a node field from a toml table
!
! Reads the options of a node field from `table` and initiates the
! field.
!
! This method is abstract. Each child class, such as `ScalarField_`,
! implements it. The child reads the options it needs from `table` and
! calls its own `Initiate2`. The other `ImportFromToml` methods of
! `AbstractNodeField_` call this method.
!
! An object is empty when you have not initiated it yet.
! If `fedof` or `geofedof` is empty, the method initiates it from the
! table. It needs `dom` for this.
!
! If `timefedof` is present and empty, the method also initiates it
! from the table. Space-time fields need this.
!
! See also: [[obj_ReadOptsFromToml1]], [[obj_ReadFEDOFFromToml1]],
! [[obj_ReadBCFromToml]]

ABSTRACT INTERFACE
  SUBROUTINE obj_ImportFromToml1(obj, table, fedof, geofedof, timefedof, &
                                 dom)
    IMPORT :: AbstractNodeField_, toml_table, FEDOF_, TimeFEDOF_, &
      AbstractDomain_
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! node field
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table of the field
    CLASS(FEDOF_), TARGET, INTENT(INOUT) :: fedof, geofedof
    !! FEDOF of the field and of its geometry.
    !! The method initiates an empty object from `table`.
    CLASS(TimeFEDOF_), TARGET, OPTIONAL, INTENT(INOUT) :: timefedof
    !! time FEDOF, which space-time fields need.
    !! The method initiates it from `table` if it is present and
    !! empty. An initiated one stays unchanged.
    CLASS(AbstractDomain_), OPTIONAL, TARGET, INTENT(IN) :: dom
    !! domain of the field.
    !! The method needs it when `fedof` or `geofedof` is empty.
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                               ReadOptsFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-15
! summary: Read the options of a node field from a toml table
!
! Reads the keys `name`, `engine`, `fieldType`, `spaceCompo` and
! `timeCompo` from `table`.
! The child classes call this routine in their `ImportFromToml1`,
! before they call their own `Initiate2`.
!
! If `spaceCompo` is not in the table, the routine returns 1 and sets
! `isSpaceCompo` to false. The same holds for `timeCompo` and
! `isTimeCompo`.
!
! If `spaceCompo` or `timeCompo` is a vector in the table, the routine
! returns its first entry and ignores the rest.
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/ReadOptsFromToml_test_1.F90)
!
! See also: [[obj_ReadFEDOFFromToml1]], [[obj_ReadBCFromToml]],
! [[VectorField_:obj_ImportFromToml1]]

INTERFACE AbstractNodeFieldReadOptsFromToml
  MODULE SUBROUTINE obj_ReadOptsFromToml1(table, name, engine, fieldType, &
                                          spaceCompo, isSpaceCompo, &
                                          timeCompo, isTimeCompo)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table of the field
    CHARACTER(:), ALLOCATABLE, INTENT(OUT) :: name
    !! name of the field
    CHARACTER(:), ALLOCATABLE, INTENT(OUT) :: engine
    !! name of the engine
    INTEGER(I4B), INTENT(OUT) :: fieldType
    !! field type
    INTEGER(I4B), INTENT(OUT) :: spaceCompo
    !! number of space components, 1 if the key is absent
    LOGICAL(LGT), INTENT(OUT) :: isSpaceCompo
    !! true if the table has the key `spaceCompo`
    INTEGER(I4B), INTENT(OUT) :: timeCompo
    !! number of time components, 1 if the key is absent
    LOGICAL(LGT), INTENT(OUT) :: isTimeCompo
    !! true if the table has the key `timeCompo`
  END SUBROUTINE obj_ReadOptsFromToml1
END INTERFACE AbstractNodeFieldReadOptsFromToml

!----------------------------------------------------------------------------
!                                                ReadOptsFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Read the options of a block node field from a toml table
!
! Reads the keys `name`, `engine`, `fieldType`, `physicalVarNames`,
! `spaceCompo` and `timeCompo` from `table`.
!
! `physicalVarNames` is an array of strings, one for each physical
! variable. It sets the number of variables.
!
! `spaceCompo` and `timeCompo` are arrays with one entry for each
! variable. A single value is used for all variables. If the key is
! absent, all variables have one component.
!
! Block fields call this routine in their `ImportFromToml1`,
! `ImportFromToml3` and `ImportFromToml5`.
!
! Examples
!
! - [test 1](|classes|BlockNodeField/examples/ImportFromToml_test_1.F90)
!
! See also: [[obj_ReadOptsFromToml1]], [[obj_ReadFEDOFFromToml2]]

INTERFACE AbstractNodeFieldReadOptsFromToml
  MODULE SUBROUTINE obj_ReadOptsFromToml2(table, name, engine, fieldType, &
                                          physicalVarNames, spaceCompo, &
                                          timeCompo)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table of the field
    CHARACTER(:), ALLOCATABLE, INTENT(OUT) :: name
    !! name of the field
    CHARACTER(:), ALLOCATABLE, INTENT(OUT) :: engine
    !! name of the engine
    INTEGER(I4B), INTENT(OUT) :: fieldType
    !! field type
    TYPE(String), ALLOCATABLE, INTENT(INOUT) :: physicalVarNames(:)
    !! names of the physical variables
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: spaceCompo(:)
    !! number of space components of each physical variable
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: timeCompo(:)
    !! number of time components of each physical variable
  END SUBROUTINE obj_ReadOptsFromToml2
END INTERFACE AbstractNodeFieldReadOptsFromToml

!----------------------------------------------------------------------------
!                                              ReadFEDOFFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-15
! summary: Read the FEDOF, GeoFEDOF and TimeFEDOF from a toml table
!
! Initiates `fedof`, `geofedof` and `timefedof` from `table`.
!
! An object is empty when you have not initiated it yet.
!
! 1. If `fedof` is empty, the routine initiates it from `table`.
! 2. If `geofedof` is empty, the routine initiates it from `table`.
! 3. If `timefedof` is present and empty, the routine initiates it
!    from `table`.
!
! An initiated object stays unchanged. The routine needs `dom` when
! `fedof` or `geofedof` is empty.
!
! The child classes call this routine in their `ImportFromToml1`,
! before they call their own `Initiate2`.
!
! See also: [[obj_ReadOptsFromToml1]], [[obj_ReadBCFromToml]],
! [[VectorField_:obj_ImportFromToml1]]

INTERFACE AbstractNodeFieldReadFEDOFFromToml
  MODULE SUBROUTINE obj_ReadFEDOFFromToml1(table, fedof, geofedof, &
                                           timefedof, dom)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table of the field
    CLASS(FEDOF_), TARGET, INTENT(INOUT) :: fedof
    !! FEDOF of the field
    CLASS(FEDOF_), TARGET, INTENT(INOUT) :: geofedof
    !! FEDOF of the geometry
    CLASS(TimeFEDOF_), TARGET, OPTIONAL, INTENT(INOUT) :: timefedof
    !! TimeFEDOF, needed for space-time fields
    CLASS(AbstractDomain_), OPTIONAL, TARGET, INTENT(IN) :: dom
    !! domain, needed when fedof or geofedof is not initiated
  END SUBROUTINE obj_ReadFEDOFFromToml1
END INTERFACE AbstractNodeFieldReadFEDOFFromToml

!----------------------------------------------------------------------------
!                                               ReadFEDOFFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Read the FEDOFs of each physical variable from a toml table
!
! Initiates the entries of `fedof`, `geofedof` and `timefedof` from
! `table`. There is one entry for each name in `physicalVarNames`.
! All variables share the domain `dom`.
!
! The data of a variable are in the subtable that has the name of the
! variable. Inside it, `fedofName`, `geofedofName` and `timefedofName`
! give the names of the tables of the FEDOFs. The defaults are `fedof`,
! `geofedof` and `timefedof`.
!
! If a list is not allocated, the routine allocates it and its entries.
! The caller must free them. An initiated entry stays unchanged.
!
! Examples
!
! - [test 1](|classes|BlockNodeField/examples/ImportFromToml_test_1.F90)
!
! See also: [[obj_ReadFEDOFFromToml1]], [[obj_ReadOptsFromToml2]]

INTERFACE AbstractNodeFieldReadFEDOFFromToml
  MODULE SUBROUTINE obj_ReadFEDOFFromToml2(table, fedof, geofedof, &
                                           timefedof, dom)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table of the field
    TYPE(FEDOFPointer_), ALLOCATABLE, INTENT(INOUT) :: fedof(:)
    !! FEDOF of each physical variable
    TYPE(FEDOFPointer_), ALLOCATABLE, INTENT(INOUT) :: geofedof(:)
    !! FEDOF of the geometry of each physical variable
    TYPE(TimeFEDOFPointer_), OPTIONAL, ALLOCATABLE, INTENT(INOUT) :: &
      timefedof(:)
    !! TimeFEDOF of each physical variable
    CLASS(AbstractDomain_), OPTIONAL, TARGET, INTENT(IN) :: dom
    !! domain, needed when an entry of `fedof` or `geofedof` is not
    !! initiated
  END SUBROUTINE obj_ReadFEDOFFromToml2
END INTERFACE AbstractNodeFieldReadFEDOFFromToml

!----------------------------------------------------------------------------
!                                               ReadFEDOFFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Read the FEDOFs of each physical variable from a toml table
!
! Initiates the entries of `fedof`, `geofedof` and `timefedof` from
! `table`. There is one entry for each name in `physicalVarNames`.
! Each variable has its own domain in `dom`.
!
! The data of a variable are in the subtable that has the name of the
! variable. Inside it, `fedofName`, `geofedofName` and `timefedofName`
! give the names of the tables of the FEDOFs. The defaults are `fedof`,
! `geofedof` and `timefedof`.
!
! If a list is not allocated, the routine allocates it and its entries.
! The caller must free them. An initiated entry stays unchanged.
!
! Examples
!
! - [test 2](|classes|BlockNodeField/examples/ImportFromToml_test_2.F90)
!
! See also: [[obj_ReadFEDOFFromToml1]], [[obj_ReadOptsFromToml2]]

INTERFACE AbstractNodeFieldReadFEDOFFromToml
  MODULE SUBROUTINE obj_ReadFEDOFFromToml3(table, fedof, geofedof, &
                                           timefedof, dom)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table of the field
    TYPE(FEDOFPointer_), ALLOCATABLE, INTENT(INOUT) :: fedof(:)
    !! FEDOF of each physical variable
    TYPE(FEDOFPointer_), ALLOCATABLE, INTENT(INOUT) :: geofedof(:)
    !! FEDOF of the geometry of each physical variable
    TYPE(TimeFEDOFPointer_), OPTIONAL, ALLOCATABLE, INTENT(INOUT) :: &
      timefedof(:)
    !! TimeFEDOF of each physical variable
    TYPE(AbstractDomainPointer_), INTENT(IN) :: dom(:)
    !! domain of each physical variable
  END SUBROUTINE obj_ReadFEDOFFromToml3
END INTERFACE AbstractNodeFieldReadFEDOFFromToml

!----------------------------------------------------------------------------
!                                                 ReadBCFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-15
! summary: Read the boundary conditions of a node field from toml
!
! Reads the Dirichlet, Neumann and point Neumann boundary conditions
! of `obj` from `table`.
!
! Initiate `obj` before the call. The child classes call this routine
! at the end of their `ImportFromToml1`.
!
! The field owns the boundary conditions it reads: the routine sets
! `obj%isBCOwner`, and `Deallocate` frees them. Do not call it on a
! field that shares its boundary conditions with another field (made
! by `Initiate(obj2=...)`); debug mode checks this.
!
! Changes:
!   - 2026-12-22: sets `isBCOwner`.
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/GetMaxTotalNodeNumForBC_test_1.F90)
!
! See also: [[obj_ReadOptsFromToml1]], [[obj_ReadFEDOFFromToml1]],
! [[VectorField_:obj_ImportFromToml1]]

INTERFACE AbstractNodeFieldReadBCFromToml
  MODULE SUBROUTINE obj_ReadBCFromToml(obj, table)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! node field, initiated
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table of the field
  END SUBROUTINE obj_ReadBCFromToml
END INTERFACE AbstractNodeFieldReadBCFromToml

!----------------------------------------------------------------------------
!                                                     ImportFromToml@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-13
! summary: Import a node field from a toml file
!
! Reads the toml table `tomlName` from a file and imports the node
! field from it.
!
! 1. The routine reads the file given by `afile` or `filename`.
! 2. It finds the table called `tomlName`.
! 3. It calls the version of `ImportFromToml` that takes a table.
!
! See [[obj_ImportFromToml1]] for the rules on `fedof`, `geofedof`,
! `timefedof` and `dom`.
!
! See also: [[obj_ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2( &
    obj, tomlName, fedof, geofedof, timefedof, dom, afile, &
    filename, printToml)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! node field
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the toml table that holds the field
    CLASS(FEDOF_), TARGET, INTENT(INOUT) :: fedof, geofedof
    !! FEDOF of the field and of its geometry, see
    !! [[obj_ImportFromToml1]]
    CLASS(TimeFEDOF_), TARGET, OPTIONAL, INTENT(INOUT) :: timefedof
    !! time FEDOF, needed for space-time fields
    CLASS(AbstractDomain_), OPTIONAL, TARGET, INTENT(IN) :: dom
    !! domain, needed when `fedof` or `geofedof` is not initiated
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! text file that holds the toml configuration
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! name of the toml file, used when `afile` is absent
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! not used at present
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

!----------------------------------------------------------------------------
!                                                   ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-06
! summary: Import a block node field from a toml table
!
! Reads the options and the FEDOFs of a block node field from `table`
! and initiates the field.
! This routine is like [[obj_ImportFromToml1]], but it is for block
! fields such as `BlockNodeField_` and `BlockMatrixField_`.
! The FEDOFs are lists with one entry for each physical variable.
!
! If `fedof` or `geofedof` has no allocation, the routine allocates it.
! An entry is empty when you have not initiated it yet.
! The routine initiates each empty entry from `table`.
! An initiated entry stays unchanged.
!
! If `timefedof` is present, the routine treats it in the same way.
!
! All variables share the domain `dom`. The routine needs it when an
! entry of `fedof` or `geofedof` is empty.
!
! The block fields, such as [[BlockNodeField_]], implement this method.
! For other fields, debug builds raise an error.
!
! Changes:
!   - 2026-12-20: `BlockNodeField_` implements it. It raised an error
!     before.
!
! Examples
!
! - [test 1](|classes|BlockNodeField/examples/ImportFromToml_test_1.F90)
!
! See also: [[obj_ImportFromToml5]], [[obj_ImportFromToml4]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml3( &
    obj, table, fedof, geofedof, timefedof, dom)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! block node field
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table of the field
    TYPE(FEDOFPointer_), ALLOCATABLE, INTENT(INOUT) :: fedof(:), geofedof(:)
    !! FEDOFs of the variables and of their geometry.
    !! The size is the number of physical variables.
    TYPE(TimeFEDOFPointer_), OPTIONAL, ALLOCATABLE, INTENT(INOUT) :: &
      timefedof(:)
    !! time FEDOFs, needed for space-time fields.
    !! The size is the number of physical variables.
    CLASS(AbstractDomain_), OPTIONAL, TARGET, INTENT(IN) :: dom
    !! domain shared by all variables.
    !! The routine needs it when an entry of `fedof` or `geofedof` is
    !! empty.
  END SUBROUTINE obj_ImportFromToml3
END INTERFACE

!----------------------------------------------------------------------------
!                                                     ImportFromToml@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-13
! summary: Import a block node field from a toml file
!
! Reads the toml table `tomlName` from a file and imports the block
! node field from it. All variables share the optional domain `dom`.
!
! 1. The routine reads the file given by `afile` or `filename`.
! 2. It finds the table called `tomlName`.
! 3. It calls the version of `ImportFromToml` that takes a table and a
!    list of FEDOFs.
!
! See [[obj_ImportFromToml3]] for the rules on `fedof`, `geofedof`,
! `timefedof` and `dom`.
!
! See also: [[obj_ImportFromToml3]], [[obj_ImportFromToml6]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml4( &
    obj, tomlName, fedof, geofedof, timefedof, dom, afile, &
    filename, printToml)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! block node field
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the toml table that holds the field
    TYPE(FEDOFPointer_), ALLOCATABLE, INTENT(INOUT) :: fedof(:), geofedof(:)
    !! FEDOFs of the variables and of their geometry, see
    !! [[obj_ImportFromToml3]]
    TYPE(TimeFEDOFPointer_), OPTIONAL, ALLOCATABLE, INTENT(INOUT) :: &
      timefedof(:)
    !! time FEDOFs, needed for space-time fields, see
    !! [[obj_ImportFromToml3]]
    CLASS(AbstractDomain_), OPTIONAL, TARGET, INTENT(IN) :: dom
    !! domain shared by all variables, see [[obj_ImportFromToml3]]
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! text file that holds the toml configuration
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! name of the toml file, used when `afile` is absent
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! not used at present
  END SUBROUTINE obj_ImportFromToml4
END INTERFACE

!----------------------------------------------------------------------------
!                                                   ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-06
! summary: Import a block node field from a toml table, one domain per
! variable
!
! Reads the options and the FEDOFs of a block node field from `table`
! and initiates the field.
! This routine is like [[obj_ImportFromToml3]], but each physical
! variable has its own domain in `dom`.
!
! You must give `dom` here. If you already initiated all FEDOFs, call
! [[obj_ImportFromToml3]] instead, which needs no domain.
!
! The block fields, such as [[BlockNodeField_]], implement this method.
! For other fields, debug builds raise an error.
!
! Changes:
!   - 2026-12-20: `BlockNodeField_` implements it. It raised an error
!     before.
!
! Examples
!
! - [test 2](|classes|BlockNodeField/examples/ImportFromToml_test_2.F90)
!
! See also: [[obj_ImportFromToml3]], [[obj_ImportFromToml6]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml5( &
    obj, table, fedof, geofedof, timefedof, dom)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! block node field
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table of the field
    TYPE(FEDOFPointer_), ALLOCATABLE, INTENT(INOUT) :: fedof(:), geofedof(:)
    !! FEDOFs of the variables and of their geometry, see
    !! [[obj_ImportFromToml3]]
    TYPE(AbstractDomainPointer_), INTENT(IN) :: dom(:)
    !! domains, one for each physical variable
    TYPE(TimeFEDOFPointer_), OPTIONAL, ALLOCATABLE, INTENT(INOUT) :: &
      timefedof(:)
    !! time FEDOFs, needed for space-time fields, see
    !! [[obj_ImportFromToml3]]
  END SUBROUTINE obj_ImportFromToml5
END INTERFACE

!----------------------------------------------------------------------------
!                                                     ImportFromToml@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-13
! summary: Import a block node field from a toml file, one domain per
! variable
!
! Reads the toml table `tomlName` from a file and imports the block
! node field from it. Each physical variable has its own domain.
!
! 1. The routine reads the file given by `afile` or `filename`.
! 2. It finds the table called `tomlName`.
! 3. It calls the version of `ImportFromToml` that takes a table, a
!    list of FEDOFs and a list of domains.
!
! See [[obj_ImportFromToml5]] for the rules on `fedof`, `geofedof`,
! `timefedof` and `dom`.
!
! See also: [[obj_ImportFromToml5]], [[obj_ImportFromToml4]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml6( &
    obj, tomlName, fedof, geofedof, timefedof, dom, afile, &
    filename, printToml)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! block node field
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the toml table that holds the field
    TYPE(FEDOFPointer_), ALLOCATABLE, INTENT(INOUT) :: fedof(:), geofedof(:)
    !! FEDOFs of the variables and of their geometry, see
    !! [[obj_ImportFromToml5]]
    TYPE(AbstractDomainPointer_), INTENT(IN) :: dom(:)
    !! domains, one for each physical variable
    TYPE(TimeFEDOFPointer_), OPTIONAL, ALLOCATABLE, INTENT(INOUT) :: &
      timefedof(:)
    !! time FEDOFs, needed for space-time fields
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! text file that holds the toml configuration
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! name of the toml file, used when `afile` is absent
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! not used at present
  END SUBROUTINE obj_ImportFromToml6
END INTERFACE

!----------------------------------------------------------------------------
!                                         SetMaxTotalNodeNumForBC@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-02
! summary: Set the largest node count of the boundary conditions
!
! Computes the largest number of nodes among the boundary conditions
! and stores it in `obj`. It uses the FEDOF of `obj`.
!
! The result is the largest of these values:
!
! 1. the value already stored in `obj`;
! 2. the node count of `dbc`, if present;
! 3. the node counts of all associated entries of `dbcVec`, if present;
! 4. the node counts of the Dirichlet, Neumann and point Neumann
!    boundary conditions of `obj`. This step runs when the value is
!    not set.
!
! Afterwards the routine flags the value as set.
!
! @note
! Later calls do not look at the boundary conditions of `obj` again.
! They use `dbc` and `dbcVec` alone. [[obj_ReadBCFromToml]] clears the
! flag, so the next call counts the new boundary conditions. If you add
! boundary conditions to `obj` in another way, set
! `obj%isMaxTotalNodeNumForBCSet` to false.
! @endnote
!
! See also: [[obj_SetMaxTotalNodeNumForBC2]]

INTERFACE
  MODULE SUBROUTINE obj_SetMaxTotalNodeNumForBC1(obj, dbcVec, dbc)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! node field
    CLASS(DirichletBCPointer_), OPTIONAL, INTENT(INOUT) :: dbcVec(:)
    !! extra Dirichlet boundary conditions
    CLASS(DirichletBC_), OPTIONAL, INTENT(INOUT) :: dbc
    !! one extra Dirichlet boundary condition
  END SUBROUTINE obj_SetMaxTotalNodeNumForBC1
END INTERFACE

!----------------------------------------------------------------------------
!                                         SetMaxTotalNodeNumForBC@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-02
! summary: Set the largest node count of the boundary conditions, block
! fields
!
! Computes the largest number of nodes among the boundary conditions
! and stores it in `obj`. This version is for block node fields.
! It uses the FEDOF of the physical variable `ivar`.
!
! The result is the largest of these values:
!
! 1. the value already stored in `obj`;
! 2. the node count of `dbc`, if present;
! 3. the node counts of all associated entries of `dbcVec`, if present;
! 4. the node counts of the Dirichlet, Neumann and point Neumann
!    boundary conditions of `obj`. This step runs when the value is
!    not set.
!
! Afterwards the routine flags the value as set.
!
! @note
! Later calls do not look at the boundary conditions of `obj` again.
! They use `dbc` and `dbcVec` alone. [[obj_ReadBCFromToml]] clears the
! flag, so the next call counts the new boundary conditions. If you add
! boundary conditions to `obj` in another way, set
! `obj%isMaxTotalNodeNumForBCSet` to false.
! @endnote
!
! See also: [[obj_SetMaxTotalNodeNumForBC1]]

INTERFACE
  MODULE SUBROUTINE obj_SetMaxTotalNodeNumForBC2(obj, ivar, dbcVec, dbc)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! block node field
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable whose FEDOF the routine uses
    CLASS(DirichletBCPointer_), OPTIONAL, INTENT(INOUT) :: dbcVec(:)
    !! extra Dirichlet boundary conditions
    CLASS(DirichletBC_), OPTIONAL, INTENT(INOUT) :: dbc
    !! one extra Dirichlet boundary condition
  END SUBROUTINE obj_SetMaxTotalNodeNumForBC2
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetTotalNBC@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-09-12
! summary: Get the number of Neumann boundary conditions
!
! Returns the number of Neumann boundary conditions stored in `obj`.
! It returns 0 if `obj` holds none.
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/GetTotalNBC_test_1.F90)
!
! See also: [[obj_GetTotalPointNBC]], [[obj_GetNBCPointer]]

INTERFACE
  MODULE FUNCTION obj_GetTotalNBC(obj) RESULT(ans)
    CLASS(AbstractNodeField_), INTENT(IN) :: obj
    !! node field
    INTEGER(I4B) :: ans
    !! number of Neumann boundary conditions, 0 if there are none
  END FUNCTION obj_GetTotalNBC
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetTotalPointNBC@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-09-12
! summary: Get the number of point Neumann boundary conditions
!
! Returns the number of point Neumann boundary conditions stored in
! `obj`. It returns 0 if `obj` holds none.
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/GetTotalNBC_test_1.F90)
!
! See also: [[obj_GetTotalNBC]], [[obj_GetPointNBCPointer]]

INTERFACE
  MODULE FUNCTION obj_GetTotalPointNBC(obj) RESULT(ans)
    CLASS(AbstractNodeField_), INTENT(IN) :: obj
    !! node field
    INTEGER(I4B) :: ans
    !! number of point Neumann boundary conditions, 0 if there are none
  END FUNCTION obj_GetTotalPointNBC
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GetNBCPointer@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-09-12
! summary: Get a pointer to a Neumann boundary condition
!
! Returns a pointer to the Neumann boundary condition number `indx`.
! The pointer is null if `obj` holds no Neumann boundary conditions.
! It is also null if that entry has no target.
!
! @note
! Check the pointer with `ASSOCIATED` before you use it.
! @endnote
!
! @note
! `indx` must lie between 1 and [[obj_GetTotalNBC]]. A debug build
! checks this.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/GetTotalNBC_test_1.F90)
!
! See also: [[obj_GetTotalNBC]], [[obj_GetPointNBCPointer]]

INTERFACE
  MODULE FUNCTION obj_GetNBCPointer(obj, indx) RESULT(ans)
    CLASS(AbstractNodeField_), INTENT(IN) :: obj
    !! node field
    INTEGER(I4B), INTENT(IN) :: indx
    !! number of the boundary condition, from 1 to `GetTotalNBC()`
    CLASS(NeumannBC_), POINTER :: ans
    !! pointer to the Neumann boundary condition
  END FUNCTION obj_GetNBCPointer
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetPointNBCPointer@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-09-12
! summary: Get a pointer to a point Neumann boundary condition
!
! Returns a pointer to the point Neumann boundary condition number
! `indx`. The pointer is null if `obj` holds no point Neumann boundary
! conditions. It is also null if that entry has no target.
!
! @note
! Check the pointer with `ASSOCIATED` before you use it.
! @endnote
!
! @note
! `indx` must lie between 1 and [[obj_GetTotalPointNBC]]. A debug build
! checks this.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/GetTotalNBC_test_1.F90)
!
! See also: [[obj_GetTotalPointNBC]], [[obj_GetNBCPointer]]

INTERFACE
  MODULE FUNCTION obj_GetPointNBCPointer(obj, indx) RESULT(ans)
    CLASS(AbstractNodeField_), INTENT(IN) :: obj
    !! node field
    INTEGER(I4B), INTENT(IN) :: indx
    !! number of the boundary condition, from 1 to `GetTotalPointNBC()`
    CLASS(NeumannBC_), POINTER :: ans
    !! pointer to the point Neumann boundary condition
  END FUNCTION obj_GetPointNBCPointer
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetFEDOFPointer@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-14
! summary: Get a pointer to the FEDOF of the field
!
! Returns a pointer to one FEDOF of `obj`.
!
! 1. If `indx` is absent, it returns the pointer to the FEDOF of `obj`.
! 2. If `indx` is present and `obj` holds a list of FEDOFs, it returns
!    the pointer to entry `indx` of the list.
! 3. If `indx` is present and `obj` holds no list, it returns the
!    pointer to the FEDOF of `obj`.
!
! @note
! Check the pointer with `ASSOCIATED` before you use it.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/GetFEDOFPointer_test_1.F90)
!
! See also: [[obj_GetFEDOFPointer2]], [[obj_GetTimeFEDOFPointer1]]

INTERFACE
  MODULE FUNCTION obj_GetFEDOFPointer1(obj, indx) RESULT(ans)
    CLASS(AbstractNodeField_), INTENT(IN) :: obj
    !! node field
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: indx
    !! index of the physical variable whose FEDOF you want
    CLASS(FEDOF_), POINTER :: ans
    !! pointer to the FEDOF
  END FUNCTION obj_GetFEDOFPointer1
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetFEDOFPointer@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-14
! summary: Get the list of FEDOF pointers of the field
!
! Returns a copy of the list of FEDOF pointers of `obj`.
! The list is empty if `obj` holds no list of FEDOFs.
!
! The array argument `indx` selects this version of the generic
! name. The routine ignores its value.
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/GetFEDOFPointer_test_1.F90)
!
! See also: [[obj_GetFEDOFPointer1]], [[obj_GetTimeFEDOFPointer2]]

INTERFACE
  MODULE FUNCTION obj_GetFEDOFPointer2(obj, indx) RESULT(ans)
    CLASS(AbstractNodeField_), INTENT(IN) :: obj
    !! node field
    INTEGER(I4B), INTENT(IN) :: indx(1)
    !! dummy argument that selects this version, any value works
    TYPE(FEDOFPointer_), ALLOCATABLE :: ans(:)
    !! list of FEDOF pointers, one for each physical variable
  END FUNCTION obj_GetFEDOFPointer2
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetTimeFEDOFPointer@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-01
! summary: Get a pointer to the time FEDOF of the field
!
! Returns a pointer to one time FEDOF of `obj`.
!
! 1. If `indx` is absent, it returns the pointer to the time FEDOF of
!    `obj`.
! 2. If `indx` is present and `obj` holds a list of time FEDOFs, it
!    returns the pointer to entry `indx` of the list.
! 3. If `indx` is present and `obj` holds no list, it returns the
!    pointer to the time FEDOF of `obj`.
!
! @note
! Check the pointer with `ASSOCIATED` before you use it.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/GetFEDOFPointer_test_1.F90)
!
! See also: [[obj_GetTimeFEDOFPointer2]], [[obj_GetFEDOFPointer1]]

INTERFACE
  MODULE FUNCTION obj_GetTimeFEDOFPointer1(obj, indx) RESULT(ans)
    CLASS(AbstractNodeField_), INTENT(IN) :: obj
    !! node field
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: indx
    !! index of the physical variable whose time FEDOF you want
    CLASS(TimeFEDOF_), POINTER :: ans
    !! pointer to the time FEDOF
  END FUNCTION obj_GetTimeFEDOFPointer1
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetTimeFEDOFPointer@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-01
! summary: Get the list of time FEDOF pointers of the field
!
! Returns a copy of the list of time FEDOF pointers of `obj`.
! The list is empty if `obj` holds no list of time FEDOFs.
!
! The array argument `indx` selects this version of the generic
! name. The routine ignores its value.
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/GetFEDOFPointer_test_1.F90)
!
! See also: [[obj_GetTimeFEDOFPointer1]], [[obj_GetFEDOFPointer2]]

INTERFACE
  MODULE FUNCTION obj_GetTimeFEDOFPointer2(obj, indx) RESULT(ans)
    CLASS(AbstractNodeField_), INTENT(IN) :: obj
    !! node field
    INTEGER(I4B), INTENT(IN) :: indx(1)
    !! dummy argument that selects this version, any value works
    TYPE(TimeFEDOFPointer_), ALLOCATABLE :: ans(:)
    !! list of time FEDOF pointers, one for each physical variable
  END FUNCTION obj_GetTimeFEDOFPointer2
END INTERFACE

!----------------------------------------------------------------------------
!                                         GetMaxTotalNodeNumForBC@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-02
! summary: Get the largest node count of the boundary conditions
!
! Returns the largest number of nodes among the boundary conditions of
! `obj`. Use it to size the work arrays that apply the conditions.
!
! If `obj` has not computed the value yet, the routine computes and
! stores it first. It uses the FEDOF of `obj`. Later calls return the
! stored value.
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/GetMaxTotalNodeNumForBC_test_1.F90)
!
! See also: [[obj_SetMaxTotalNodeNumForBC1]],
! [[obj_GetMaxTotalNodeNumForBC2]]

INTERFACE
  MODULE FUNCTION obj_GetMaxTotalNodeNumForBC1(obj) RESULT(ans)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! node field, it stores the value when it is not yet set
    INTEGER(I4B) :: ans
    !! largest node count of the boundary conditions
  END FUNCTION obj_GetMaxTotalNodeNumForBC1
END INTERFACE

!----------------------------------------------------------------------------
!                                         GetMaxTotalNodeNumForBC@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-02
! summary: Get the largest node count of the boundary conditions, block
! fields
!
! Returns the largest number of nodes among the boundary conditions of
! `obj`. This version is for block node fields.
!
! If `obj` has not computed the value yet, the routine computes and
! stores it first. It uses the FEDOF of the physical variable `ivar`.
! Later calls return the stored value.
!
! See also: [[obj_SetMaxTotalNodeNumForBC2]],
! [[obj_GetMaxTotalNodeNumForBC1]]

INTERFACE
  MODULE FUNCTION obj_GetMaxTotalNodeNumForBC2(obj, ivar) RESULT(ans)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! block node field, it stores the value when it is not yet set
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable whose FEDOF the routine uses
    INTEGER(I4B) :: ans
    !! largest node count of the boundary conditions
  END FUNCTION obj_GetMaxTotalNodeNumForBC2
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetTotalNodeLoc@GeMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-08-26
! summary: Returns the number of values stored at the given nodes
!
! This function returns the length of the array that
! [[AbstractNodeField_:GetNodeLoc]] needs for the given nodes.
!
! The result is `SIZE(globalNode) * tspace * ttime`.
! Here `tspace` is `SIZE(spaceCompo)` and `ttime` is `SIZE(timeCompo)`.
! A missing `spaceCompo` or `timeCompo` counts as one.
!
! See also: [[AbstractNodeField_:GetNodeLoc]]

INTERFACE
  MODULE FUNCTION obj_GetTotalNodeLoc1( &
    obj, globalNode, ivar, spaceCompo, timeCompo) RESULT(ans)
    CLASS(AbstractNodeField_), INTENT(IN) :: obj
    !! Abstract node field
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! Node numbers
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: ivar
    !! Physical variable number. The function does not use it.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: spaceCompo(:)
    !! Space components. Default is one component.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: timeCompo(:)
    !! Time components. Default is one component.
    INTEGER(I4B) :: ans
    !! Total number of values
  END FUNCTION obj_GetTotalNodeLoc1
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetTotalNodeLoc@GeMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-08-26
! summary: Returns the number of values stored at the nodes of a boundary
! condition
!
! This function returns the length of the array that
! [[AbstractNodeField_:GetNodeLoc]] needs for the boundary condition `dbc`.
!
! The result is `tnode * tspace * ttime`.
!
! 1. `tnode` is the number of nodes of `dbc` on the FEDOF of `ivar`.
! 2. `tspace` is one, because a boundary condition acts on one component.
! 3. `ttime` is the number of time components of `ivar` in `obj`.
!
! The field must hold either one `fedof` or the array `fedofs`, not both.
!
! See also: [[AbstractNodeField_:GetNodeLoc]]

INTERFACE
  MODULE FUNCTION obj_GetTotalNodeLoc2(obj, dbc, ivar) RESULT(ans)
    CLASS(AbstractNodeField_), INTENT(IN) :: obj
    !! Abstract node field
    CLASS(AbstractBC_), INTENT(INOUT) :: dbc
    !! Boundary condition
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: ivar
    !! Physical variable number, default is 1
    INTEGER(I4B) :: ans
    !! Total number of values
  END FUNCTION obj_GetTotalNodeLoc2
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetTotalNodeLoc@GeMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-08-26
! summary: Returns the number of values stored at the nodes of several
! Dirichlet boundary conditions
!
! This function adds up the result of
! [[AbstractNodeField_:GetTotalNodeLoc]] for each boundary condition
! in `dbc`.
!
! @note
! In debug mode, the function skips every `dbc(ii)%ptr` that has no
! target. In release mode, every pointer must have a target.
! @endnote
!
! See also: [[AbstractNodeField_:GetNodeLoc]]

INTERFACE
  MODULE FUNCTION obj_GetTotalNodeLoc3(obj, dbc, ivar) RESULT(ans)
    CLASS(AbstractNodeField_), INTENT(IN) :: obj
    !! Abstract node field
    TYPE(DirichletBCPointer_), INTENT(INOUT) :: dbc(:)
    !! Pointers to the Dirichlet boundary conditions
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: ivar
    !! Physical variable number, default is 1
    INTEGER(I4B) :: ans
    !! Total number of values
  END FUNCTION obj_GetTotalNodeLoc3
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetNodeLoc@GeMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-29
! summary: Returns the positions of the given nodes in the field values
!
! This function returns, for the given nodes, the indices of their values
! in the storage of `obj`.
!
! The function allocates `ans` with the size given by
! [[AbstractNodeField_:GetTotalNodeLoc]] and fills it.
!
! See also: [[AbstractNodeField_:GetNodeLoc_]]

INTERFACE
  MODULE FUNCTION obj_GetNodeLoc1(obj, globalNode, ivar, spaceCompo, &
                                  timeCompo) RESULT(ans)
    CLASS(AbstractNodeField_), INTENT(IN) :: obj
    !! Abstract node field
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! Node numbers
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: ivar
    !! Physical variable number, default is 1
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: spaceCompo(:)
    !! Space components. Default is component 1.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: timeCompo(:)
    !! Time components. Default is component 1.
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! Positions of the values
  END FUNCTION obj_GetNodeLoc1
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetNodeLoc@GeMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-29
! summary: Returns the positions of the boundary condition nodes in the
! field values
!
! This function returns the indices of the values of `obj` at the nodes
! of the boundary condition `dbc`.
!
! The function allocates `ans` with the size given by
! [[AbstractNodeField_:GetTotalNodeLoc]] and fills it.
!
! See also: [[AbstractNodeField_:GetNodeLoc_]]

INTERFACE
  MODULE FUNCTION obj_GetNodeLoc2(obj, dbc, ivar) RESULT(ans)
    CLASS(AbstractNodeField_), INTENT(IN) :: obj
    !! Abstract node field
    CLASS(AbstractBC_), INTENT(INOUT) :: dbc
    !! Boundary condition
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: ivar
    !! Physical variable number, default is 1
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! Positions of the values
  END FUNCTION obj_GetNodeLoc2
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetNodeLoc@GeMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-29
! summary: Returns the positions of the nodes of several Dirichlet
! boundary conditions in the field values
!
! This function returns the indices of the values of `obj` at the nodes
! of all boundary conditions in `dbc`.
! The indices of `dbc(1)` come first, then those of `dbc(2)`, and so on.
!
! The function allocates `ans` with the size given by
! [[AbstractNodeField_:GetTotalNodeLoc]] and fills it.
!
! See also: [[AbstractNodeField_:GetNodeLoc_]]

INTERFACE
  MODULE FUNCTION obj_GetNodeLoc3(obj, dbc, ivar) RESULT(ans)
    CLASS(AbstractNodeField_), INTENT(IN) :: obj
    !! Abstract node field
    TYPE(DirichletBCPointer_), INTENT(INOUT) :: dbc(:)
    !! Pointers to the Dirichlet boundary conditions
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: ivar
    !! Physical variable number, default is 1
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! Positions of the values
  END FUNCTION obj_GetNodeLoc3
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetNodeLoc_@GeMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-29
! summary: Gets the positions of the given nodes in the field values
!
! This routine writes into `ans` the indices of the values of `obj` at the
! given nodes. It writes `tsize` entries, starting at `ans(1)`.
!
! The routine loops over the time components. For each one, it appends the
! indices of all nodes for the given space components.
!
! @note
! `ans` must be large enough. Use
! [[AbstractNodeField_:GetTotalNodeLoc]] to get the size.
! @endnote
!
! @note
! The routine uses `globalNode` as given, so the numbers must be valid
! for `obj`. In debug mode, `islocal` must be `.TRUE.` if present.
! @endnote
!
! See also: [[AbstractNodeField_:GetNodeLoc]]

INTERFACE
  MODULE SUBROUTINE obj_GetNodeLoc_1(obj, ans, tsize, globalNode, ivar, &
                                     spaceCompo, timeCompo, islocal)
    CLASS(AbstractNodeField_), INTENT(IN) :: obj
    !! Abstract node field
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! Positions of the values
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of entries written in `ans`
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! Node numbers, for example the nodes of a Dirichlet boundary
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: ivar
    !! Physical variable number, default is 1
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: spaceCompo(:)
    !! Space components. Default is component 1.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: timeCompo(:)
    !! Time components. Default is component 1.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: islocal
    !! Set it to `.TRUE.` to say that `globalNode` are local node
    !! numbers of `obj`.
  END SUBROUTINE obj_GetNodeLoc_1
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetNodeLoc_@GeMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-29
! summary: Gets the positions of the boundary condition nodes in the
! field values
!
! This routine writes into `ans` the indices of the values of `obj` at the
! nodes of the boundary condition `dbc`. It writes `tsize` entries,
! starting at `ans(1)`.
!
! 1. It gets the node numbers of `dbc` on the FEDOF of `ivar`.
! 2. It uses the space component given by `dbc`.
! 3. It uses all time components of `ivar`.
!
! The field must hold either one `fedof` or the array `fedofs`, not both.
!
! @note
! `ans` must be large enough. Use
! [[AbstractNodeField_:GetTotalNodeLoc]] to get the size.
! @endnote
!
! See also: [[AbstractNodeField_:GetNodeLoc]]

INTERFACE
  MODULE SUBROUTINE obj_GetNodeLoc_2(obj, ans, tsize, dbc, ivar)
    CLASS(AbstractNodeField_), INTENT(IN) :: obj
    !! Abstract node field
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! Positions of the values
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of entries written in `ans`
    CLASS(AbstractBC_), INTENT(INOUT) :: dbc
    !! Boundary condition
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: ivar
    !! Physical variable number, default is 1
  END SUBROUTINE obj_GetNodeLoc_2
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetNodeLoc@GeMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-29
! summary: Gets the positions of the nodes of several Dirichlet boundary
! conditions in the field values
!
! This routine writes into `ans` the indices of the values of `obj` at the
! nodes of all boundary conditions in `dbc`. It writes `tsize` entries,
! starting at `ans(1)`.
! The indices of `dbc(1)` come first, then those of `dbc(2)`, and so on.
!
! @note
! `ans` must be large enough. Use
! [[AbstractNodeField_:GetTotalNodeLoc]] to get the size.
! @endnote
!
! @note
! Every `dbc(ii)%ptr` must point to a boundary condition. Release mode
! does not check this.
! @endnote
!
! See also: [[AbstractNodeField_:GetNodeLoc]]

INTERFACE
  MODULE SUBROUTINE obj_GetNodeLoc_3(obj, ans, tsize, dbc, ivar)
    CLASS(AbstractNodeField_), INTENT(IN) :: obj
    !! Abstract node field
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! Positions of the values
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of entries written in `ans`
    TYPE(DirichletBCPointer_), INTENT(INOUT) :: dbc(:)
    !! Pointers to the Dirichlet boundary conditions
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: ivar
    !! Physical variable number, default is 1
  END SUBROUTINE obj_GetNodeLoc_3
END INTERFACE

!----------------------------------------------------------------------------
!                                          GetTotalDirichletBCIndex@GeMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-29
! summary: Returns the number of values constrained by the Dirichlet
! boundary conditions of the field
!
! This function returns the length of the array that
! [[AbstractNodeField_:GetDirichletBCIndex]] needs.
! It counts the values at the nodes of all boundary conditions stored in
! `obj%dbc`.
!
! If `obj%dbc` is not allocated, the result is zero.
!
! See also: [[AbstractNodeField_:GetTotalNodeLoc]]

INTERFACE
  MODULE FUNCTION obj_GetTotalDirichletBCIndex1(obj, ivar) RESULT(ans)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! Abstract node field
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: ivar
    !! Physical variable number, default is 1
    INTEGER(I4B) :: ans
    !! Number of constrained values
  END FUNCTION obj_GetTotalDirichletBCIndex1
END INTERFACE

!----------------------------------------------------------------------------
!                                          GetTotalDirichletBCIndex@GeMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-29
! summary: Returns the number of values constrained by the given
! Dirichlet boundary conditions
!
! This function returns the length of the array that
! [[AbstractNodeField_:GetDirichletBCIndex_]] needs for the same `dbc`.
! It counts the values at the nodes of all boundary conditions in `dbc`.
! It does not use `obj%dbc`.
!
! @note
! Every `dbc(ii)%ptr` must point to a boundary condition. Release mode
! does not check this.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/GetDirichletBCIndex_test_1.F90)
!
! See also: [[AbstractNodeField_:GetTotalNodeLoc]]

INTERFACE
  MODULE FUNCTION obj_GetTotalDirichletBCIndex2(obj, dbc, ivar) RESULT(ans)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! Abstract node field
    TYPE(DirichletBCPointer_), INTENT(INOUT) :: dbc(:)
    !! Pointers to the Dirichlet boundary conditions
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: ivar
    !! Physical variable number, default is 1
    INTEGER(I4B) :: ans
    !! Number of constrained values
  END FUNCTION obj_GetTotalDirichletBCIndex2
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetDirichletBCIndex@GeMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-29
! summary: Returns the positions of the values constrained by the
! Dirichlet boundary conditions of the field
!
! This function returns the positions, in the field storage, of all values
! constrained by the boundary conditions stored in `obj%dbc`.
! It allocates `ans` to the exact size.
!
! If `obj%dbc` is not allocated, `ans` has size zero.
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/GetDirichletBCIndex_test_1.F90)
!
! See also: [[AbstractNodeField_:GetDirichletBCIndex_]],
! [[AbstractNodeField_:GetTotalDirichletBCIndex]]

INTERFACE
  MODULE FUNCTION obj_GetDirichletBCIndex(obj, ivar) RESULT(ans)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! Abstract node field
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: ivar
    !! Physical variable number, default is 1
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! Positions of the constrained values
  END FUNCTION obj_GetDirichletBCIndex
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetDirichletBCIndex@GeMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-29
! summary: Gets the positions of the values constrained by the
! Dirichlet boundary conditions of the field, into an existing array
!
! This routine writes the positions, in the field storage, of all values
! constrained by the boundary conditions stored in `obj%dbc`.
! It writes them to `ans(1:tsize)`.
!
! If `obj%dbc` is not allocated, `tsize` is zero.
!
! @note
! `ans` must be large enough. Use
! [[AbstractNodeField_:GetTotalDirichletBCIndex]] to get the size.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/GetDirichletBCIndex_test_1.F90)
!
! See also: [[AbstractNodeField_:GetDirichletBCIndex]]

INTERFACE
  MODULE SUBROUTINE obj_GetDirichletBCIndex1_(obj, ans, tsize, ivar)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! Abstract node field
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! Positions of the constrained values
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of entries written in `ans`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: ivar
    !! Physical variable number, default is 1
  END SUBROUTINE obj_GetDirichletBCIndex1_
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetDirichletBCIndex@GeMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-29
! summary: Gets the positions of the values constrained by the given
! Dirichlet boundary conditions, into an existing array
!
! This routine writes the positions, in the field storage, of all values
! constrained by the boundary conditions in `dbc`.
! It writes them to `ans(1:tsize)`.
! It does not use `obj%dbc`.
!
! @note
! `ans` must be large enough. Use
! [[AbstractNodeField_:GetTotalDirichletBCIndex]] to get the size.
! @endnote
!
! @note
! Every `dbc(ii)%ptr` must point to a boundary condition. Release mode
! does not check this.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractNodeField/examples/GetDirichletBCIndex_test_1.F90)
!
! See also: [[AbstractNodeField_:GetDirichletBCIndex]]

INTERFACE
  MODULE SUBROUTINE obj_GetDirichletBCIndex2_(obj, dbc, ans, tsize, ivar)
    CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
    !! Abstract node field
    TYPE(DirichletBCPointer_), INTENT(INOUT) :: dbc(:)
    !! Pointers to the Dirichlet boundary conditions
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! Positions of the constrained values
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of entries written in `ans`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: ivar
    !! Physical variable number, default is 1
  END SUBROUTINE obj_GetDirichletBCIndex2_
END INTERFACE

END MODULE AbstractNodeField_Class

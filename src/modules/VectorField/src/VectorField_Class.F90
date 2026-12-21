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
! summary: Vector field defined at the DOFs of a finite element space
!
! This module defines the vector field [[VectorField_]], which has
! several space components. It also defines the pointer type
! [[VectorFieldPointer_]].
!
! The module has these helper routines:
! `VectorFieldInitiate`, `VectorFieldDeallocate`, `VectorFieldDisplay`,
! `VectorFieldExport` and `VectorFieldSafeAllocate`.

MODULE VectorField_Class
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
USE GlobalData, ONLY: DFP, I4B, LGT
USE HDF5File_Class, ONLY: HDF5File_
USE MeshField_Class, ONLY: MeshField_
USE String_Class, ONLY: String
USE TimeFEDOF_Class, ONLY: TimeFEDOFPointer_
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
USE TimeOpt_Class, ONLY: TimeOpt_
USE tomlf, ONLY: toml_table
USE UserFunction_Class, ONLY: UserFunction_
USE VTKFile_Class, ONLY: VTKFile_

IMPLICIT NONE

PRIVATE

INTEGER(I4B), PARAMETER :: myconversion = TypeFieldOpt%conversionNodesToDOF

PUBLIC :: VectorField_
PUBLIC :: VectorFieldPointer_
PUBLIC :: VectorFieldInitiate
PUBLIC :: VectorFieldDeallocate
PUBLIC :: VectorFieldDisplay
PUBLIC :: VectorFieldExport
PUBLIC :: VectorFieldSafeAllocate

!----------------------------------------------------------------------------
!                                                              VectorField_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Vector field
!
! A vector field has one physical variable with `spaceCompo` space
! components and one time component. It has one value for each DOF of
! `fedof` and each component.
!
! The values are in the vector of [[AbstractNodeField_]], in DOF format.
! The format lists component 1 of all DOFs, then component 2, and so on.
! Component `c` of DOF `i` is the entry `(c - 1) * tNodes + i`, where
! `tNodes` is `fedof%GetTotalDOF()`.
!
! `Set` sets the values of one node, one component, all nodes, selected
! nodes, a rank 2 array or an FEVariable. `SetByFunction`,
! `SetLagrangeDOF` and the boundary condition methods set values too.
! `Get` reads the values.
!
! See also: [[obj_Initiate2]], [[obj_Set1]], [[obj_Get1]]

TYPE, EXTENDS(AbstractNodeField_) :: VectorField_
  INTEGER(I4B) :: spaceCompo = math%zero_i
  !! number of space components
  INTEGER(I4B), ALLOCATABLE :: idofs(:)
  !! DOFs of the components, `[1, ..., spaceCompo]`
CONTAINS
  ! @ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate1 => obj_Initiate1
  !! Initiate from another field
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate2 => obj_Initiate2
  !! Initiate from arguments
  GENERIC, PUBLIC :: Initiate => Initiate2
  !! Generic method to initiate a vector field
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Deallocate the data
  FINAL :: obj_Final

  ! @SetMethods
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set1 => obj_Set1
  !! Set the vector of one node
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set2 => obj_Set2
  !! Set the vector of all nodes
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set3 => obj_Set3
  !! Set one component of all nodes to a value
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set4 => obj_Set4
  !! Set all values from a rank 2 array
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set5 => obj_Set5
  !! Set one component of all nodes from a vector
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set6 => obj_Set6
  !! Set one component from a node field
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set7 => obj_Set7
  !! Set the same vector at the selected nodes
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set8 => obj_Set8
  !! Set the selected nodes from a rank 2 array
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set9 => obj_Set9
  !! Set one component of the selected nodes
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set10 => obj_Set10
  !! Set one component of one node
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set11 => obj_Set11
  !! Set values by using a FEVariable
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Set12 => obj_Set12
  !! Set all values to one value
  PROCEDURE, PRIVATE, PASS(obj) :: Set13 => obj_Set13
  !! Copy the values of another vector field
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: SetByFunction => &
    obj_SetByFunction
  !! Set the values by a user function
  GENERIC, PUBLIC :: Set => Set1, Set2, Set3, Set4, Set5, Set6, &
    Set7, Set8, Set9, Set10, Set11, Set12, Set13
  !! Set the values of the vector field
  PROCEDURE, PUBLIC, PASS(obj) :: SetHigherOrderNodeCoord => &
    obj_SetHigherOrderNodeCoord
  !! Set the values to the coordinates of the DOFs
  PROCEDURE, PUBLIC, PASS(obj) :: SetLagrangeDOF => &
    obj_SetLagrangeDOF
  !! Set the Lagrange DOFs from another vector field

  ! @GetMethods
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Get1 => obj_Get1
  !! Get the vector of a node or a component of all nodes
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Get2 => obj_Get2
  !! Get all the values in a rank 2 array
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Get3 => obj_Get3
  !! Get the vectors of the selected nodes in a rank 2 array
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Get4 => obj_Get4
  !! Get one component of the selected nodes
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Get5 => obj_Get5
  !! Get one component of one node
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Get6 => obj_Get6
  !! Get the vectors of the selected nodes in an FEVariable
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: Get7 => obj_Get7
  !! Copy the values into another vector field
  GENERIC, PUBLIC :: Get => Get1, Get2, Get3, Get4, &
    Get5, Get6, Get7
  !! Get the values of the vector field
  PROCEDURE, PUBLIC, PASS(obj) :: GetFEVariable => obj_GetFeVariable
  !! Get the vectors of the selected nodes in an FEVariable
  PROCEDURE, PUBLIC, PASS(obj) :: GetMeshField => obj_GetMeshField
  !! Get the mesh field of the interpolated values
  PROCEDURE, PRIVATE, PASS(obj) :: GetVtkUnstructuredValue1 => &
    obj_GetVtkUnstructuredValue1
  !! Get the values at the VTK grid points, with allocation
  PROCEDURE, PRIVATE, PASS(obj) :: GetVtkUnstructuredValue2 => &
    obj_GetVtkUnstructuredValue2
  !! Get the values at the VTK grid points, without allocation
  GENERIC, PUBLIC :: GetVtkUnstructuredValue => GetVtkUnstructuredValue1, &
    GetVtkUnstructuredValue2
  !! Values at the points of the VTK unstructured grid

  ! @DirichletBCMethods
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: &
    ApplyDirichletBC1 => obj_ApplyDirichletBC1
  !! Apply a Dirichlet boundary condition
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: &
    ApplyDirichletBC2 => obj_ApplyDirichletBC2
  !! Apply a list of Dirichlet boundary conditions
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: &
    ApplyDirichletBC3 => obj_ApplyDirichletBC3
  !! Apply the Dirichlet boundary conditions of the field
  GENERIC, PUBLIC :: ApplyDirichletBC => ApplyDirichletBC1, &
    ApplyDirichletBC2, ApplyDirichletBC3
  !! Apply Dirichlet boundary conditions

  ! @PointNBCMethods
  PROCEDURE, PUBLIC, NON_OVERRIDABLE, PASS(obj) :: ApplyPointNeumannBC => &
    obj_ApplyPointNeumannBC
  !! Add the point Neumann boundary conditions

  ! @SurfaceNBCMethods
  PROCEDURE, PUBLIC, PASS(obj) :: ApplySurfaceNeumannBC => &
    obj_ApplySurfaceNeumannBC
  !! Add the surface Neumann boundary conditions

  ! @BodySourceMethods
  PROCEDURE, PRIVATE, PASS(obj) :: ApplyBodySource1 => &
    obj_ApplyBodySource1
  !! Add the body source given by a user function
  PROCEDURE, PRIVATE, PASS(obj) :: ApplyBodySource2 => &
    obj_ApplyBodySource2
  !! Add the body source given by a vector field
  GENERIC, PUBLIC :: ApplyBodySource => ApplyBodySource1, ApplyBodySource2
  !! Add a body source to the field

  ! @IOMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the content of the vector field
  PROCEDURE, PUBLIC, PASS(obj) :: IMPORT => obj_Import
  !! Import the field from an HDF5 file
  PROCEDURE, PUBLIC, PASS(obj) :: Export => obj_Export
  !! Export the field to an HDF5 file
  PROCEDURE, PUBLIC, PASS(obj) :: ExportHigherOrderNodeCoordToVTK &
    => obj_ExportHigherOrderNodeCoordToVTK
  !! Write the field as the node coordinates of a high order mesh

  ! @TomlMethods
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  !! Initiate a vector field from a toml table
  PROCEDURE, PUBLIC, PASS(obj) :: SetFromToml => obj_SetFromToml
  !! Set the values from a toml table
END TYPE VectorField_

!----------------------------------------------------------------------------
!                                                       VectorFieldPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Pointer to a vector field
!
! Holds a pointer to a [[VectorField_]]. Use it to build an array of
! pointers to vector fields.

TYPE :: VectorFieldPointer_
  CLASS(VectorField_), POINTER :: ptr => NULL()
  !! pointer to the vector field, disassociated by default
END TYPE VectorFieldPointer_

!----------------------------------------------------------------------------
!                                                 Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-29
! summary: Initiate a vector field from another field
!
! Initiates `obj` as a copy of the field `obj2`.
! The routine copies the data, the DOF structure and the values of the
! parent class.
!
! If `obj2` is a `VectorField_`, it also copies `spaceCompo` and
! `idofs`.
!
! Examples
!
! - [test 1](|classes|VectorField/examples/Initiate_test_1.F90)
!   shows the copy with `Initiate(obj2=v)`
!
! See also: [[obj_Initiate2]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate1(obj, obj2, copyFull, copyStructure, &
                                  usePointer)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field
    CLASS(AbstractField_), INTENT(INOUT) :: obj2
    !! It should be a child of `AbstractNodeField_`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: copyFull
    !! not used
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: copyStructure
    !! not used
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: usePointer
    !! not used
  END SUBROUTINE obj_Initiate1
END INTERFACE

INTERFACE VectorFieldInitiate
  MODULE PROCEDURE obj_Initiate1
END INTERFACE VectorFieldInitiate

!----------------------------------------------------------------------------
!                                                 Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-19
! summary: Initiate a vector field by passing arguments
!
! Initiates a vector field from its name, engine and FEDOF.
! The routine deallocates the old data of `obj` first.
!
! The field has one physical variable. Its name is the first character
! of `name`. It has `spaceCompo` space components and one time
! component.
!
! The field has one value for each DOF of `fedof` and each component.
! Its size is `fedof%GetTotalDOF() * spaceCompo`. The values are in DOF
! format: component 1 at all DOFs, then component 2, and so on.
!
! The routine sets `idofs` to `[1, ..., spaceCompo]`. The parent class
! sets the other data, see [[AbstractNodeField_:obj_Initiate2]].
!
! The child classes of `VectorField_`, such as `VectorFieldLis_`,
! override this method with the same arguments.
!
! Examples
!
! - [test 1](|classes|VectorField/examples/Initiate_test_1.F90)
!   initiates a field and a copy of it
!
! See also: [[obj_Initiate1]], [[obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate2(obj, name, engine, fedof, geofedof, &
                                  spaceCompo, fieldType, comm, local_n, &
                                  global_n)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field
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
    !! field type, either `FIELD_TYPE_NORMAL` or `FIELD_TYPE_CONSTANT`
    !! default is `FIELD_TYPE_NORMAL`
    INTEGER(I4B), INTENT(IN), OPTIONAL :: comm
    !! communication group, used in a parallel run
    INTEGER(I4B), INTENT(IN), OPTIONAL :: local_n
    !! local size of the field on each processor
    !! used in a parallel run
    INTEGER(I4B), INTENT(IN), OPTIONAL :: global_n
    !! global size of the field over all processors
    !! used in a parallel run
  END SUBROUTINE obj_Initiate2
END INTERFACE

INTERFACE VectorFieldInitiate
  MODULE PROCEDURE obj_Initiate2
END INTERFACE VectorFieldInitiate

!----------------------------------------------------------------------------
!                                               Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Deallocate the data of a vector field
!
! Releases the data of the vector field.
! It sets `spaceCompo` to zero and deallocates `idofs`. Then it
! deallocates the data of the parent class.
!
! Examples
!
! - [test 1](|classes|VectorField/examples/Initiate_test_1.F90)
!
! See also: [[obj_Initiate2]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field
  END SUBROUTINE obj_Deallocate
END INTERFACE

INTERFACE VectorFieldDeallocate
  MODULE PROCEDURE obj_Deallocate
END INTERFACE VectorFieldDeallocate

!----------------------------------------------------------------------------
!                                               Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-28
! summary: Deallocate a vector of vector field pointers
!
! Deallocates every field that `obj` points to and nullifies the
! pointers. Then it deallocates `obj` itself.
! The routine does nothing if `obj` is not allocated.
!
! Examples
!
! - [test 1](|classes|VectorField/examples/VectorFieldSafeAllocate_test_1.F90)
!
! See also: [[obj_VectorFieldSafeAllocate1]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate_ptr_vector(obj)
    TYPE(VectorFieldPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! vector of vector field pointers
  END SUBROUTINE obj_Deallocate_ptr_vector
END INTERFACE

INTERFACE VectorFieldDeallocate
  MODULE PROCEDURE obj_Deallocate_ptr_vector
END INTERFACE VectorFieldDeallocate

!----------------------------------------------------------------------------
!                                  VectorFieldSafeAllocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-09-25
! summary: Safely allocate a vector of vector field pointers
!
! Makes sure that `obj` has room for at least `newsize` pointers.
!
! 1. If `obj` is not allocated, the routine allocates it with size
!    `newsize`.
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
! - [test 1](|classes|VectorField/examples/VectorFieldSafeAllocate_test_1.F90)
!
! See also: [[obj_Deallocate_ptr_vector]]

INTERFACE
  MODULE SUBROUTINE obj_VectorFieldSafeAllocate1(obj, newsize)
    TYPE(VectorFieldPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! allocatable Vector field pointer
    INTEGER(I4B), INTENT(IN) :: newsize
    !! new size of obj
  END SUBROUTINE obj_VectorFieldSafeAllocate1
END INTERFACE

INTERFACE VectorFieldSafeAllocate
  MODULE PROCEDURE obj_VectorFieldSafeAllocate1
END INTERFACE VectorFieldSafeAllocate

!----------------------------------------------------------------------------
!                                                    Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-28
! summary: Finalizer of VectorField_
!
! Deallocates the data of `obj`. The compiler calls this routine when it
! destroys a `VectorField_` object.
!
! See also: [[obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(VectorField_), INTENT(INOUT) :: obj
    !! vector field
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Display the content of a vector field
!
! Displays the content of the vector field.
! It shows the data of the parent class, then `spaceCompo`.
!
! Examples
!
! - [test 1](|classes|VectorField/examples/Display_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field
    CHARACTER(*), INTENT(IN) :: msg
    !! message
    INTEGER(I4B), INTENT(IN), OPTIONAL :: unitno
    !! unit number
  END SUBROUTINE obj_Display
END INTERFACE

INTERFACE VectorFieldDisplay
  MODULE PROCEDURE obj_Display
END INTERFACE VectorFieldDisplay

!----------------------------------------------------------------------------
!                                                           Import@HDFMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-16
! summary: Import a vector field from an HDF5 file
!
! Reads a vector field from the group `group` of an HDF5 file.
! If `obj` already holds data, the routine deallocates it first.
!
! It reads the data of the parent class first. Then it reads two
! datasets.
!
! 1. `group/IntR0/spaceCompo`, the number of space components.
! 2. `group/IntR1/idofs`, the DOF indices of the components.
!
! In debug mode, the routine raises an error if a dataset is missing.
!
! @note
! The file does not store the FEDOFs. Pass them in `fedof` and
! `geofedof`, or in `fedofs` and `geofedofs`.
! @endnote
!
! Examples
!
! - [test 1](|classes|VectorField/examples/Export_test_1.F90)
!   exports a field and imports it back
!
! See also: [[obj_Export]]

INTERFACE
  MODULE SUBROUTINE obj_Import(obj, hdf5, group, fedof, fedofs, timefedof, &
                               timefedofs, geofedof, geofedofs)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field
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

!----------------------------------------------------------------------------
!                                                           Export@HDFMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-16
! summary: Export a vector field to an HDF5 file
!
! Writes the vector field to the group `group` of an HDF5 file.
! The routine does nothing if `obj` is not initiated.
!
! It writes the data of the parent class first. Then it writes two
! datasets.
!
! 1. `group/IntR0/spaceCompo`, the number of space components.
! 2. `group/IntR1/idofs`, the DOF indices of the components.
!
! Examples
!
! - [test 1](|classes|VectorField/examples/Export_test_1.F90)
!   exports a field and imports it back
!
! See also: [[obj_Import]]

INTERFACE VectorFieldExport
  MODULE SUBROUTINE obj_Export(obj, hdf5, group)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file
    CHARACTER(*), INTENT(IN) :: group
    !! group in the HDF5 file
  END SUBROUTINE obj_Export
END INTERFACE VectorFieldExport

!----------------------------------------------------------------------------
!                                  ExportHigherOrderNodeCoordToVTK@VTKMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-12
! summary: Export the field as the node coordinates of a high order
!   mesh
!
! Writes the field to a VTK file as the mesh of a higher order Lagrange
! FEDOF. The field `obj` holds the coordinates of the DOFs. The routine
! [[obj_SetHigherOrderNodeCoord]] can fill it.
!
! The routine writes the following parts.
!
! 1. The points of an unstructured grid, one for each DOF.
! 2. The cells, with the VTK Lagrange cell types and the connectivity
!    of the FEDOF of `obj`. The routine skips this part if `content`
!    is false.
!
! If `vtk` is not initiated, the routine opens a new binary appended
! unstructured grid file named `filename`. In this case, you must give
! `filename`.
!
! If `opentag` is true, the routine writes the opening tag of the piece
! before the points. If `closetag` is true, it writes the closing tag
! and closes the file at the end.
!
! Changes:
!   - 2026-12-20: It writes only the active elements as cells.
!
! Examples
!
! - [test 1](|classes|VectorField/examples/ExportHigherOrderNodeCoordToVTK_test_1.F90)
!
! See also: [[obj_SetHigherOrderNodeCoord]]

INTERFACE
  MODULE SUBROUTINE obj_ExportHigherOrderNodeCoordToVTK(obj, vtk, filename, &
                                                        opentag, content, &
                                                        closetag)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field of node coordinates
    TYPE(VTKFile_), INTENT(INOUT) :: vtk
    !! VTK file
    CHARACTER(*), INTENT(IN), OPTIONAL :: filename
    !! file name, required if `vtk` is not initiated
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: opentag
    !! if true, write the opening tag of the piece, default is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: closetag
    !! if true, write the closing tag and close the file, default is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: content
    !! if true, write the cells, default is true
  END SUBROUTINE obj_ExportHigherOrderNodeCoordToVTK
END INTERFACE

!----------------------------------------------------------------------------
!                                                              Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Set the vector of one node
!
! Sets all components of the node `globalNode` from `VALUE`.
! Component `c` of the node becomes `scale * VALUE(c)`.
!
! If `addContribution` is true, the routine adds `scale * VALUE(c)` to
! the current value instead.
!
! `SIZE(VALUE)` must be equal to `spaceCompo`.
!
! @note
! `islocal` must be true. In debug mode, the routine raises an error if
! `islocal` is false.
! @endnote
!
! @note
! In debug mode, the routine raises an error if the field has the
! constant field type.
! @endnote
!
! Examples
!
! - [test 1](|classes|VectorField/examples/Set_test_1.F90)
!   also shows [[obj_Set7]], [[obj_Set10]] and [[obj_Set12]]
!
! See also: [[obj_Get1]], [[obj_Set7]], [[obj_Set10]], [[obj_Set12]]

INTERFACE
  MODULE SUBROUTINE obj_Set1(obj, globalNode, islocal, VALUE, scale, &
                             addContribution)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! node number
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true, `globalNode` is a local node number
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! vector value, `SIZE(VALUE) = spaceCompo`
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! scale factor, default is 1
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! if true, add to the current values, default is false (set)
  END SUBROUTINE obj_Set1
END INTERFACE

!----------------------------------------------------------------------------
!                                                              Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Set the vector of all nodes
!
! Sets the same vector at every node of the field.
! Component `c` of every node becomes `scale * VALUE(c)`.
!
! If `addContribution` is true, the routine adds `scale * VALUE(c)` to
! the current values instead.
!
! `SIZE(VALUE)` must be equal to `spaceCompo`.
!
! @note
! Do not call this routine for a field with the constant field type.
! In debug mode, it raises an error.
! @endnote
!
! Examples
!
! - [test 1](|classes|VectorField/examples/Set_test_2.F90)
!
! See also: [[obj_Set12]]

INTERFACE
  MODULE SUBROUTINE obj_Set2(obj, VALUE, scale, addContribution)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! vector value, `SIZE(VALUE) = spaceCompo`
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! scale factor, default is 1
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! if true, add to the current values, default is false (set)
  END SUBROUTINE obj_Set2
END INTERFACE

!----------------------------------------------------------------------------
!                                                              Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Set one component of all nodes to a value
!
! Sets one space component at every node to a single value.
! Component `spaceCompo` of every node becomes `scale * VALUE`.
!
! If `addContribution` is true, the routine adds `scale * VALUE` to the
! current values instead.
!
! The other components do not change.
!
! @note
! In debug mode, the routine raises an error if `spaceCompo` is larger
! than `obj%spaceCompo`. It also raises an error for a field with the
! constant field type.
! @endnote
!
! Examples
!
! - [test 1](|classes|VectorField/examples/Set_test_3.F90)
!   also shows [[obj_Set5]] and [[obj_Set9]]
!
! See also: [[obj_Set5]], [[obj_Set9]], [[obj_Get4]]

INTERFACE
  MODULE SUBROUTINE obj_Set3(obj, VALUE, spaceCompo, scale, addContribution)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field
    REAL(DFP), INTENT(IN) :: VALUE
    !! value for every node
    INTEGER(I4B), INTENT(IN) :: spaceCompo
    !! space component, `1 <= spaceCompo <= obj%spaceCompo`
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! scale factor, default is 1
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! if true, add to the current values, default is false (set)
  END SUBROUTINE obj_Set3
END INTERFACE

!----------------------------------------------------------------------------
!                                                              Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Set all the values from a rank 2 array
!
! Sets the values of all nodes from a rank 2 array.
! Argument `storageFMT` sets the layout of `VALUE`.
!
! 1. If `storageFMT` is `TypeFieldOpt%storageFormatNodes`, `VALUE(c, i)`
!    is component `c` of node `i`. The shape of `VALUE` is
!    `[spaceCompo, tNodes]`.
! 2. If `storageFMT` is `TypeFieldOpt%storageFormatDOF`, `VALUE(i, c)`
!    is component `c` of node `i`. The shape of `VALUE` is
!    `[tNodes, spaceCompo]`.
!
! Here `tNodes` is the number of nodes of the field.
! Each entry becomes `scale * VALUE`.
! If `addContribution` is true, the routine adds `scale * VALUE` to the
! current entries instead.
!
! In debug mode, the routine checks the shape of `VALUE`.
!
! Examples
!
! - [test 1](|classes|VectorField/examples/Set_test_4.F90)
!   also shows [[obj_Set8]]
!
! See also: [[obj_Set8]], [[obj_Get2]], [[obj_Get3]]

INTERFACE
  MODULE SUBROUTINE obj_Set4(obj, VALUE, storageFMT, scale, addContribution)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field
    REAL(DFP), INTENT(IN) :: VALUE(:, :)
    !! values of all nodes, the shape depends on `storageFMT`
    INTEGER(I4B), INTENT(IN) :: storageFMT
    !! `TypeFieldOpt%storageFormatNodes`:
    !! `SHAPE(VALUE) = [spaceCompo, tNodes]`
    !!
    !! `TypeFieldOpt%storageFormatDOF`:
    !! `SHAPE(VALUE) = [tNodes, spaceCompo]`
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! scale factor, default is 1
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! if true, add to the current values, default is false (set)
  END SUBROUTINE obj_Set4
END INTERFACE

!----------------------------------------------------------------------------
!                                                              Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Set one component of all nodes from a vector
!
! Sets one space component at all nodes from a vector.
! Component `spaceCompo` of node `i` becomes `scale * VALUE(i)`.
!
! If `addContribution` is true, the routine adds `scale * VALUE(i)` to
! the current value instead.
!
! `SIZE(VALUE)` must be equal to the number of nodes of the field.
! In debug mode, the routine checks this size.
!
! Examples
!
! - [test 1](|classes|VectorField/examples/Set_test_3.F90)
!
! See also: [[obj_Set3]], [[obj_Set9]]

INTERFACE
  MODULE SUBROUTINE obj_Set5(obj, VALUE, spaceCompo, scale, addContribution)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! one value for each node, `SIZE(VALUE) = tNodes`
    INTEGER(I4B), INTENT(IN) :: spaceCompo
    !! space component, `1 <= spaceCompo <= obj%spaceCompo`
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! scale factor, default is 1
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! if true, add to the current values, default is false (set)
  END SUBROUTINE obj_Set5
END INTERFACE

!----------------------------------------------------------------------------
!                                                              Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Set one component from another node field
!
! Sets one space component at all nodes from another node field.
! The field `VALUE` has one value for each node. It can be, for
! example, a `ScalarField_` on the same FEDOF.
!
! Component `spaceCompo` of all nodes becomes `scale * VALUE`.
! If `addContribution` is true, the routine adds `scale * VALUE` to the
! current values instead.
!
! The size of `VALUE` must be equal to the number of nodes of
! `spaceCompo`. The engines of `obj` and `VALUE` can differ.
!
! Changes:
!   - 2026-11-15: implemented (it raised a WIP error); VALUE is
!     INTENT(INOUT), as required by SetMultiple5
!
! Examples
!
! - [test 1](|classes|VectorField/examples/Set_test_7.F90)
!
! See also: [[obj_Set5]], [[AbstractNodeField_:obj_SetMultiple5]]

INTERFACE
  MODULE SUBROUTINE obj_Set6(obj, VALUE, spaceCompo, scale, addContribution)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field
    CLASS(AbstractNodeField_), INTENT(INOUT) :: VALUE
    !! node field with one value for each node of `spaceCompo`
    INTEGER(I4B), INTENT(IN) :: spaceCompo
    !! space component of `obj`, `1 <= spaceCompo <= obj%spaceCompo`
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! scale, default 1
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! add (true) or set (false, default)
  END SUBROUTINE obj_Set6
END INTERFACE

!----------------------------------------------------------------------------
!                                                              Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Set the same vector at the selected nodes
!
! Sets the same vector at every node listed in `globalNode`.
! Component `c` of each listed node becomes `scale * VALUE(c)`.
!
! If `addContribution` is true, the routine adds `scale * VALUE(c)` to
! the current value instead.
!
! `SIZE(VALUE)` must be equal to `spaceCompo`.
!
! @note
! `islocal` must be true. In debug mode, the routine raises an error if
! `islocal` is false.
! @endnote
!
! Examples
!
! - [test 1](|classes|VectorField/examples/Set_test_1.F90)
!
! See also: [[obj_Set1]]

INTERFACE
  MODULE SUBROUTINE obj_Set7(obj, VALUE, globalNode, islocal, scale, &
                             addContribution)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! node numbers
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true, `globalNode` holds local node numbers
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! vector value for every listed node, `SIZE(VALUE) = spaceCompo`
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! scale factor, default is 1
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! if true, add to the current values, default is false (set)
  END SUBROUTINE obj_Set7
END INTERFACE

!----------------------------------------------------------------------------
!                                                              Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Set the vectors of the selected nodes from a rank 2 array
!
! Sets the vectors of the nodes listed in `globalNode` from a rank 2
! array. Argument `storageFMT` sets the layout of `VALUE`.
!
! 1. If `storageFMT` is `TypeFieldOpt%storageFormatNodes`, `VALUE(c, j)`
!    is component `c` of node `globalNode(j)`. The shape of `VALUE` is
!    `[spaceCompo, SIZE(globalNode)]`.
! 2. If `storageFMT` is `TypeFieldOpt%storageFormatDOF`, `VALUE(j, c)`
!    is component `c` of node `globalNode(j)`. The shape of `VALUE` is
!    `[SIZE(globalNode), spaceCompo]`.
!
! Each entry becomes `scale * VALUE`.
! If `addContribution` is true, the routine adds `scale * VALUE` to the
! current entries instead.
!
! In debug mode, the routine checks the shape of `VALUE`.
!
! @note
! `islocal` must be true. In debug mode, the routine raises an error if
! `islocal` is false.
! @endnote
!
! Examples
!
! - [test 1](|classes|VectorField/examples/Set_test_4.F90)
!
! See also: [[obj_Set4]]

INTERFACE
  MODULE SUBROUTINE obj_Set8(obj, globalNode, islocal, VALUE, scale, &
                             addContribution, storageFMT)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! node numbers
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true, `globalNode` holds local node numbers
    REAL(DFP), INTENT(IN) :: VALUE(:, :)
    !! values of the listed nodes, the shape depends on `storageFMT`
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! scale factor, default is 1
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! if true, add to the current values, default is false (set)
    INTEGER(I4B), INTENT(IN) :: storageFMT
    !! `TypeFieldOpt%storageFormatNodes`:
    !! `SHAPE(VALUE) = [spaceCompo, SIZE(globalNode)]`
    !!
    !! `TypeFieldOpt%storageFormatDOF`:
    !! `SHAPE(VALUE) = [SIZE(globalNode), spaceCompo]`
  END SUBROUTINE obj_Set8
END INTERFACE

!----------------------------------------------------------------------------
!                                                              Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Set one component of the selected nodes
!
! Sets one space component at the nodes listed in `globalNode`.
! Component `spaceCompo` of node `globalNode(j)` becomes
! `scale * VALUE(j)`.
!
! If `addContribution` is true, the routine adds `scale * VALUE(j)` to
! the current value instead.
!
! `SIZE(VALUE)` must be equal to `SIZE(globalNode)`.
!
! @note
! `islocal` must be true. In debug mode, the routine raises an error if
! `islocal` is false.
! @endnote
!
! Examples
!
! - [test 1](|classes|VectorField/examples/Set_test_3.F90)
!
! See also: [[obj_Set3]]

INTERFACE
  MODULE SUBROUTINE obj_Set9(obj, VALUE, globalNode, islocal, spaceCompo, &
                             scale, addContribution)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! one value for each listed node, `SIZE(VALUE) = SIZE(globalNode)`
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! node numbers
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true, `globalNode` holds local node numbers
    INTEGER(I4B), INTENT(IN) :: spaceCompo
    !! space component, `1 <= spaceCompo <= obj%spaceCompo`
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! scale factor, default is 1
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! if true, add to the current values, default is false (set)
  END SUBROUTINE obj_Set9
END INTERFACE

!----------------------------------------------------------------------------
!                                                              Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Set one component of one node
!
! Sets one component of one node.
! Component `spaceCompo` of the node `globalNode` becomes
! `scale * VALUE`.
!
! If `addContribution` is true, the routine adds `scale * VALUE` to the
! current value instead.
!
! @note
! `islocal` must be true. In debug mode, the routine raises an error if
! `islocal` is false.
! @endnote
!
! Examples
!
! - [test 1](|classes|VectorField/examples/Set_test_1.F90)
!
! See also: [[obj_Set1]]

INTERFACE
  MODULE SUBROUTINE obj_Set10(obj, VALUE, globalNode, islocal, spaceCompo, &
                              scale, addContribution)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field
    REAL(DFP), INTENT(IN) :: VALUE
    !! value to set
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! node number
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true, `globalNode` is a local node number
    INTEGER(I4B), INTENT(IN) :: spaceCompo
    !! space component, `1 <= spaceCompo <= obj%spaceCompo`
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! scale factor, default is 1
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! if true, add to the current values, default is false (set)
  END SUBROUTINE obj_Set10
END INTERFACE

!----------------------------------------------------------------------------
!                                                              Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Set the selected nodes by using an FEVariable
!
! Sets the vectors of the nodes listed in `globalNode` from a vector,
! nodal FEVariable. The type of `VALUE` decides what happens.
!
! 1. If `VALUE` is constant, the routine sets its vector at every listed
!    node. This is the same as [[obj_Set7]].
! 2. If `VALUE` is a space variable, its column `j` is the vector of
!    node `globalNode(j)`. The shape of `VALUE` is
!    `[spaceCompo, SIZE(globalNode)]`.
!
! Any other type of `VALUE` is not handled. In debug mode, the routine
! then raises an error.
!
! In debug mode, the routine also checks that the vectors of `VALUE`
! have `spaceCompo` components.
!
! Each entry becomes `scale * VALUE`.
! If `addContribution` is true, the routine adds `scale * VALUE` to the
! current entries instead.
!
! @note
! The field must not be a constant field. In debug mode, the routine
! raises an error for a constant field.
! @endnote
!
! Examples
!
! - [test 1](|classes|VectorField/examples/Set_test_5.F90)
!   also shows [[obj_Get6]] and [[obj_GetFeVariable]]
!
! See also: [[obj_Get6]], [[obj_GetFeVariable]]

INTERFACE
  MODULE SUBROUTINE obj_Set11(obj, VALUE, globalNode, islocal, scale, &
                              addContribution)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field
    TYPE(FEVariable_), INTENT(IN) :: VALUE
    !! vector, nodal FEVariable, constant or space
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! node numbers
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true, `globalNode` holds local node numbers
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! scale factor, default is 1
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! if true, add to the current values, default is false (set)
  END SUBROUTINE obj_Set11
END INTERFACE

!----------------------------------------------------------------------------
!                                                              Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Set all the values to one value
!
! Sets every value of the field to `scale * VALUE`.
! This covers all components at all nodes.
!
! If `addContribution` is true, it adds `scale * VALUE` to the current
! values instead.
!
! Examples
!
! - [test 1](|classes|VectorField/examples/Set_test_1.F90)
!
! See also: [[obj_Set1]], [[AbstractNodeField_:SetAll]]

INTERFACE
  MODULE SUBROUTINE obj_Set12(obj, VALUE, scale, addContribution)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field
    REAL(DFP), INTENT(IN) :: VALUE
    !! value
    REAL(DFP), INTENT(IN), OPTIONAL :: scale
    !! scale factor, default is 1
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: addContribution
    !! if true, add to the current values, default is false (set)
  END SUBROUTINE obj_Set12
END INTERFACE

!----------------------------------------------------------------------------
!                                                              Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-29
! summary: Copy the values of another vector field
!
! Copies all values of the vector field `VALUE` into `obj`.
! The two fields must have the same size.
! They can use different engines, native or LIS.
!
! To copy the other way, call `Get` with a vector field ([[obj_Get7]]).
!
! @warning
! Do not write `obj = VALUE`. It is the intrinsic assignment, which
! copies the FEDOF pointers and `lis_ptr` without copying the values.
! @endwarning
!
! Changes:
!   - 2026-11-14: `VALUE` can be a `VectorFieldLis_`. Before, the routine
!     accepted the exact type `VectorField_` and nothing else. Other
!     types raised an error in debug mode or got no copy.
!   - 2026-11-17: bound to `ASSIGNMENT(=)`. Before, `obj = VALUE` was the
!     intrinsic assignment. It copied the FEDOF pointers and `lis_ptr`.
!   - 2026-11-18: no longer bound to `ASSIGNMENT(=)`, because `VALUE` is
!     `INTENT(INOUT)`. The `Get` methods take `obj` as `INTENT(INOUT)`.
!     Use `CALL obj%Set(VALUE=...)`. Now `obj = VALUE` is the intrinsic
!     assignment, a shallow copy of the FEDOF pointers and `lis_ptr`.
!     Do not use it.
!
! Examples
!
! - [test 1](|classes|VectorField/examples/Set_test_6.F90)
!   also shows [[obj_Get7]]
!
! See also: [[obj_Get7]]

INTERFACE
  MODULE SUBROUTINE obj_Set13(obj, VALUE)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field that receives the values
    CLASS(VectorField_), INTENT(INOUT) :: VALUE
    !! vector field to copy, any engine (native or LIS);
    !! must not be the same object as `obj`
  END SUBROUTINE obj_Set13
END INTERFACE

!----------------------------------------------------------------------------
!                                                    SetByFunction@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-19
! summary: Set the vector field by using a user function
!
! Sets the values of the field from a user function.
! The function gives the value at a point `(x, y, z, time)`.
!
! 1. If `func` is a vector function, it sets all space components.
! 2. If `func` is a scalar function, it sets the component `spaceCompo`
!    and leaves the others unchanged. You must then pass `spaceCompo`.
!
! For each element, the routine computes the DOF values from `func` and
! sets them in `obj`. For Lagrange polynomials, these are the values of
! `func` at the interpolation points.
!
! The time is `times(1)`. If `times` is absent, the time is 0.
!
! @note
! In debug mode, the routine raises an error if `func` returns neither a
! scalar nor a vector.
! @endnote
!
! Changes:
!   - 2026-12-20: It skips inactive elements.
!   - 2025-11-12: scalar and vector functions (Shion Shimizu)
!
! Examples
!
! - [test 1](|classes|VectorField/examples/SetByFunction_test_1.F90)
!   with a vector function and a scalar function
! - [test 2](|classes|VectorField/examples/SetByFunction_test_2.F90)
!   with order 3 Lagrange on triangles
! - [test 2](|classes|VectorField/examples/ApplyBodySource_test_2.F90)
!   with an inactive element
!
! See also: [[obj_SetLagrangeDOF]]

INTERFACE
  MODULE SUBROUTINE obj_SetByFunction(obj, func, times, ivar, idof, &
                                      spaceCompo, timeCompo)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field
    CLASS(UserFunction_), INTENT(INOUT) :: func
    !! user function, scalar or vector
    REAL(DFP), INTENT(IN), OPTIONAL :: times(:)
    !! time, the routine reads `times(1)`, default is 0
    INTEGER(I4B), INTENT(IN), OPTIONAL :: ivar
    !! not used
    INTEGER(I4B), INTENT(IN), OPTIONAL :: idof
    !! not used
    INTEGER(I4B), INTENT(IN), OPTIONAL :: spaceCompo
    !! space component, needed when `func` is a scalar function
    INTEGER(I4B), INTENT(IN), OPTIONAL :: timeCompo
    !! not used
  END SUBROUTINE obj_SetByFunction
END INTERFACE

!----------------------------------------------------------------------------
!                                          SetHigherOrderNodeCoord@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-12
! summary: Set the field to the coordinates of the DOFs
!
! Sets each DOF of the field to its physical coordinates.
! The loop runs over the active elements, and for each element:
!
! 1. It computes the interpolation points of `obj%fedof` in the
!    physical element. The order and `ipType` of the element define
!    them.
! 2. It sets these points as the values of the DOFs of the element.
!
! Say `obj%fedof` is Lagrange and its order is higher than the mesh
! order. Then `obj` holds the node coordinates of the higher order mesh.
! [[obj_ExportHigherOrderNodeCoordToVTK]] uses them.
!
! Examples
!
! - [test 1](|classes|VectorField/examples/SetHigherOrderNodeCoord_test_1.F90)
!
! See also: [[obj_ExportHigherOrderNodeCoordToVTK]]

INTERFACE
  MODULE SUBROUTINE obj_SetHigherOrderNodeCoord(obj)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field, on return its values are the DOF coordinates
  END SUBROUTINE obj_SetHigherOrderNodeCoord
END INTERFACE

!----------------------------------------------------------------------------
!                                                   SetLagrangeDOF@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-12
! summary: Set the Lagrange DOFs of obj from another vector field
!
! Sets the Lagrange DOFs of `obj` by interpolating `obj2`.
! The loop runs over the active elements, and for each element:
!
! 1. It interpolates `obj2` at the interpolation points of `obj`.
!    The order and `ipType` of the element in `obj%fedof` define them.
! 2. It sets the values of all components as the Lagrange DOFs of `obj`.
!
! The field `obj` must use Lagrange polynomials.
! The field `obj2` can use any basis.
! Both fields must have the same `spaceCompo`.
! Their meshes must have the same number of elements.
! In debug mode, the routine checks these two conditions.
!
! Changes:
!   - 2026-12-20: The DOFs follow the orientation of each element of `obj`,
!     and `spaceCompo` can differ from the dimension of the mesh.
!
! Examples
!
! - [test 1](|classes|VectorField/examples/SetLagrangeDOF_test_1.F90)
!
! See also: [[obj_SetByFunction]]

INTERFACE
  MODULE SUBROUTINE obj_SetLagrangeDOF(obj, obj2)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field that receives the Lagrange DOFs
    CLASS(VectorField_), INTENT(INOUT) :: obj2
    !! vector field to interpolate
  END SUBROUTINE obj_SetLagrangeDOF
END INTERFACE

!----------------------------------------------------------------------------
!                                                              Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Get the vector of one node or one component of all nodes
!
! Returns the vector of one node, or one component of all nodes.
! Pass one of `globalNode` and `spaceCompo`, not both.
!
! 1. With `globalNode`, `VALUE(1:spaceCompo)` is the vector of that
!    node, and `tsize` is `spaceCompo`.
! 2. With `spaceCompo`, `VALUE(1:tNodes)` is that component at all
!    nodes, and `tsize` is `tNodes`.
!
! Here `tNodes` is the number of nodes of the field.
! In debug mode, the routine checks the arguments and the size of
! `VALUE`.
!
! See also: [[obj_Set1]], [[obj_Set2]], [[obj_Get4]]

INTERFACE
  MODULE SUBROUTINE obj_Get1(obj, VALUE, tsize, globalNode, spaceCompo)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! values, large enough for `tsize` entries
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `VALUE`
    INTEGER(I4B), INTENT(IN), OPTIONAL :: globalNode
    !! local node number, give it to get the vector of one node
    INTEGER(I4B), INTENT(IN), OPTIONAL :: spaceCompo
    !! space component, give it to get one component of all nodes
  END SUBROUTINE obj_Get1
END INTERFACE

!----------------------------------------------------------------------------
!                                                              Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Get all the values in a rank 2 array
!
! Returns the vectors of all nodes in a rank 2 array.
! Argument `storageFMT` sets the layout of `VALUE`.
!
! 1. If `storageFMT` is `TypeFieldOpt%storageFormatNodes`, `VALUE(c, i)`
!    is component `c` of node `i`. Then `nrow` is `spaceCompo` and
!    `ncol` is `tNodes`.
! 2. If `storageFMT` is `TypeFieldOpt%storageFormatDOF`, `VALUE(i, c)`
!    is component `c` of node `i`. Then `nrow` is `tNodes` and `ncol`
!    is `spaceCompo`.
!
! Here `tNodes` is the number of nodes of the field.
! If `force3D` is true, each vector has at least three components. The
! extra components are zero, and 3 replaces `spaceCompo` in the sizes
! above.
!
! In debug mode, the routine checks that `VALUE` is large enough.
!
! Changes:
!   - 2026-12-20: `force3D` is used. Before, it had no effect.
!
! Examples
!
! - [test 1](|classes|VectorField/examples/Get_test_1.F90)
!   with and without `force3D`
!
! See also: [[obj_Set4]], [[obj_Get3]]

INTERFACE
  MODULE SUBROUTINE obj_Get2(obj, VALUE, nrow, ncol, storageFMT, force3D)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field
    REAL(DFP), INTENT(INOUT) :: VALUE(:, :)
    !! values of all nodes, the shape depends on `storageFMT`
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written in `VALUE`
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written in `VALUE`
    INTEGER(I4B), INTENT(IN) :: storageFMT
    !! `TypeFieldOpt%storageFormatNodes`:
    !! `nrow = spaceCompo`, `ncol = tNodes`
    !!
    !! `TypeFieldOpt%storageFormatDOF`:
    !! `nrow = tNodes`, `ncol = spaceCompo`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: force3D
    !! not used
  END SUBROUTINE obj_Get2
END INTERFACE

!----------------------------------------------------------------------------
!                                                              Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Get the vectors of the selected nodes in a rank 2 array
!
! Returns the vectors of the nodes listed in `globalNode` in a rank 2
! array. Argument `storageFMT` sets the layout of `VALUE`.
!
! 1. If `storageFMT` is `TypeFieldOpt%storageFormatNodes`, `VALUE(c, j)`
!    is component `c` of node `globalNode(j)`. Then `nrow` is
!    `spaceCompo` and `ncol` is `SIZE(globalNode)`.
! 2. If `storageFMT` is `TypeFieldOpt%storageFormatDOF`, `VALUE(j, c)`
!    is component `c` of node `globalNode(j)`. Then `nrow` is
!    `SIZE(globalNode)` and `ncol` is `spaceCompo`.
!
! If `force3D` is true, each vector has at least three components. The
! extra components are zero, and 3 replaces `spaceCompo` in the sizes
! above.
!
! In debug mode, the routine checks that `VALUE` is large enough.
!
! @note
! `islocal` must be true. In debug mode, the routine raises an error if
! `islocal` is false.
! @endnote
!
! Changes:
!   - 2026-12-20: `force3D` is used. Before, it had no effect.
!
! Examples
!
! - [test 1](|classes|VectorField/examples/Get_test_1.F90)
!   with and without `force3D`
!
! See also: [[obj_Get2]], [[obj_Set8]]

INTERFACE
  MODULE SUBROUTINE obj_Get3(obj, VALUE, nrow, ncol, storageFMT, globalNode, &
                             islocal, force3D)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field
    REAL(DFP), INTENT(INOUT) :: VALUE(:, :)
    !! values of the listed nodes, the shape depends on `storageFMT`
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written in `VALUE`
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written in `VALUE`
    INTEGER(I4B), INTENT(IN) :: storageFMT
    !! `TypeFieldOpt%storageFormatNodes`:
    !! `nrow = spaceCompo`, `ncol = SIZE(globalNode)`
    !!
    !! `TypeFieldOpt%storageFormatDOF`:
    !! `nrow = SIZE(globalNode)`, `ncol = spaceCompo`
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! node numbers
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true, `globalNode` holds local node numbers
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: force3D
    !! not used
  END SUBROUTINE obj_Get3
END INTERFACE

!----------------------------------------------------------------------------
!                                                              Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Get one component of the selected nodes
!
! Returns one space component at the nodes listed in `globalNode`.
! `VALUE(j)` is component `spaceCompo` of node `globalNode(j)`.
! On return, `tsize` is `SIZE(globalNode)`.
!
! @note
! `islocal` must be true. In debug mode, the routine raises an error if
! `islocal` is false.
! @endnote
!
! See also: [[obj_Set3]], [[obj_Get1]]

INTERFACE
  MODULE SUBROUTINE obj_Get4(obj, VALUE, tsize, globalNode, islocal, &
                             spaceCompo)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! one value for each listed node, `SIZE(VALUE) >= SIZE(globalNode)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `VALUE`
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! node numbers
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true, `globalNode` holds local node numbers
    INTEGER(I4B), INTENT(IN) :: spaceCompo
    !! space component, `1 <= spaceCompo <= obj%spaceCompo`
  END SUBROUTINE obj_Get4
END INTERFACE

!----------------------------------------------------------------------------
!                                                              Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Get one component of one node
!
! Returns component `spaceCompo` of the node `globalNode` in `VALUE`.
!
! @note
! `islocal` must be true. In debug mode, the routine raises an error if
! `islocal` is false.
! @endnote
!
! In debug mode, the routine also checks that `obj%IsInitiated()` is true
! and that `spaceCompo` is not larger than `obj%spaceCompo`.
!
! Examples
!
! - [test 1](|classes|VectorField/examples/Set_test_1.F90)
!
! See also: [[obj_Set10]], [[obj_Get1]]

INTERFACE
  MODULE SUBROUTINE obj_Get5(obj, VALUE, globalNode, islocal, spaceCompo)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field
    REAL(DFP), INTENT(INOUT) :: VALUE
    !! value of the component
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! node number
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true, `globalNode` is a local node number
    INTEGER(I4B), INTENT(IN) :: spaceCompo
    !! space component, `1 <= spaceCompo <= obj%spaceCompo`
  END SUBROUTINE obj_Get5
END INTERFACE

!----------------------------------------------------------------------------
!                                                              Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Get the vectors of the selected nodes in an FEVariable
!
! Returns the vectors of the nodes listed in `globalNode` as a vector,
! nodal, space FEVariable. Column `j` of `VALUE` is the vector of node
! `globalNode(j)`. This does the same as [[obj_GetFeVariable]].
!
! @note
! `islocal` must be true. In debug mode, the routine raises an error if
! `islocal` is false.
! @endnote
!
! Examples
!
! - [test 1](|classes|VectorField/examples/Set_test_5.F90)
!   also shows [[obj_Set11]]
!
! See also: [[obj_GetFeVariable]], [[obj_Set11]]

INTERFACE
  MODULE SUBROUTINE obj_Get6(obj, VALUE, globalNode, islocal)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field
    TYPE(FEVariable_), INTENT(INOUT) :: VALUE
    !! vectors of the listed nodes, shape `[spaceCompo, SIZE(globalNode)]`
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! node numbers
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true, `globalNode` holds local node numbers
  END SUBROUTINE obj_Get6
END INTERFACE

!----------------------------------------------------------------------------
!                                                              Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-25
! summary: Copy the values into another vector field
!
! Copies all values of `obj` into the vector field `VALUE`.
! The two fields can use different engines, native or LIS.
! They must have the same size.
!
! In debug mode, the routine checks that `IsInitiated()` is true for both
! fields.
!
! Changes:
!   - 2026-11-15: uses `Set` ([[obj_Set13]]) instead of `COPY`. `COPY`
!     needs the same engine (#617).
!
! Examples
!
! - [test 1](|classes|VectorField/examples/Set_test_6.F90)
!   also shows [[obj_Set13]]
!
! See also: [[obj_Set13]]

INTERFACE
  MODULE SUBROUTINE obj_Get7(obj, VALUE)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field to copy
    CLASS(VectorField_), INTENT(INOUT) :: VALUE
    !! vector field that receives the values
  END SUBROUTINE obj_Get7
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GetFEVariable@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-28
! summary: Get the vectors of the selected nodes in an FEVariable
!
! Returns the vectors of the nodes listed in `globalNode` as a vector,
! nodal, space FEVariable.
! The shape of `VALUE` is `[spaceCompo, SIZE(globalNode)]`.
! Column `j` is the vector of node `globalNode(j)`.
!
! @note
! `islocal` must be true. In debug mode, the routine raises an error if
! `islocal` is false.
! @endnote
!
! Examples
!
! - [test 1](|classes|VectorField/examples/Set_test_5.F90)
!   also shows [[obj_Set11]]
!
! See also: [[obj_Get6]], [[obj_Set11]]

INTERFACE
  MODULE SUBROUTINE obj_GetFeVariable(obj, globalNode, islocal, VALUE, ivar)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field
    INTEGER(I4B), INTENT(IN) :: globalNode(:)
    !! node numbers
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! must be true, `globalNode` holds local node numbers
    TYPE(FEVariable_), INTENT(INOUT) :: VALUE
    !! vector, nodal, space FEVariable
    INTEGER(I4B), INTENT(IN), OPTIONAL :: ivar
    !! not used
  END SUBROUTINE obj_GetFeVariable
END INTERFACE

INTERFACE VectorFieldGetFEVariable
  MODULE PROCEDURE obj_GetFeVariable
END INTERFACE VectorFieldGetFEVariable

!----------------------------------------------------------------------------
!                                                     GetMeshField@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-11-04
! summary: Get the mesh field of the interpolated values
!
! Interpolates the vector field at the interpolation points of each
! element and stores the vectors in `meshField`.
! The `order` and `ipType` arguments define the points.
! The mesh field is a vector, nodal, space field.
!
! If `meshField` is not initiated, the routine initiates it from `obj`.
! The mesh field then has three rows, even when `obj` has fewer than
! three space components. The extra rows are zero.
!
! Changes:
!   - 2026-12-20: It skips inactive elements.
!
! Examples
!
! - [test 1](|classes|VectorField/examples/GetMeshField_test_1.F90)
!   with order 1 and order 2 on quadrangles
!
! See also: [[obj_GetVtkUnstructuredValue1]]

INTERFACE
  MODULE SUBROUTINE obj_GetMeshField(obj, meshField, order, ipType)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field
    CLASS(MeshField_), INTENT(INOUT) :: meshField
    !! mesh field that receives the vectors, one entry for each element
    INTEGER(I4B), INTENT(IN) :: order(3), ipType(3)
    !! order and type of the interpolation points
  END SUBROUTINE obj_GetMeshField
END INTERFACE

!----------------------------------------------------------------------------
!                                          GetVtkUnstructuredValue@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Vectors at the points of the VTK unstructured grid
!
! Returns the vector of `obj` at each point of the VTK unstructured grid.
! The order of the points is the same as in
! [[AbstractNodeField_:obj_GetVtkUnstructuredGridData1]].
!
! Cells do not share points. So `SIZE(VALUE, 2)` equals the sum of the
! element DOFs, `obj%fedof%GetSumElemTotalDOF()`.
!
! `VALUE` always has three rows, so that VTK readers such as ParaView
! treat it as a vector. The rows after `spaceCompo` are zero.
!
! The routine reallocates `VALUE` and allocates the work arrays for
! [[obj_GetVtkUnstructuredValue2]] itself.
!
! Examples
!
! - [test 1](|classes|VectorField/examples/GetVtkUnstructuredValue_test_1.F90)
!   with order 3 on quadrangles
! - [test 2](|classes|VectorField/examples/GetVtkUnstructuredValue_test_2.F90)
!   with order 3 on triangles
!
! See also: [[obj_GetVtkUnstructuredValue2]],
! [[VtkHDF5File_:obj_WritePointData2]]

INTERFACE
  MODULE SUBROUTINE obj_GetVtkUnstructuredValue1(obj, VALUE)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: VALUE(:, :)
    !! vectors at the points of the grid, shape (3, number of points)
  END SUBROUTINE obj_GetVtkUnstructuredValue1
END INTERFACE

!----------------------------------------------------------------------------
!                                          GetVtkUnstructuredValue@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Vectors at the points of the VTK unstructured grid
!   (no allocation)
!
! Returns the vector of `obj` at each point of the VTK unstructured grid.
! This does the same as [[obj_GetVtkUnstructuredValue1]].
! The caller gives `VALUE` and the work arrays, so the routine allocates
! nothing.
!
! For each active element, the routine interpolates the nodal vectors of
! `obj` at the VTK points of the cell. These are the interpolation
! points of the cell order.
!
! `VALUE` has three rows. The rows after `spaceCompo` are zero.
!
! @note
! The routine fixes the orientation of the element in its connectivity.
! This works for Lagrange elements on quadrangles and triangles. The
! other element types are not supported yet.
! @endnote
!
! In debug mode, the routine checks the sizes of `VALUE` and of the work
! arrays.
!
! Examples
!
! - [test 1](|classes|VectorField/examples/GetVtkUnstructuredValue_test_1.F90)
!   with order 3 on quadrangles
! - [test 2](|classes|VectorField/examples/GetVtkUnstructuredValue_test_2.F90)
!   with order 3 on triangles
!
! See also: [[obj_GetVtkUnstructuredValue1]]

INTERFACE
  MODULE SUBROUTINE obj_GetVtkUnstructuredValue2(obj, VALUE, nrow, ncol, &
                                                 refElemCoord, xij, &
                                                 nodalValue, fecon)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field
    REAL(DFP), INTENT(INOUT) :: VALUE(:, :)
    !! vectors at the points of the grid, `SIZE(VALUE, 1) >= 3` and
    !! `SIZE(VALUE, 2) >= obj%fedof%GetSumElemTotalDOF()`
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written in `VALUE`, always 3
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns (points) written in `VALUE`
    REAL(DFP), INTENT(INOUT) :: refElemCoord(:, :)
    !! temporary storage for nodal coordinate of reference element
    !! size should be at least `(3, maxNNE)`
    REAL(DFP), INTENT(INOUT) :: xij(:, :)
    !! temporary storage for nodal coordinate of interpolation points
    !! size should be at least `(4, maxCon)`. The routine uses this
    !! array to construct the quadrature points
    REAL(DFP), INTENT(INOUT) :: nodalValue(:, :)
    !! temporary storage for element level nodal vectors of obj
    !! size should be at least `(spaceCompo, maxCon)`
    INTEGER(I4B), INTENT(INOUT) :: fecon(:)
    !! temporary storage for connectivity of an element
    !! size should be at least `maxCon`
  END SUBROUTINE obj_GetVtkUnstructuredValue2
END INTERFACE

!----------------------------------------------------------------------------
!                                                 ApplyDirichletBC@DBCMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-01-22
! summary: Apply a Dirichlet boundary condition
!
! Applies one Dirichlet boundary condition to the field.
! The boundary condition `dbc` gives the constrained nodes and their
! values at the time `times`. The routine sets these values in the
! component `dbc%GetDOFNo()` of `obj`. The other components do not change.
!
! In debug mode, the routine checks that `dbc%GetDOFNo()` is not larger
! than `obj%spaceCompo`.
!
! Examples
!
! - [test 1](|classes|VectorField/examples/ApplyDirichletBC_test_1.F90)
!   with an internal list, a vector of pointers and a single condition
!
! See also: [[obj_ApplyDirichletBC2]], [[obj_ApplyDirichletBC3]]

INTERFACE
  MODULE SUBROUTINE obj_ApplyDirichletBC1(obj, dbc, times)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field
    CLASS(DirichletBC_), INTENT(INOUT) :: dbc
    !! Dirichlet boundary condition
    REAL(DFP), INTENT(IN), OPTIONAL :: times
    !! time for the values of `dbc`
  END SUBROUTINE obj_ApplyDirichletBC1
END INTERFACE

!----------------------------------------------------------------------------
!                                                 ApplyDirichletBC@DBCMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-01-22
! summary: Apply a list of Dirichlet boundary conditions
!
! Applies a list of Dirichlet boundary conditions to the field.
! For each pointer in `dbc`, the routine does what [[obj_ApplyDirichletBC1]]
! does. It skips the pointers that are not associated.
! The conditions apply in the order of the list.
! A later condition overwrites an earlier one at the same node and
! component.
!
! Examples
!
! - [test 1](|classes|VectorField/examples/ApplyDirichletBC_test_1.F90)
!
! See also: [[obj_ApplyDirichletBC1]], [[obj_ApplyDirichletBC3]]

INTERFACE
  MODULE SUBROUTINE obj_ApplyDirichletBC2(obj, dbc, times)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field
    TYPE(DirichletBCPointer_), INTENT(INOUT) :: dbc(:)
    !! Dirichlet boundary conditions
    REAL(DFP), INTENT(IN), OPTIONAL :: times
    !! time for the values of `dbc`
  END SUBROUTINE obj_ApplyDirichletBC2
END INTERFACE

!----------------------------------------------------------------------------
!                                                 ApplyDirichletBC@DBCMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-01-22
! summary: Apply the Dirichlet boundary conditions of the field
!
! Applies the Dirichlet boundary conditions stored in the field.
! These are the conditions in `obj%dbc`.
! The routine does what [[obj_ApplyDirichletBC2]] does with this list.
!
! Changes:
!   - 2026-12-20: It does nothing if the field has no Dirichlet boundary
!     condition.
!
! Examples
!
! - [test 1](|classes|VectorField/examples/ApplyDirichletBC_test_1.F90)
! - [test 2](|classes|VectorField/examples/ApplyDirichletBC_test_2.F90)
!   a field without boundary conditions
!
! See also: [[obj_ApplyDirichletBC1]], [[obj_ApplyDirichletBC2]]

INTERFACE
  MODULE SUBROUTINE obj_ApplyDirichletBC3(obj, times)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field
    REAL(DFP), INTENT(IN), OPTIONAL :: times
    !! time for the values of `obj%dbc`
  END SUBROUTINE obj_ApplyDirichletBC3
END INTERFACE

!----------------------------------------------------------------------------
!                                         ApplyPointNeumannBC@PointNBCMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-11-06
! summary: Add the point Neumann boundary conditions
!
! Adds the point Neumann boundary conditions of the field to `obj`.
! The conditions are the ones stored in `obj%nbc_point`.
!
! For each condition, the routine does these steps.
!
! 1. It gets the node numbers and the values of the condition at the time
!    `times`.
! 2. It adds `scale * value` to the values at these nodes.
!
! The routine adds the values to the component `nbc%GetDOFNo()`, where
! `nbc` is the condition. The other components do not change. The
! routine skips a condition that is not associated.
!
! In debug mode, the routine checks that `nbc%GetDOFNo()` is not larger
! than `obj%spaceCompo`.
!
! Changes:
!   - 2026-12-20: It does nothing if the field has no point Neumann
!     boundary condition.
!
! Examples
!
! - [test 1](|classes|VectorField/examples/ApplyPointNeumannBC_test_1.F90)
!   with two conditions, and with `scale` 1 and 0.5
! - [test 2](|classes|VectorField/examples/ApplyDirichletBC_test_2.F90)
!   a field without boundary conditions
!
! See also: [[obj_ApplySurfaceNeumannBC]]

INTERFACE
  MODULE SUBROUTINE obj_ApplyPointNeumannBC(obj, scale, times)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field that receives the contributions
    REAL(DFP), INTENT(IN) :: scale
    !! scale of the point Neumann boundary conditions
    REAL(DFP), INTENT(IN), OPTIONAL :: times
    !! time of the values of the conditions
  END SUBROUTINE obj_ApplyPointNeumannBC
END INTERFACE

!----------------------------------------------------------------------------
!                                     ApplySurfaceNeumannBC@SurfaceNBCMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-11-06
! summary: Add the surface Neumann boundary conditions
!
! Adds the surface Neumann boundary conditions of the field to `obj`.
! The conditions are the ones stored in `obj`. The routine does
! nothing if the field has no Neumann boundary condition.
!
! For each Neumann boundary condition, the routine does these steps.
!
! 1. It sets `nbcField` to zero.
! 2. It applies this condition alone to `nbcField` as a Dirichlet
!    condition. This extends the boundary data to the whole domain.
! 3. It integrates the test functions times `nbcField` over the facets
!    of this condition.
! 4. It adds `scale` times this integral to `obj`.
!
! Each facet gets the data of its own condition alone. Hence an x and a y
! condition on the same boundary do not add twice. The contributions
! of several conditions add up.
!
! In a broken space, the integral of each facet goes to the DOFs of its
! cell. For order 0 this gives zero, because the facet has no DOF.
!
! @note
! Initiate `nbcField` with the same `fedof` and `geofedof` as
! `obj`. The routine overwrites its values.
! @endnote
!
! Changes:
!   - 2026-11-02: Integrates each Neumann boundary condition with its own
!     data. Before, it used the data of all conditions.
!   - 2026-12-11: Supports broken spaces
!
! Examples
!
! - [test 1](|classes|VectorField/examples/ApplySurfaceNeumannBC_test_1.F90)
!   with three conditions
! - [test 2](|classes|VectorField/examples/ApplySurfaceNeumannBC_test_2.F90)
!   with a broken space of order 2
!
! See also: [[obj_ApplyPointNeumannBC]]

INTERFACE
  MODULE SUBROUTINE obj_ApplySurfaceNeumannBC(obj, nbcField, scale, times)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field that receives the contributions
    CLASS(VectorField_), INTENT(INOUT) :: nbcField
    !! work field that holds the extension of the boundary data of one
    !! condition to the whole domain
    REAL(DFP), INTENT(IN) :: scale
    !! scale of the Neumann boundary conditions
    REAL(DFP), INTENT(IN), OPTIONAL :: times
    !! time of the values of the conditions
  END SUBROUTINE obj_ApplySurfaceNeumannBC
END INTERFACE

!----------------------------------------------------------------------------
!                                           ApplyBodySource@BodySourceMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-11-06
! summary: Add the body source given by a user function
!
! Adds the body source `bodySource` to the right hand side vector `obj`.
! The body source is a vector user function of space and time.
!
! The routine does these steps for each element and each component.
!
! 1. It evaluates `bodySource` at the quadrature points of the element.
! 2. It integrates the test functions times the body source over the
!    element.
! 3. It adds `scale` times this integral to the values of `obj`.
!
! The function gets four arguments: `x`, `y`, `z` and `times`. If `times`
! is absent, the fourth argument is zero. The function must return
! `spaceCompo` values.
!
! Changes:
!   - 2026-12-20: It skips inactive elements.
!   - 2026-11-12: The routine passes `times` to the body source as its
!     fourth argument. It uses all `spaceCompo` components. Before, it
!     used `nsd` components.
!
! Formula:
!   $$ u_{cI} = u_{cI} + s \int_{\Omega} N_I f_c(x, y, z, t) \, d\Omega $$
!   where `s` is `scale` and `f_c` is component `c` of `bodySource`.
!
! Examples
!
! - [test 1](|classes|VectorField/examples/ApplyBodySource_test_1.F90)
!   with a time dependent function and three components
! - [test 2](|classes|VectorField/examples/ApplyBodySource_test_2.F90)
!   with an inactive element
!
! See also: [[obj_ApplyBodySource2]]

INTERFACE
  MODULE SUBROUTINE obj_ApplyBodySource1(obj, bodySource, scale, times)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field (right hand side)
    CLASS(UserFunction_), INTENT(INOUT) :: bodySource
    !! body source, a vector user function with four arguments
    !! (x, y, z, time) and `obj%spaceCompo` return values
    REAL(DFP), INTENT(IN) :: scale
    !! scale of the body source, `obj = obj + scale * integral`
    REAL(DFP), INTENT(IN), OPTIONAL :: times
    !! time, passed to `bodySource` as its fourth argument; default 0
  END SUBROUTINE obj_ApplyBodySource1
END INTERFACE

!----------------------------------------------------------------------------
!                                           ApplyBodySource@BodySourceMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-11-06
! summary: Add the body source given by a vector field
!
! Adds the body source `bodySource` to the right hand side vector `obj`.
! This works as [[obj_ApplyBodySource1]], but the body source is a
! vector field.
!
! For each element, the routine reads the nodal vectors of `bodySource`.
! The body source in the element is then the interpolation of these
! vectors with the shape functions of `obj`.
!
! @note
! `bodySource` must use the same `fedof` as `obj`.
! @endnote
!
! Changes:
!   - 2026-12-20: It skips inactive elements.
!
! Examples
!
! - [test 1](|classes|VectorField/examples/ApplyBodySource_test_1.F90)
!   shows this method in its fourth check
!
! See also: [[obj_ApplyBodySource1]]

INTERFACE
  MODULE SUBROUTINE obj_ApplyBodySource2(obj, bodySource, scale)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field (right hand side), its shape functions are the
    !! test functions
    CLASS(VectorField_), INTENT(INOUT) :: bodySource
    !! body source as a vector field
    REAL(DFP), INTENT(IN) :: scale
    !! scale of the body source, `obj = obj + scale * integral`
  END SUBROUTINE obj_ApplyBodySource2
END INTERFACE

!----------------------------------------------------------------------------
!                                                  ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-15
! summary: Initiate a vector field from a toml table
!
! Initiates the vector field from the toml table `table`.
! The routine does these steps.
!
! 1. It reads `name`, `engine`, `fieldType` and `spaceCompo` from `table`.
! 2. It initiates `fedof` and `geofedof` from `table`. An object that is
!    already initiated stays unchanged.
! 3. It initiates the field, as [[obj_Initiate2]] does.
! 4. It reads the Dirichlet, Neumann and point Neumann boundary
!    conditions from `table`.
!
! The key `spaceCompo` must be in `table`. In debug mode, the routine
! raises an error if it is missing.
!
! @note
! The routine does not use `timefedof` and the key `timeCompo`.
! @endnote
!
! The other `ImportFromToml` methods call this method. They read the
! table from a file or from a table name.
!
! See also: [[obj_Initiate2]],
! [[AbstractNodeField_:obj_ReadOptsFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table, fedof, geofedof, &
                                        timefedof, dom)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table of the field
    CLASS(FEDOF_), TARGET, INTENT(INOUT) :: fedof, geofedof
    !! FEDOF of the field and of the geometry, initiated from `table`
    !! if they are not initiated
    CLASS(TimeFEDOF_), TARGET, OPTIONAL, INTENT(INOUT) :: timefedof
    !! not used
    CLASS(AbstractDomain_), OPTIONAL, TARGET, INTENT(IN) :: dom
    !! domain, needed when `fedof` or `geofedof` is not initiated
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                     SetFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-11-12
! summary: Set the values of the field from a toml table
!
! Sets the values of the field by the data in `table`.
! The routine reads these keys from `table`.
!
! 1. `isUserFunction` is a logical. The default is `.FALSE.`.
! 2. If `isUserFunction` is true, the table `function` defines a user
!    function. The routine sets the field by this function, as
!    `SetByFunction` does.
! 3. Otherwise `nodalValueType` is `"CONSTANT"` or `"SPACE"`. The
!    default is `"SPACE"`.
! 4. For `"CONSTANT"`, the key `value` is a number or a list of
!    `spaceCompo` numbers. A number is the value of every component of
!    every node. A list is the vector of every node. The default is 0.
!
! @note
! The type `"SPACE"` without a user function is not implemented yet.
! In debug mode, the routine raises an error. Otherwise it does nothing.
! @endnote
!
! Changes:
!   - 2026-12-20: `value` can be a vector.
!
! Examples
!
! - [test 1](|classes|VectorField/examples/SetFromToml_test_1.F90)
!   with a constant value, the default value and a Lua function
!
! See also: [[obj_SetByFunction]], [[obj_Set12]]

INTERFACE
  MODULE SUBROUTINE obj_SetFromToml(obj, table)
    CLASS(VectorField_), INTENT(INOUT) :: obj
    !! vector field
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table with the keys above
  END SUBROUTINE obj_SetFromToml
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE VectorField_Class

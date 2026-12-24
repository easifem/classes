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
! date: 2026-02-15
! summary: Abstract data type for boundary conditions
!
! This module defines `AbstractBC_`, the abstract parent of all boundary
! condition classes in the finite element method.
!
! An `AbstractBC_` object stores the boundary, the degree of freedom
! number, the type of the nodal values and the values. It can hold
! constant, space, time and space-time values. It can also hold a user
! function. The `Get` method returns the node numbers of the boundary and
! the values at these nodes.
!
! The module has the following subclasses.
!
! - [DirichletBC](../DirichletBC)
! - [NeumannBC](../NeumannBC)
! - [NitscheBC](../NitscheBC)
!
! The module also exports `TypeBCOpt`, which holds the default options,
! and `AbstractBCPointer_`, which holds a pointer to a boundary condition.

MODULE AbstractBC_Class
USE AbstractDomain_Class, ONLY: AbstractDomain_
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeFEVariableOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE MeshSelection_Class, ONLY: MeshSelection_
USE String_Class, ONLY: String
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

PRIVATE

PUBLIC :: AbstractBC_
PUBLIC :: AbstractBCPointer_
PUBLIC :: TypeBCOpt
PUBLIC :: AbstractBCDeallocate
PUBLIC :: AbstractBCInitiate
PUBLIC :: AbstractBCImportFromToml

!----------------------------------------------------------------------------
!                                                              AbstractBCOpt_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-11
! summary: Default options of AbstractBC
!
! This type holds the default values of the components of `AbstractBC_`.
! Use the parameter `TypeBCOpt` to read them.

TYPE :: BCOpt_
  CHARACTER(10) :: name = "AbstractBC"
  !! default name of the boundary condition
  INTEGER(I4B) :: idof = math%one_i
  !! default degree of freedom number, 1
  INTEGER(I4B) :: nodalValueType = TypeFEVariableOpt%constant
  !! default type of the nodal values, constant
  CHARACTER(8) :: nodalValueType_char = "CONSTANT"
  !! default type of the nodal values as a string
  LOGICAL(LGT) :: isUserFunction = math%no
  !! default is false, the boundary condition has no user function
  LOGICAL(LGT) :: isNormal = math%no
  !! default is false, the condition is not normal to the boundary
  LOGICAL(LGT) :: isTangent = math%no
  !! default is false, the condition is not tangent to the boundary
  LOGICAL(LGT) :: isUseExternal = math%no
  !! default is false, the condition uses the values stored in the object
END TYPE BCOpt_

!----------------------------------------------------------------------------
!                                                                  TypeBCOpt
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Default options of AbstractBC
!
! This parameter is an instance of `BCOpt_` with the default values.
! For example, `TypeBCOpt%idof` is the default degree of freedom number.

TYPE(BCOpt_), PARAMETER :: TypeBCOpt = BCOpt_()

!----------------------------------------------------------------------------
!                                                                AbstractBC_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-01
! summary: Abstract data type for boundary conditions
!
! This type stores one boundary condition.
!
! - `boundary` selects the part of the mesh where the condition applies.
! - `idof` is the degree of freedom number of the condition.
! - `nodalValueType` tells how the values depend on space and time.
! - `nodalValue` stores the values, or `func` gives them. The object owns
!   the user function `func` and frees it.
! - `elemToFace` and `elemToEdge` hold the cells and local faces or
!   edges of the boundary.
!
! All components are private. Use the type-bound procedures to read or
! change them. Subclasses such as `DirichletBC_` extend this type.
!
! See also: [[AbstractBC_:Initiate]], [[AbstractBC_:Get]]

TYPE, ABSTRACT :: AbstractBC_
  PRIVATE
  LOGICAL(LGT) :: isInit = .FALSE.
  !! True after `Initiate` or `Import` has set up the object
  LOGICAL(LGT) :: isNormal = TypeBCOpt%isNormal
  !! True if the boundary condition is normal to the boundary
  LOGICAL(LGT) :: isTangent = TypeBCOpt%isTangent
  !! True if the boundary condition is tangent to the boundary
  LOGICAL(LGT) :: isUseExternal = TypeBCOpt%isUseExternal
  !! If true, the caller supplies the nodal values.
  !! The object does not use its own `nodalValue`.
  LOGICAL(LGT) :: isUserFunction = TypeBCOpt%isUserFunction
  !! True if `func` points to a user function
  LOGICAL(LGT) :: isElemToFace = math%no
  !! True if `elemToFace` holds data
  LOGICAL(LGT) :: isElemToEdge = math%no
  !! True if `elemToEdge` holds data
  TYPE(String) :: name
  !! Name of the boundary condition
  INTEGER(I4B) :: idof = TypeBCOpt%idof
  !! Degree of freedom number
  INTEGER(I4B) :: nodalValueType = TypeBCOpt%nodalValueType
  !! Type of the nodal values: constant, space, time or space-time
  INTEGER(I4B) :: nrow = 0
  !! Number of rows in `nodalValue`.
  !! It is 1 for constant values.
  !! It is the number of nodes for space values.
  !! It is the number of time values for time values.
  !! It is the number of nodes for space-time values.
  INTEGER(I4B) :: ncol = 0
  !! Number of columns in `nodalValue`.
  !! It is 1 for constant, space and time values.
  !! It is the number of time values for space-time values.
  INTEGER(I4B) :: tElemToFace = 0
  !! Number of columns in `elemToFace`
  INTEGER(I4B) :: tElemToEdge = 0
  !! Number of columns in `elemToEdge`
  INTEGER(I4B), ALLOCATABLE :: elemToFace(:, :)
  !! Cells and local faces of the boundary, size 2 by `tElemToFace`.
  !! Each column holds `localCellNum` and `localFaceNum`.
  !! The columns follow the order of the boundary elements in the mesh.
  !! A cell with two boundary faces has two consecutive columns.
  !! A `localFaceNum` of zero means the condition is not applied on that
  !! face.
  INTEGER(I4B), ALLOCATABLE :: elemToEdge(:, :)
  !! Cells and local edges of the boundary, for 3D meshes.
  !! Each column holds `localCellNum` and `localEdgeNum`.
  !! The edges of the selected curves come first, then the edges of the
  !! boundary faces. Each edge appears once.
  !! A `localEdgeNum` of zero means the condition is not applied on that
  !! edge.
  REAL(DFP), ALLOCATABLE :: nodalValue(:, :)
  !! Nodal values, size `nrow` by `ncol`.
  !! The method uses them when `isUserFunction` and `isUseExternal`
  !! are both false.
  CLASS(UserFunction_), POINTER :: func => NULL()
  !! User function that gives the values.
  !! `obj` owns it: `Deallocate` frees it.
  TYPE(MeshSelection_) :: boundary
  !! Part of the mesh where the condition applies
  CLASS(AbstractDomain_), POINTER :: dom => NULL()
  !! Domain that holds the mesh

CONTAINS
  ! @ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Deallocate the memory used by the boundary condition
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Initiate the boundary condition with arguments

  ! @HDFMethods
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: IMPORT => obj_Import
  !! Import the boundary condition from an HDF5 file
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: Export => obj_Export
  !! Export the boundary condition to an HDF5 file

  ! @IOMethods
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the content of the boundary condition

  ! @TomlMethods
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  !! Initiate from a toml table.
  !! It is public, because child classes in other modules override it.
  !! Call the generic `ImportFromToml` instead.
  PROCEDURE, PRIVATE, NON_OVERRIDABLE, PASS(obj) :: ImportFromToml2 => &
    obj_ImportFromToml2
  !! Initiate from a toml file
  GENERIC, PUBLIC :: ImportFromToml => ImportFromToml1, &
    ImportFromToml2
  !! Initiate from a toml table or a toml file
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: ImportConstBCFromToml => &
    obj_ImportConstBCFromToml
  !! Import a constant boundary condition from a toml table
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: ImportZeroBCFromToml => &
    obj_ImportZeroBCFromToml
  !! Import a zero boundary condition from a toml table

  ! @SetMethods
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: Set => obj_Set
  !! Set the boundary condition value
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    SetElemToLocalBoundary => obj_SetElemToLocalBoundary
  !! Set the element to local boundary data
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    SetUserFunction => obj_SetUserFunction
  !! Set the pointer to the user function
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    SetConstantNodalValue => obj_SetConstantNodalValue
  !! Set the constant nodal value
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    SetNodalValueType => obj_SetNodalValueType
  !! Set the type of the nodal values

  ! @GetMethods
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: IsInitiated => &
    obj_IsInitiated
  !! Return true after the object got its data
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: IsElemToFaceInitiated => &
    obj_IsElemToFaceInitiated
  !! Return true if the element to face data exists
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: IsElemToEdgeInitiated => &
    obj_IsElemToEdgeInitiated
  !! Return true if the element to edge data exists
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetTotalElemToFace => &
    obj_GetTotalElemToFace
  !! Get the number of element to face entries
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetTotalElemToEdge => &
    obj_GetTotalElemToEdge
  !! Get the number of element to edge entries
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetElemToFace => &
    obj_GetElemToFace
  !! Get one entry of the element to face data
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetElemToEdge => &
    obj_GetElemToEdge
  !! Get one entry of the element to edge data
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetDomainPointer => &
    obj_GetDomainPointer
  !! Get a pointer to the domain
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetMeshID => &
    obj_GetMeshID
  !! Get the mesh ids of the boundary
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetMeshID_ => &
    obj_GetMeshID_
  !! Get the mesh ids of the boundary without allocation
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetTotalNodeNum => &
    obj_GetTotalNodeNum
  !! Get the total number of nodes of the boundary
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetDOFNo => obj_GetDOFNo
  !! Get the degree of freedom number
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetParam => obj_GetParam
  !! Get the parameters of the boundary condition
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: IsUseFunction => &
    obj_IsUseFunction
  !! Return true if the boundary condition uses a user function
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetConstantNodalValue => &
    obj_GetConstantNodalValue
  !! Get the constant nodal value

  ! @GetValueMethods
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: Get1 => obj_Get1
  !! Get the node numbers and nodal values
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: Get2 => obj_Get2
  !! Get the node numbers and nodal values in space and time
  GENERIC, PUBLIC :: Get => Get1, Get2
  !! Get the node numbers and nodal values

  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetNodeNumber => obj_GetNodeNumber
  !! Get the node numbers on the boundary

  ! @NBCMethods
  PROCEDURE, PUBLIC, PASS(obj) :: GetFacetData => obj_GetFacetData
  !! Get the connectivity and the shape data of one boundary face
END TYPE AbstractBC_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-15
! summary: A data type to contain the pointer to AbstractBC
!
! Fortran cannot make an array of pointers. Use an array of this type
! to hold pointers to several boundary conditions.

TYPE :: AbstractBCPointer_
  CLASS(AbstractBC_), POINTER :: ptr => NULL()
  !! Pointer to a boundary condition
END TYPE AbstractBCPointer_

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-26
! summary:  Initiate AbstractBC with arguments
!
! Initiates a boundary condition on the mesh selection `boundary`.
! It first deallocates the old data of `obj`.
! Then it stores a copy of `boundary` and a pointer to `dom`.
!
! Every optional argument takes the default of `TypeBCOpt` when absent.
! This routine does not set the nodal values.
! Use the `Set` methods for that.
!
! A normal or tangential condition acts on no single component. If
! `isNormal` or `isTangent` is true, the default of `idof` is 0.
!
! @note
! The debug build raises an error if `isNormal` or `isTangent` is true
! and the given `idof` is not 0.
! @endnote
!
! @note
! The debug build warns when `boundary` uses a mesh ID selection,
! `isUserFunction` and `isUseExternal` are false, and
! `nodalValueType` is not constant.
! @endnote
!
! Changes:
!   - 2026-12-21: `idof` is 0 by default for a normal or tangential
!     condition.
!
! Examples
!
! - [test 1](|classes|AbstractBC/examples/Initiate_test_1.F90)
! - [test 2](|classes|AbstractBC/examples/Initiate_test_2.F90)
!   normal and tangential conditions
!
! See also: [[AbstractBC_:Deallocate]]

INTERFACE AbstractBCInitiate
  MODULE SUBROUTINE obj_Initiate( &
    obj, boundary, dom, name, idof, nodalValueType, isNormal, isTangent, &
    isUseExternal, isUserFunction)
    CLASS(AbstractBC_), INTENT(INOUT) :: obj
    !! Abstract boundary condition
    TYPE(MeshSelection_), INTENT(IN) :: boundary
    !! Mesh selection where the condition acts
    CLASS(AbstractDomain_), TARGET, INTENT(IN) :: dom
    !! Domain, `obj` keeps a pointer to it
    CHARACTER(*), INTENT(IN), OPTIONAL:: name
    !! Name of the boundary condition
    !! default is "AbstractBC"
    INTEGER(I4B), INTENT(IN), OPTIONAL:: idof
    !! Degree of freedom number
    !! default is 1, or 0 if `isNormal` or `isTangent` is true
    INTEGER(I4B), INTENT(IN), OPTIONAL:: nodalValueType
    !! Type of the nodal value: constant, space, time or space-time
    !! default is constant
    LOGICAL(LGT), INTENT(IN), OPTIONAL:: isUserFunction
    !! Set true when a user function gives the values
    !! default is false
    LOGICAL(LGT), INTENT(IN), OPTIONAL:: isNormal
    !! Set true for a condition on the normal component
    !! default is false
    LOGICAL(LGT), INTENT(IN), OPTIONAL:: isTangent
    !! Set true for a condition on the tangential component
    !! default is false
    LOGICAL(LGT), INTENT(IN), OPTIONAL:: isUseExternal
    !! Set true when external data gives the values
    !! default is false
  END SUBROUTINE obj_Initiate
END INTERFACE AbstractBCInitiate

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-02-12
! summary: Deallocate data stored in AbstractBC.
!
! Resets `obj` to its uninitiated state.
! It frees the nodal values and the element data.
! It deallocates the boundary selection.
! It frees the user function, also one given to `SetUserFunction` or `Set`.
! It nullifies the pointer to the domain.
! It sets all flags to false, `idof` to 0 and `nodalValueType` to -1.
!
! Examples
!
! - [test 1](|classes|AbstractBC/examples/Deallocate_test_1.F90)
!
! See also: [[AbstractBC_:Initiate]]

INTERFACE AbstractBCDeallocate
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(AbstractBC_), INTENT(INOUT) :: obj
    !! Abstract boundary condition
  END SUBROUTINE obj_Deallocate
END INTERFACE AbstractBCDeallocate

!----------------------------------------------------------------------------
!                                                         Import@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-14
! summary:  Import AbstractBC from HDF5File
!
! Reads a boundary condition from the group `group` of an HDF5 file.
! It first deallocates the old data of `obj`.
! The group must hold `name`, `idof`, `nodalValueType`, `isUserFunction`,
! `isUseExternal` and `boundary`.
! It also needs `userFunction` when `isUserFunction` is true.
! Otherwise it needs `nodalValue`.
!
! It reads `isNormal` and `isTangent` if the file has them. Files written
! before 2026-12-21 do not have them. Then both are false.
!
! The file must be open with read permission.
! The debug build checks this and checks that each dataset exists.
!
! Changes:
!   - 2026-12-21: Read `isNormal` and `isTangent`. Set the number of rows
!     and columns of the nodal values, so that `Get` gives the imported
!     space and space-time values.
!
! Examples
!
! - [test 1](|classes|AbstractBC/examples/Export_test_1.F90)
!   exports an object and imports it back
! - [test 2](|classes|AbstractBC/examples/Export_test_2.F90)
!   space and space-time values, normal and tangential conditions
!
! See also: [[AbstractBC_:Export]]

INTERFACE
  MODULE SUBROUTINE obj_Import(obj, hdf5, group, dom)
    CLASS(AbstractBC_), INTENT(INOUT) :: obj
    !! Abstract boundary condition
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file to read from
    CHARACTER(*), INTENT(IN) :: group
    !! Group that holds the data
    CLASS(AbstractDomain_), TARGET, INTENT(IN) :: dom
    !! Domain, `obj` keeps a pointer to it
  END SUBROUTINE obj_Import
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Export@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-02-12
! summary: Export in hdf5 file
!
! Writes the boundary condition into the group `group` of an HDF5 file.
! It writes `name`, `idof`, `nodalValueType`, `isUserFunction`,
! `isUseExternal`, `isNormal`, `isTangent` and `boundary`.
! It writes `userFunction` when `obj` has a user function.
! When `isUserFunction` is false, it also writes `nodalValue`.
!
! The file must be open with write permission.
! The debug build checks this, and that `Initiate` ran on `obj`.
!
! Changes:
!   - 2026-12-21: Write `isNormal` and `isTangent`.
!
! Examples
!
! - [test 1](|classes|AbstractBC/examples/Export_test_1.F90)
! - [test 2](|classes|AbstractBC/examples/Export_test_2.F90)
!   space and space-time values, normal and tangential conditions
!
! See also: [[AbstractBC_:Import]]

INTERFACE
  MODULE SUBROUTINE obj_Export(obj, hdf5, group)
    CLASS(AbstractBC_), INTENT(IN) :: obj
    !! Abstract boundary condition
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file to write to
    CHARACTER(*), INTENT(IN) :: group
    !! Group that receives the data
  END SUBROUTINE obj_Export
END INTERFACE

!----------------------------------------------------------------------------
!                                                  ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary:  Initiate an instance from toml table
!
! Initiates `obj` from the toml table `table`.
! It first deallocates the old data of `obj`.
! A missing key takes the default of `TypeBCOpt`.
! A missing `idof` is 0 if `isNormal` or `isTangent` is true. The debug
! build raises an error if `idof` is then another number.
!
! The table must hold a `boundary` table.
! It must hold a `function` table when `isUserFunction` is true.
! Otherwise it must hold `value`, whose shape depends on `nodalValueType`.
! The debug build raises an error when one of them is missing.
!
! The example below lists all keys.
!
! ``` toml
! [bc]
! name = "DirichletBC"
! # Name of the boundary condition
! idof = 1
! # idof denotes the degree of freedom where
! # we apply the contraint,
! # For x component idof is 1
! # For y component idof is 2
! # For z component idof is 3
! # Use 0, or leave it out, when isNormal or isTangent is true
! nodalValueType = "Constant" # Time, SpaceTime, Space
! # Other option: Constant, Time, Space,  SpaceTime
! # nodalValuetype denotes the type of boundary condition
! # It can take following values
! # Constant: It means the boundary condition is constant in
! #           space and time.
! # Space:    It means the boundary condition is variable in
! #           space but constant in time.
! # Time:     It means the boundary condition is variable in
! #           in time but constant in Space
! # SpaceTime:It means the boundary condition is variable in
! #           both space and time.
! value = 20.0
! # Value of boundary condition
! # The shape of value depends upon the nodalValueType as explained below.
! # For nodalValueType="Constant", value should be a scalar real value
! # For nodalValueType="Space", value should be a vector of real values
! # value=[1.0, 2.0, 3.0, 4.0]
! # For nodalValueType="Time", value should  be a vector of real values
! # value=[1.0, 2.0, 3.0, 4.0]
! # For nodalValueType="SpaceTime", value should be two dimensional array of
! # real values
! # value=[[1.0, 2.0, 3.0, 4.0], [5.0, 6.0, 7.0, 8.0]]
! isUserFunction = false
! isNormal = false
! isTangent = false
! isUseExternal = false
! [bc.function]
! name = "boundaryFunction"
! # name of the function
! returnType = "Scalar"
! # returnType must be "Scalar"
! numReturns = 1
! # number of returns must be 1
! argType = "Space"
! # argumen type of function, It can take following values
! # "Constant", when the user function is constant
! # "Space", when the user function is space dependent only.
! # "Time", when the user function is time dependent only.
! # "SpaceTime", when the user function is space-time dependent.
! numArgs = 3
! # number of arguments
! # number of arguments should be 0, when argType is "Constant"
! # number of arguments should be 1, when argType is "Time"
! # number of arguments should be 3, when argType is "Space"
! # number of arguments should be 4, when argType is "SpaceTime"
! value = 1.0
! # if lua script and luaFunctionName are absent then this
! # variable must be given.
! # When this is given, then argType must be Constant, and
! # numArgs should be 0.
! luaScript = "./hello.lua"
! # name of the lua script which contains the functions
! luaFunctionName = "hello"
! # which function in the lua script to be used for boundary condition
! [bc.boundary]
! isSelectionByMeshID = false
! # set isSelectionByMeshID to true when mesh selection is by meshID
! # if this variable is set to true then we should provide following
! # table
! [bc.boundary.meshID]
! point = [1, 2, 3]
! # id of mesh of points
! # you can also give the filename
! line = [1, 2, 3, 4]
! # id of mesh of lines
! # you can also give the filename
! surface = [1, 2, 3]
! # id of mesh of surfaces
! # you can also give the filename "filename.txt"
! volume = [1, 2, 3]
! # id of mesh of volumes
! # you can also give the filename "filename.txt"
! isSelectionByElemNum = false
! # set isSelectionByElemNum to true when mesh selection is by
! # specifying element number
! # if this variable is set to true then we should provide following
! # table
! [bc.boundary.elemNum]
! point = [1, 2, 3]
! # element number for points
! line = [1, 2, 3]
! # element number of lines
! surface = [1, 2, 3]
! # element number of surfaces
! volume = [1, 2, 3]
! # element number of volume
! isSelectionByBox = false
! # set isSelectionByBox to true when mesh selection is by
! # specifying the bounding boxes
! # if this variable is set to true then we should provide following
! # table
! [bc.boundary.box]
! point = [
!  {xmin = 0.0,xmax = 1.0,ymin = 0.0,ymax = 1.0,zmin = 0.0,zmax = 1.0},
!  {xmin = 0.0,xmax = 1.0,ymin = 0.0,ymax = 1.0,zmin = 2.0,zmax = 3.0},
! ]
! # boxes for mesh of points
! line = [
!   {xmin = 0.0,xmax = 1.0,ymin = 0.0,ymax = 1.0,zmin = 0.0,zmax = 1.0},
!   {xmin = 0.0,xmax = 1.0,ymin = 0.0,ymax = 1.0,zmin = 2.0,zmax = 3.0 },
! ]
! # boxes for mesh of lines
! surface = [
!   {xmin = 0.0,xmax = 1.0,ymin = 0.0,ymax = 1.0,zmin = 0.0,zmax = 1.0},
!   {xmin = 0.0,xmax = 1.0,ymin = 0.0,ymax = 1.0,zmin = 2.0,zmax = 3.0 },
! ]
! # boxes for mesh of surfaces
! volume = [
!   {xmin = 0.0,xmax = 1.0,ymin = 0.0,ymax = 1.0,zmin = 0.0,zmax = 1.0},
!   {xmin = 0.0,xmax = 1.0,ymin = 0.0,ymax = 1.0,zmin = 2.0,zmax = 3.0 },
! ]
! # boxes for mesh of volumes
! isSelectionByNodeNum = false
! # set isSelectionByNodeNum to true when mesh selection is by
! # by specifying the node number.
! # if this variable is set to true then we should provide following
! # table
! [bc.boundary.nodeNum]
! point = [1, 2, 3]
! line = [1, 2, 3]
! surface = [1, 2, 3]
! volume = [1, 2, 3]
! ```
!
! Changes:
!   - 2026-12-21: The default of `idof` is 0 for a normal or tangential
!     condition.
!
! Examples
!
! - [test 1](|classes|AbstractBC/examples/ImportFromToml_test_1.F90)
! - [test 2](|classes|AbstractBC/examples/ImportFromToml_test_2.F90)
!   normal and tangential conditions
!
! See also: [[AbstractBC_:ImportConstBCFromToml]]

INTERFACE AbstractBCImportFromToml
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table, dom)
    CLASS(AbstractBC_), INTENT(INOUT) :: obj
    !! Abstract boundary condition
    TYPE(toml_table), INTENT(INOUT) :: table
    !! Toml table of one boundary condition
    CLASS(AbstractDomain_), TARGET, INTENT(IN) :: dom
    !! Domain, `obj` keeps a pointer to it
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE AbstractBCImportFromToml

!----------------------------------------------------------------------------
!                                                 ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary:  Initiate an instance from the toml file
!
! Initiates `obj` from the table `tomlName` of a toml file.
! Give the file as `afile` or as `filename`.
! The table has the same keys as in [[AbstractBC_:ImportFromToml1]].
! The debug build raises an error if the table is missing.
!
! Changes:
!   - 2026-12-21: `printToml` works.
!
! Examples
!
! - [test 1](|classes|AbstractBC/examples/ImportFromToml_test_1.F90)
! - [test 2](|classes|AbstractBC/examples/ImportFromToml_test_2.F90)
!   with `printToml`
!
! See also: [[AbstractBC_:ImportFromToml1]]

INTERFACE AbstractBCImportFromToml
  MODULE SUBROUTINE obj_ImportFromToml2(obj, dom, tomlName, afile, &
                                        filename, printToml)
    CLASS(AbstractBC_), INTENT(INOUT) :: obj
    !! Abstract boundary condition
    CLASS(AbstractDomain_), TARGET, INTENT(IN) :: dom
    !! Domain, `obj` keeps a pointer to it
    CHARACTER(*), INTENT(IN) :: tomlName
    !! Name of the toml table that holds the boundary condition
    TYPE(TxtFile_), INTENT(INOUT), OPTIONAL:: afile
    !! Toml file, an alternative to `filename`
    CHARACTER(*), INTENT(IN), OPTIONAL:: filename
    !! Name of the toml file, an alternative to `afile`
    LOGICAL(LGT), INTENT(IN), OPTIONAL:: printToml
    !! Set true to print the table `tomlName`, default is false
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE AbstractBCImportFromToml

!----------------------------------------------------------------------------
!                                            ImportConstBCFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-06
! summary: Import constant boundary condition from toml table
!
! Imports a boundary condition with one constant value.
! It first deallocates the old data of `obj`.
! It reads `name`, `idof`, `isNormal`, `isTangent`, `boundary` and `value`
! from `table`.
! It sets the nodal value type to constant.
! The table needs no `nodalValueType` and no user function.
!
! `ConstDirichletBC_` and `ConstNeumannBC_` use it.
! They need less data from the user than other conditions.
!
! @note
! The debug build raises an error if `table` has no `value`.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractBC/examples/ImportConstBCFromToml_test_1.F90)
!
! See also: [[AbstractBC_:ImportFromToml1]]

INTERFACE AbstractBCImportConstBCFromToml
  MODULE SUBROUTINE obj_ImportConstBCFromToml(obj, table, dom)
    CLASS(AbstractBC_), INTENT(INOUT) :: obj
    !! Abstract boundary condition
    TYPE(toml_table), INTENT(INOUT) :: table
    !! Toml table of one boundary condition
    CLASS(AbstractDomain_), TARGET, INTENT(IN) :: dom
    !! Domain, `obj` keeps a pointer to it
  END SUBROUTINE obj_ImportConstBCFromToml
END INTERFACE AbstractBCImportConstBCFromToml

!----------------------------------------------------------------------------
!                                           ImportZeroBCFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-03
! summary: Import a zero boundary condition from a toml table
!
! Imports a boundary condition whose value is zero.
! It reads `name`, `idof`, `isNormal`, `isTangent` and `boundary` from
! `table`. It sets the nodal value type to constant and the value to
! zero. The table has no `value` key.
!
! `ZeroDirichletBC_` uses it to import its data.
!
! @note
! The debug build raises an error if `table` has the key `value`.
! @endnote
!
! Examples
!
! - [test 1](|classes|DirichletBC/examples/ZeroDirichletBCImportFromToml_test_1.F90)
!
! See also: [[AbstractBC_:ImportConstBCFromToml]]

INTERFACE
  MODULE SUBROUTINE obj_ImportZeroBCFromToml(obj, table, dom)
    CLASS(AbstractBC_), INTENT(INOUT) :: obj
    !! boundary condition, the method deallocates its old data
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table of one boundary condition
    CLASS(AbstractDomain_), TARGET, INTENT(IN) :: dom
    !! domain, `obj` keeps a pointer to it
  END SUBROUTINE obj_ImportZeroBCFromToml
END INTERFACE

!----------------------------------------------------------------------------
!                                                        Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-02-12
! summary: Display the content of AbstractBC
!
! Prints `msg` and then the content of `obj`.
! If `Initiate` has not run on `obj`, it prints `isInit` and nothing else.
! Otherwise it prints `name`, `idof`, `nodalValueType`, `isUserFunction`,
! `isUseExternal`, `isNormal`, `isTangent` and the boundary selection.
! It then prints the user function, or the nodal values if `obj` holds them.
!
! Examples
!
! - [test 1](|classes|AbstractBC/examples/Display_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitNo)
    CLASS(AbstractBC_), INTENT(IN) :: obj
    !! Abstract boundary condition
    CHARACTER(*), INTENT(IN) :: msg
    !! Message printed before the content
    INTEGER(I4B), INTENT(IN), OPTIONAL:: unitNo
    !! Unit number of the output
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                     IsInitiated@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-26
! summary: Returns isInit
!
! Returns true after `Initiate` or an import method has set up `obj`.
! `Initiate` and the import methods make it true.
! `Deallocate` makes it false.
!
! Returns:
!   ans : LOGICAL(LGT) - the value of `obj%isInit`
!
! Examples
!
! - [test 1](|classes|AbstractBC/examples/Initiate_test_1.F90)
!
! See also: [[AbstractBC_:Initiate]], [[AbstractBC_:Deallocate]]

INTERFACE
  MODULE FUNCTION obj_IsInitiated(obj) RESULT(ans)
    CLASS(AbstractBC_), INTENT(IN) :: obj
    !! Abstract boundary condition
    LOGICAL(LGT) :: ans
    !! True if `Initiate` or an import method has run on `obj`
  END FUNCTION obj_IsInitiated
END INTERFACE

!----------------------------------------------------------------------------
!                                            IsElemToEdgeInitiated@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-26
! summary: Returns true if the element to edge data exists
!
! Returns true if `obj` holds the element to edge data.
! `SetElemToLocalBoundary` sets it.
! `Deallocate` clears it.
!
! Examples
!
! - [test 1](|classes|AbstractBC/examples/SetElemToLocalBoundary_test_1.F90)
! - [test 2](|classes|AbstractBC/examples/Deallocate_test_1.F90)
!   after `Deallocate`
!
! See also: [[AbstractBC_:IsElemToFaceInitiated]]

INTERFACE
  MODULE FUNCTION obj_IsElemToEdgeInitiated(obj) RESULT(ans)
    CLASS(AbstractBC_), INTENT(IN) :: obj
    !! Abstract boundary condition
    LOGICAL(LGT) :: ans
    !! True if `obj` holds the element to edge data
  END FUNCTION obj_IsElemToEdgeInitiated
END INTERFACE

!----------------------------------------------------------------------------
!                                            IsElemToFaceInitiated@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-26
! summary: Returns true if the element to face data exists
!
! Returns true if `obj` holds the element to face data.
! `SetElemToLocalBoundary` sets it.
! `Deallocate` clears it.
!
! Examples
!
! - [test 1](|classes|AbstractBC/examples/SetElemToLocalBoundary_test_1.F90)
! - [test 2](|classes|AbstractBC/examples/Deallocate_test_1.F90)
!   after `Deallocate`
!
! See also: [[AbstractBC_:IsElemToEdgeInitiated]]

INTERFACE
  MODULE FUNCTION obj_IsElemToFaceInitiated(obj) RESULT(ans)
    CLASS(AbstractBC_), INTENT(IN) :: obj
    !! Abstract boundary condition
    LOGICAL(LGT) :: ans
    !! True if `obj` holds the element to face data
  END FUNCTION obj_IsElemToFaceInitiated
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetTotalElemToEdge@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-26
! summary: Returns the number of element to edge entries
!
! Returns the number of entries in the element to edge data.
! Each entry is a pair of a local cell number and a local edge number.
! The number is 0 until you call `SetElemToLocalBoundary`.
! It stays 0 for a two dimensional mesh.
!
! Examples
!
! - [test 1](|classes|AbstractBC/examples/SetElemToLocalBoundary_test_1.F90)
! - [test 2](|classes|AbstractBC/examples/Deallocate_test_1.F90)
!   after `Deallocate`
!
! See also: [[AbstractBC_:GetElemToEdge]]

INTERFACE
  MODULE FUNCTION obj_GetTotalElemToEdge(obj) RESULT(ans)
    CLASS(AbstractBC_), INTENT(IN) :: obj
    !! Abstract boundary condition
    INTEGER(I4B) :: ans
    !! Number of entries, the value of `obj%tElemToEdge`
  END FUNCTION obj_GetTotalElemToEdge
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetTotalElemToFace@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-26
! summary: Returns the number of element to face entries
!
! Returns the number of entries in the element to face data.
! Each entry is a pair of a local cell number and a local face number.
! The number is 0 until you call `SetElemToLocalBoundary`.
!
! Examples
!
! - [test 1](|classes|AbstractBC/examples/SetElemToLocalBoundary_test_1.F90)
! - [test 2](|classes|AbstractBC/examples/Deallocate_test_1.F90)
!   after `Deallocate`
!
! See also: [[AbstractBC_:GetElemToFace]]

INTERFACE
  MODULE FUNCTION obj_GetTotalElemToFace(obj) RESULT(ans)
    CLASS(AbstractBC_), INTENT(IN) :: obj
    !! Abstract boundary condition
    INTEGER(I4B) :: ans
    !! Number of entries, the value of `obj%tElemToFace`
  END FUNCTION obj_GetTotalElemToFace
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetElemToFace@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-09-08
! summary:  Get one entry of the element to face data
!
! Returns the local cell number and the local face number of the
! entry `indx` of the element to face data.
! The boundary condition acts on that face of that cell.
!
! @note
! `indx` must not be larger than `GetTotalElemToFace()`.
! The check runs in debug builds.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractBC/examples/SetElemToLocalBoundary_test_1.F90)
!
! See also: [[AbstractBC_:GetTotalElemToFace]],
! [[AbstractBC_:SetElemToLocalBoundary]]

INTERFACE
  MODULE SUBROUTINE obj_GetElemToFace( &
    obj, indx, localCellNumber, localFaceNumber)
    CLASS(AbstractBC_), INTENT(IN) :: obj
    !! Abstract boundary condition
    INTEGER(I4B), INTENT(IN) :: indx
    !! Index of the entry, from 1 to `GetTotalElemToFace()`
    INTEGER(I4B), INTENT(OUT) :: localCellNumber
    !! local cell number
    INTEGER(I4B), INTENT(OUT) :: localFaceNumber
    !! local face number
  END SUBROUTINE obj_GetElemToFace
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetElemToEdge@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-09-08
! summary:  Get one entry of the element to edge data
!
! Returns the local cell number and the local edge number of the
! entry `indx` of the element to edge data.
! The boundary condition acts on that edge of that cell.
!
! @note
! `indx` must not be larger than `GetTotalElemToEdge()`.
! The check runs in debug builds.
! @endnote
!
! See also: [[AbstractBC_:GetTotalElemToEdge]],
! [[AbstractBC_:SetElemToLocalBoundary]]

INTERFACE
  MODULE SUBROUTINE obj_GetElemToEdge( &
    obj, indx, localCellNumber, localEdgeNumber)
    CLASS(AbstractBC_), INTENT(IN) :: obj
    !! Abstract boundary condition
    INTEGER(I4B), INTENT(IN) :: indx
    !! Index of the entry, from 1 to `GetTotalElemToEdge()`
    INTEGER(I4B), INTENT(OUT) :: localCellNumber
    !! local cell number
    INTEGER(I4B), INTENT(OUT) :: localEdgeNumber
    !! local edge number
  END SUBROUTINE obj_GetElemToEdge
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetDomainPointer@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Get a pointer to the domain of the boundary condition
!
! Returns the pointer that `Initiate` or an import stored in `obj`.
! It is null if `obj` is not initiated.
!
! @note
! The caller owns the domain. Do not deallocate the domain through this
! pointer.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractBC/examples/SetElemToLocalBoundary_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetDomainPointer(obj) RESULT(ans)
    CLASS(AbstractBC_), INTENT(IN) :: obj
    !! Abstract boundary condition
    CLASS(AbstractDomain_), POINTER :: ans
    !! Pointer to the domain
  END FUNCTION obj_GetDomainPointer
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetMeshID@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-16
! summary: Returns the mesh ids of the boundary
!
! Returns the mesh ids of the given dimension from the boundary
! selection of `obj`.
! The result is empty if the selection has no mesh id of that dimension.
!
! Examples
!
! - [test 1](|classes|AbstractBC/examples/GetMeshID_test_1.F90)
!
! See also: [[AbstractBC_:GetMeshID_]]

INTERFACE
  MODULE FUNCTION obj_GetMeshID(obj, dim) RESULT(ans)
    CLASS(AbstractBC_), INTENT(IN) :: obj
    !! Abstract boundary condition
    INTEGER(I4B), INTENT(IN) :: dim
    !! Dimension of the mesh
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! Mesh ids of the given dimension
  END FUNCTION obj_GetMeshID
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetMeshID_@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-16
! summary: Returns the mesh ids of the boundary without allocation
!
! Writes the mesh ids of the given dimension into `ans`.
! It does not allocate memory.
! The caller must make `ans` large enough.
!
! Examples
!
! - [test 1](|classes|AbstractBC/examples/GetMeshID_test_1.F90)
!
! See also: [[AbstractBC_:GetMeshID]]

INTERFACE
  MODULE SUBROUTINE obj_GetMeshID_(obj, dim, ans, tsize)
    CLASS(AbstractBC_), INTENT(IN) :: obj
    !! Abstract boundary condition
    INTEGER(I4B), INTENT(IN) :: dim
    !! Dimension of the mesh
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! Mesh ids of the given dimension.
    !! The method writes the first `tsize` entries.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of entries written in `ans`
  END SUBROUTINE obj_GetMeshID_
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-27
! summary: Get the node numbers and nodal values of the boundary condition
!
! Returns the node numbers of the boundary and the values of the boundary
! condition at these nodes.
!
! The node numbers are the vertex, edge and face DOF numbers of `fedof`
! on the boundary. The caller provides `nodeNum` and `nodalValue` large
! enough to hold them. Use `obj%GetTotalNodeNum` to get the size.
!
! If `obj` uses a user function, the method evaluates the function.
! It reads `times` when the function depends on time. Then `ncol` is 1.
!
! Otherwise, the method reads the values stored in `obj`. These can be
! constant, space, time or space-time values.
!
! In a broken space the mesh vertices, edges and faces own no DOF. The
! method then uses the DOFs of the boundary cells that are on the boundary
! faces. A vertex or an edge shared by two boundary faces appears once for
! each face. A cell of order zero has no DOF on its faces. The boundary
! selection must use the mesh id of its faces.
!
! In a 3D mesh the DOFs inside the edges of the boundary faces are also
! returned. The values come from a projection in three steps: the
! vertex values, then the edge DOFs from the function minus its vertex
! part, then the face DOFs from the function minus its vertex and edge
! parts. An edge shared by two faces thus gets one set of values.
!
! In a continuous space a node shared by two selected mesh ids appears
! once for each mesh id, see `MeshSelection_%GetNodeNum`. Its value is
! the same each time.
!
! @note
! Call `Initiate` on `obj` and give it a domain first. In debug builds,
! the method raises an error otherwise.
! @endnote
!
! Changes:
!   - 2026-12-11: Support broken spaces.
!   - 2026-12-17: Return the edge DOFs and values of 3D boundary faces.
!   - 2026-12-21: Support broken spaces on 3D meshes.
!
! Examples
!
! - [test 1](|classes|DirichletBC/examples/Get_test_1.F90)
! - [test 3](|classes|DirichletBC/examples/Get_test_3.F90)
!   tetrahedron mesh, orders 1 to 3
! - [test 7](|classes|DirichletBC/examples/Get_test_7.F90)
!   broken spaces on hexahedron and tetrahedron meshes
!
! See also: [[AbstractBC_:GetTotalNodeNum]]

INTERFACE
  MODULE SUBROUTINE obj_Get1(obj, fedof, geofedof, nodeNum, nodalValue, &
                             nrow, ncol, times)
    CLASS(AbstractBC_), INTENT(INOUT) :: obj
    !! Abstract boundary condition
    CLASS(FEDOF_), INTENT(INOUT) :: fedof, geofedof
    !! Degrees of freedom of the variable (`fedof`) and of the
    !! geometry (`geofedof`)
    INTEGER(I4B), INTENT(INOUT) :: nodeNum(:)
    !! Node numbers of the boundary.
    !! The size is at least `obj%GetTotalNodeNum`.
    !! The method writes the first `nrow` entries.
    REAL(DFP), INTENT(INOUT) :: nodalValue(:, :)
    !! Boundary values at the nodes.
    !! The method writes `nrow` rows and `ncol` columns.
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! Number of rows and columns written in `nodalValue`.
    !! `nrow` is the number of node numbers written in `nodeNum`.
    REAL(DFP), INTENT(IN), OPTIONAL :: times
    !! Time value.
    !! The method reads it when `obj` uses a user function.
    !! The default is 0.
  END SUBROUTINE obj_Get1
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-27
! summary: Get the node numbers and nodal values in space and time
!
! Returns the node numbers of the boundary.
! Also returns the values of the boundary condition at these nodes.
! The values cover the time DOFs of `timefedof`.
!
! The node numbers are the vertex, edge and face DOF numbers of `fedof`
! on the boundary. The caller provides `nodeNum` and `nodalValue` large
! enough to hold them. Use `obj%GetTotalNodeNum` to get the size.
!
! If `obj` uses a user function, the method evaluates the function at
! each time in `times`. It also computes the values for the time DOFs.
! Then `ncol` is the total number of DOFs of `timefedof`.
!
! Otherwise, the method reads the values stored in `obj`.
!
! The values of the DOFs inside the edges of a 3D mesh are not implemented
! yet. Debug builds raise an error if an edge of the boundary has such
! DOFs, that is, if the order is two or more.
!
! In a broken space the mesh vertices, edges and faces own no DOF. The
! method then uses the DOFs of the boundary cells that are on the boundary
! faces. A vertex or an edge shared by two boundary faces appears once for
! each face. A cell of order zero has no DOF on its faces. The boundary
! selection must use the mesh id of its faces.
!
! @note
! Call `Initiate` on `obj` and give it a domain first. In debug builds,
! the method raises an error otherwise.
! @endnote
!
! Changes:
!   - 2026-12-11: Support broken spaces.
!   - 2026-12-21: Support order one on 3D meshes.
!
! Examples
!
! - [test 2](|classes|DirichletBC/examples/Get_test_2.F90)
! - [test 7](|classes|DirichletBC/examples/Get_test_7.F90)
!   order one on 3D meshes
!
! See also: [[AbstractBC_:GetTotalNodeNum]]

INTERFACE
  MODULE SUBROUTINE obj_Get2(obj, fedof, geofedof, timefedof, nodeNum, &
                             nodalValue, nrow, ncol, times)
    CLASS(AbstractBC_), INTENT(INOUT) :: obj
    !! Abstract boundary condition
    CLASS(FEDOF_), INTENT(INOUT) :: fedof, geofedof
    !! Degrees of freedom of the variable (`fedof`) and of the
    !! geometry (`geofedof`)
    CLASS(TimeFEDOF_), INTENT(INOUT) :: timefedof
    !! Degrees of freedom in time
    INTEGER(I4B), INTENT(INOUT) :: nodeNum(:)
    !! Node numbers of the boundary.
    !! The size is at least `obj%GetTotalNodeNum`.
    !! The method writes the first `nrow` entries.
    REAL(DFP), INTENT(INOUT) :: nodalValue(:, :)
    !! Boundary values at the nodes.
    !! The method writes `nrow` rows and `ncol` columns.
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! Number of rows and columns written in `nodalValue`.
    !! `nrow` is the number of node numbers written in `nodeNum`.
    REAL(DFP), INTENT(IN) :: times(:)
    !! Time values.
    !! The method reads them when `obj` uses a user function.
    !! The length should be 2.
  END SUBROUTINE obj_Get2
END INTERFACE

!----------------------------------------------------------------------------
!                                                              Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-27
! summary: Get total node number for Hierarchical element
!
! Returns the total number of DOFs on the boundary.
! The count includes the DOFs on vertices, faces and edges.
! Use it to size the `nodeNum` array of `GetNodeNumber`.
!
! The method first builds the element to face and element to edge data.
!
! In a broken space of order `p` each boundary face has
!
! - `p + 1` DOFs if it is a line (2D mesh),
! - `(p + 1)(p + 2)/2` DOFs if it is a triangle,
! - `(p + 1)**2` DOFs if it is a quadrangle.
!
! A face of a cell of order zero has no DOF.
! A vertex or an edge shared by two boundary faces counts once for each
! face.
!
! Changes:
!   - 2026-12-11: Support broken spaces.
!   - 2026-12-21: Support broken spaces on 3D meshes.
!
! Examples
!
! - [test 1](|classes|AbstractBC/examples/GetNodeNumber_test_1.F90)
! - [test 2](|classes|DirichletBC/examples/Get_test_1.F90)
! - [test 3](|classes|DirichletBC/examples/Get_test_7.F90)
!   broken spaces on hexahedron and tetrahedron meshes
!
! See also: [[AbstractBC_:GetNodeNumber]]

INTERFACE
  MODULE FUNCTION obj_GetTotalNodeNum(obj, fedof) RESULT(ans)
    CLASS(AbstractBC_), INTENT(INOUT) :: obj
    !! Abstract boundary condition
    CLASS(FEDOF_), INTENT(IN) :: fedof
    !! Finite element DOF object
    INTEGER(I4B) :: ans
    !! Total number of DOFs on the boundary
  END FUNCTION obj_GetTotalNodeNum
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetDOFNo@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-02-12
! summary: Get degree of freedom number
!
! Returns the degree of freedom number on which `obj` acts.
! For a vector field, 1 is the x component, 2 is y and 3 is z.
!
! Examples
!
! - [test 1](|classes|AbstractBC/examples/Initiate_test_1.F90)
!
! See also: [[AbstractBC_:GetParam]]

INTERFACE
  MODULE PURE FUNCTION obj_GetDOFNo(obj) RESULT(ans)
    CLASS(AbstractBC_), INTENT(IN) :: obj
    !! Abstract boundary condition
    INTEGER(I4B) :: ans
    !! Degree of freedom number, the value of `obj%idof`
  END FUNCTION obj_GetDOFNo
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetParam@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-26
! summary:  Get parameters of an abstract boundary condition
!
! Returns the parameters of `obj` that the caller asks for.
! The method sets the optional arguments that are present and no others.
! The four `isSelectionBy...` flags come from the boundary selection
! stored in `obj`.
!
! Examples
!
! - [test 1](|classes|AbstractBC/examples/Initiate_test_1.F90)
! - [test 2](|classes|AbstractBC/examples/SetUserFunction_test_1.F90)
!   with `isUserFunction` and `useFunction`
!
! See also: [[AbstractBC_:Initiate]], [[AbstractBC_:GetDOFNo]]

INTERFACE
  MODULE PURE SUBROUTINE obj_GetParam( &
    obj, isInitiated, isSelectionByBox, isSelectionByMeshID, &
    isSelectionByElemNum, isSelectionByNodeNum, idof, isTangent, isNormal, &
    useFunction, nodalValueType, isUseExternal, isUserFunction, &
    isElemToFace, isElemToEdge)
    CLASS(AbstractBC_), INTENT(IN) :: obj
    !! Abstract boundary condition
    LOGICAL(LGT), INTENT(OUT), OPTIONAL:: isInitiated
    !! True if `Initiate` or an import method has run on `obj`
    LOGICAL(LGT), INTENT(OUT), OPTIONAL:: isSelectionByBox
    !! True if the boundary selection uses a box
    LOGICAL(LGT), INTENT(OUT), OPTIONAL:: isSelectionByMeshID
    !! True if the boundary selection uses mesh ids
    LOGICAL(LGT), INTENT(OUT), OPTIONAL:: isSelectionByElemNum
    !! True if the boundary selection uses element numbers
    LOGICAL(LGT), INTENT(OUT), OPTIONAL:: isSelectionByNodeNum
    !! True if the boundary selection uses node numbers
    LOGICAL(LGT), INTENT(OUT), OPTIONAL:: isTangent
    !! True if the condition acts on the tangential component
    LOGICAL(LGT), INTENT(OUT), OPTIONAL:: isNormal
    !! True if the condition acts on the normal component
    LOGICAL(LGT), INTENT(OUT), OPTIONAL:: useFunction
    !! Old name of `isUserFunction`, it has the same value.
    !! Use `isUserFunction` in new code.
    INTEGER(I4B), INTENT(OUT), OPTIONAL:: idof
    !! Degree of freedom number on which the condition acts
    INTEGER(I4B), INTENT(OUT), OPTIONAL:: nodalValueType
    !! Type of the nodal value, such as constant or space
    LOGICAL(LGT), INTENT(OUT), OPTIONAL:: isUseExternal
    !! True if the values come from an external source
    LOGICAL(LGT), INTENT(OUT), OPTIONAL:: isUserFunction
    !! True if the values come from a user function
    LOGICAL(LGT), INTENT(OUT), OPTIONAL:: isElemToFace
    !! True if `obj` holds the element to face data
    LOGICAL(LGT), INTENT(OUT), OPTIONAL:: isElemToEdge
    !! True if `obj` holds the element to edge data
  END SUBROUTINE obj_GetParam
END INTERFACE

!----------------------------------------------------------------------------
!                                                   IsUseFunction@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-26
! summary:  Returns true if the boundary condition uses a user function
!
! Returns `.TRUE.` if the values of `obj` come from a user function.
!
! Examples
!
! - [test 1](|classes|AbstractBC/examples/SetUserFunction_test_1.F90)
!
! See also: [[AbstractBC_:SetUserFunction]]

INTERFACE
  MODULE PURE FUNCTION obj_IsUseFunction(obj) RESULT(ans)
    CLASS(AbstractBC_), INTENT(IN) :: obj
    !! Abstract boundary condition
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if `obj` uses a user function
  END FUNCTION obj_IsUseFunction
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-26
! summary:  Set fields of abstract boundary condition
!
! Sets the values of the boundary condition.
! Pass one optional argument, the one that matches the kind of `obj`.
!
! - If `obj` has neither a user function nor an external source, pass
!   one of `constantNodalValue`, `spaceNodalValue`, `timeNodalValue` or
!   `spaceTimeNodalValue`. The method stores the values in `obj`.
! - If `obj` uses a user function, pass `userFunction`. `obj` then owns
!   the function, see [[AbstractBC_:SetUserFunction]].
!
! If several value arguments are present, the method uses the first one
! in the order listed above.
! If no argument matches the kind of `obj`, the method sets nothing. A
! debug build raises an error.
!
! @note
! Call `Initiate` on `obj` first. A debug build checks that the argument
! matches the nodal value type of `obj`.
! @endnote
!
! Changes:
!   - 2026-12-21: Free the old user function when a new one is given.
!
! Examples
!
! - [test 1](|classes|AbstractBC/examples/Set_test_1.F90)
! - [test 2](|classes|AbstractBC/examples/SetUserFunction_test_1.F90)
!   `userFunction`
!
! See also: [[AbstractBC_:SetUserFunction]],
! [[AbstractBC_:SetConstantNodalValue]]

INTERFACE
  MODULE SUBROUTINE obj_Set( &
    obj, constantNodalValue, spaceNodalValue, &
    timeNodalValue, spaceTimeNodalValue, userFunction)
    CLASS(AbstractBC_), INTENT(INOUT) :: obj
    !! Abstract boundary condition
    REAL(DFP), INTENT(IN), OPTIONAL:: constantNodalValue
    !! Constant nodal value
    REAL(DFP), INTENT(IN), OPTIONAL:: spaceNodalValue(:)
    !! Nodal values that depend on space.
    !! Its size is the number of boundary nodes.
    REAL(DFP), INTENT(IN), OPTIONAL:: timeNodalValue(:)
    !! Nodal values that depend on time.
    !! Its size is the number of time nodes.
    REAL(DFP), INTENT(IN), OPTIONAL:: spaceTimeNodalValue(:, :)
    !! Nodal values that depend on space and time.
    !! The number of rows is the number of boundary nodes.
    !! The number of columns is the number of time nodes.
    TYPE(UserFunction_), TARGET, INTENT(IN), OPTIONAL:: userFunction
    !! The user function. It must be allocated, `obj` frees it.
  END SUBROUTINE obj_Set
END INTERFACE

!----------------------------------------------------------------------------
!                                                 SetUserFunction@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-26
! summary:  Set UserFunction in abstract boundary condition
!
! Makes the boundary condition take its values from a user function.
!
! The method points `obj` to `val`. It does not copy `val`.
! It also switches on the user function and switches off the external
! source.
!
! `obj` owns the function from now on. `obj` frees it in `Deallocate`, in
! the next `Initiate` or import, and when another function is set. So:
!
! - allocate `val` through a pointer. `val` cannot be a variable that is
!   not allocated,
! - do not free `val` yourself,
! - do not give the same function to two boundary conditions.
!
! ``` fortran
! TYPE(UserFunction_), POINTER :: func
! ALLOCATE (func)
! CALL func%Initiate(...)
! CALL bc%SetUserFunction(func)
! func => NULL()
! ```
!
! Changes:
!   - 2026-12-21: Free the old user function when a new one is set.
!
! Examples
!
! - [test 1](|classes|AbstractBC/examples/SetUserFunction_test_1.F90)
!
! See also: [[AbstractBC_:Set]], [[AbstractBC_:IsUseFunction]]

INTERFACE
  MODULE SUBROUTINE obj_SetUserFunction(obj, val)
    CLASS(AbstractBC_), INTENT(INOUT) :: obj
    !! Abstract boundary condition
    TYPE(UserFunction_), TARGET, INTENT(IN) :: val
    !! The user function. It must be allocated, `obj` frees it.
  END SUBROUTINE obj_SetUserFunction
END INTERFACE

!----------------------------------------------------------------------------
!                                           SetConstantNodalValue@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-26
! summary:  Set constant nodal value in abstract boundary condition
!
! Sets a constant value for the boundary condition.
!
! The method does the following:
!
! 1. Stores `val` as a single value in `obj%nodalValue`.
! 2. Sets the nodal value type to constant.
! 3. Switches off the user function and the external source.
!
! Changes:
!   - 2026-12-21: Set the number of rows and columns of the stored value
!     to one, as `Set` does.
!
! Examples
!
! - [test 1](|classes|AbstractBC/examples/SetConstantNodalValue_test_1.F90)
!
! See also: [[AbstractBC_:Set]], [[AbstractBC_:GetConstantNodalValue]]

INTERFACE
  MODULE SUBROUTINE obj_SetConstantNodalValue(obj, val)
    CLASS(AbstractBC_), INTENT(INOUT) :: obj
    !! Abstract boundary condition
    REAL(DFP), INTENT(IN) :: val
    !! The constant value
  END SUBROUTINE obj_SetConstantNodalValue
END INTERFACE

!----------------------------------------------------------------------------
!                                                SetNodalValueType@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-26
! summary:  Set nodalValueType in abstract boundary condition
!
! Sets the type of the nodal value of `obj`.
! The type tells whether the value is constant, or depends on space, time
! or both.
!
! The method changes the type and nothing else.
! It does not change the stored values.
!
! Examples
!
! - [test 1](|classes|AbstractBC/examples/SetConstantNodalValue_test_1.F90)
!   shows `SetNodalValueType` in its third test
!
! See also: [[AbstractBC_:SetConstantNodalValue]]

INTERFACE
  MODULE SUBROUTINE obj_SetNodalValueType(obj, val)
    CLASS(AbstractBC_), INTENT(INOUT) :: obj
    !! Abstract boundary condition
    INTEGER(I4B), INTENT(IN) :: val
    !! Nodal value type, for example `fevaropt%constant`
  END SUBROUTINE obj_SetNodalValueType
END INTERFACE

!----------------------------------------------------------------------------
!                                           SetElemToLocalBoundary@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-19
! summary: Set the element to local boundary data
!
! Finds the cell and the local face or edge of each boundary element.
! It stores the result in `obj`.
!
! The method sets these components of `obj`:
!
! - `elemToFace` and `tElemToFace`: for each boundary face, the local
!   cell number and the local face number in that cell.
! - `elemToEdge` and `tElemToEdge`: for each boundary edge, the local
!   cell number and the local edge number in that cell.
!
! Each column of `elemToFace` and `elemToEdge` holds the cell number in
! row 1 and the face or edge number in row 2.
!
! The method also sets `isElemToFace` and `isElemToEdge` to `.TRUE.`.
! If a flag is already `.TRUE.`, the method skips that part.
!
! The boundary elements come from the mesh ids, the element numbers and the
! boxes of the boundary. An element in more than one of these is used once.
! A selection by node number has no elements.
! The face data stays empty if the boundary selects no face.
! It also stays empty if the domain has fewer than two space dimensions.
! The edge data stays empty unless the domain is three dimensional.
!
! In a 3D domain the edge data holds the edges of the selected curves,
! then each edge of the boundary faces. Each edge appears once. The mesh
! must be linear and conforming: each boundary element must be a face of
! a cell. Debug builds check this.
!
! Changes:
!   - 2026-12-17: Add the edges of the boundary faces in 3D.
!   - 2026-12-24: Use the elements selected by element number and by box,
!     not only by mesh id.
!
! Hierarchical elements need this data to apply a boundary condition on
! their faces and edges.
!
! Examples
!
! - [test 1](|classes|AbstractBC/examples/SetElemToLocalBoundary_test_1.F90)
! - [test 2](|classes|AbstractBC/examples/SetElemToLocalBoundary_test_2.F90)
!   selection by element number and by box
!
! See also: [[AbstractBC_:GetElemToFace]], [[AbstractBC_:GetElemToEdge]]

INTERFACE
  MODULE SUBROUTINE obj_SetElemToLocalBoundary(obj)
    CLASS(AbstractBC_), INTENT(INOUT) :: obj
    !! Abstract boundary condition
  END SUBROUTINE obj_SetElemToLocalBoundary
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GetFacetData@NBCMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-27
! summary: Get the element data of one boundary face
!
! Prepares the data needed to compute an integral on one boundary face,
! for example the load of a Neumann condition.
!
! The face is entry `indx` of the element to face data.
! The method does the following:
!
! 1. Finds the cell and the local face number of the entry.
! 2. Returns the cell connectivity of the variable and the geometry.
! 3. Returns the facet connectivity of the geometry.
! 4. Returns the quadrature points and the shape data of the cell and
!    the facet.
! 5. Returns the nodal coordinates of the cell in `xij`.
!
! The method does not compute the values of the condition. Use
! `AbstractBC_:Get` for that.
!
! @note
! Call `SetElemToLocalBoundary` first, so that the element to face data
! exists.
! @endnote
!
! Changes:
!   - 2026-12-21: Renamed from `GetNBCValue`. The arguments `nodeNum`,
!     `nodalValue`, `nrow`, `ncol` and `times` had no effect and are
!     removed.
!
! Examples
!
! - [test 1](|classes|AbstractBC/examples/GetFacetData_test_1.F90)
!
! See also: [[AbstractBC_:SetElemToLocalBoundary]]

INTERFACE
  MODULE SUBROUTINE obj_GetFacetData( &
    obj, mesh, fedof, geofedof, indx, cellCon, tCellCon, geoCellCon, &
    tGeoCellCon, geoFacetCon, tGeoFacetCon, quad, facetQuad, elemsd, &
    facetElemsd, geoElemsd, geoFacetElemsd, xij, xij_i, xij_j)
    CLASS(AbstractBC_), INTENT(INOUT) :: obj
    !! Abstract boundary condition
    CLASS(AbstractMesh_), INTENT(INOUT) :: mesh
    !! Mesh
    CLASS(FEDOF_), INTENT(INOUT) :: fedof, geofedof
    !! Degree of freedom for variable and geometry
    INTEGER(I4B), INTENT(IN) :: indx
    !! Index of the entry in the element to face data
    INTEGER(I4B), INTENT(INOUT) :: cellCon(:), geoCellCon(:), geoFacetCon(:)
    !! cell connectivity for variable and geometry
    INTEGER(I4B), INTENT(OUT) :: tCellCon, tGeoCellCon, tGeoFacetCon
    !! Number of values written in `cellCon`, `geoCellCon` and
    !! `geoFacetCon`
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad, facetQuad
    !! Quadrature points on the cell and on the facet
    TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd, facetElemsd, geoElemsd, &
                                           geoFacetElemsd
    !! Shape data of the variable and the geometry, on the cell and the facet
    REAL(DFP), INTENT(INOUT) :: xij(:, :)
    !! Nodal coordinates of the cell
    INTEGER(I4B), INTENT(OUT) :: xij_i, xij_j
    !! Number of rows and columns written in `xij`
  END SUBROUTINE obj_GetFacetData
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetNodeNumber@GetValueMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-27
! summary: Get the nodeNum
!
! Returns the DOF numbers of the boundary in `nodeNum`.
! It also returns the number of values written, `tsize`.
!
! The method writes the DOFs in this order:
!
! 1. DOFs on the boundary vertices, starting at `iNodeOnNode`.
! 2. DOFs on the boundary faces, starting at `iNodeOnFace`.
! 3. DOFs on the boundary edges, starting at `iNodeOnEdge`.
!
! The method first builds the element to face and element to edge data.
! The size of `nodeNum` must be at least `GetTotalNodeNum`.
!
! In a broken space the mesh vertices, edges and faces own no DOF.
! The method then uses the DOFs of the cells next to the boundary faces.
! A vertex or an edge shared by two boundary faces appears once for each
! face. A cell of order zero has no DOF on its faces.
!
! @note
! In a broken space the boundary selection must use the mesh id of its
! faces.
! @endnote
!
! Changes:
!   - 2026-12-11: Support broken spaces.
!   - 2026-12-21: Support broken spaces on 3D meshes.
!
! Examples
!
! - [test 1](|classes|AbstractBC/examples/GetNodeNumber_test_1.F90)
! - [test 2](|classes|DirichletBC/examples/Get_test_1.F90)
! - [test 3](|classes|DirichletBC/examples/Get_test_7.F90)
!   broken spaces on hexahedron and tetrahedron meshes
!
! See also: [[AbstractBC_:GetTotalNodeNum]]

INTERFACE
  MODULE SUBROUTINE obj_GetNodeNumber( &
    obj, fedof, nodeNum, tsize, iNodeOnNode, iNodeOnFace, iNodeOnEdge)
    CLASS(AbstractBC_), INTENT(INOUT) :: obj
    !! Abstract boundary condition
    CLASS(FEDOF_), INTENT(INOUT) :: fedof
    !! finite element degree of freedom
    INTEGER(I4B), INTENT(INOUT) :: nodeNum(:)
    !! DOF numbers of the boundary.
    !! Its size must be at least `obj%GetTotalNodeNum(fedof)`.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Total number of values written in `nodeNum`
    INTEGER(I4B), INTENT(OUT) :: iNodeOnNode
    !! Index in `nodeNum` where the DOFs on vertices start
    INTEGER(I4B), INTENT(OUT) :: iNodeOnFace
    !! Index in `nodeNum` where the DOFs on faces start
    INTEGER(I4B), INTENT(OUT) :: iNodeOnEdge
    !! Index in `nodeNum` where the DOFs on edges start
  END SUBROUTINE obj_GetNodeNumber
END INTERFACE

!----------------------------------------------------------------------------
!                                           GetConstantNodalValue@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-19
! summary: Get constant nodal values
!
! Returns the constant value of the boundary condition.
!
! @note
! The nodal value type of `obj` must be constant, and `obj%nodalValue`
! must hold data. In debug builds, the method raises an error
! otherwise.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractBC/examples/Set_test_1.F90)
!   `Set` test
! - [test 1](|classes|AbstractBC/examples/SetConstantNodalValue_test_1.F90)
!   `SetConstantNodalValue` test
!
! See also: [[AbstractBC_:SetConstantNodalValue]]

INTERFACE
  MODULE FUNCTION obj_GetConstantNodalValue(obj) RESULT(ans)
    CLASS(AbstractBC_), INTENT(IN) :: obj
    !! Abstract boundary condition
    REAL(DFP) :: ans
    !! The constant nodal value
  END FUNCTION obj_GetConstantNodalValue
END INTERFACE

!----------------------------------------------------------------------------
!                                            GetFaceTopology@GetValueMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Get the vertices and edges of a local face of a cell
!
! Private helper of this module. The numbers are local to the cell, so
! they are also the positions of the DOFs in the block of the cell.
!
! In a 2D mesh a face is a line: two vertices, no edges. In a 3D mesh a
! face is a triangle or a quadrangle. Its edge `ii` joins its vertices
! `ii` and `ii + 1`; the last edge joins the last and the first vertex.

INTERFACE
  MODULE SUBROUTINE GetFaceTopology(mesh, localCellNumber, &
                                    localFaceNumber, vertex, tVertices, &
                                    edge, tEdges)
    CLASS(AbstractMesh_), INTENT(IN) :: mesh
    !! Mesh
    INTEGER(I4B), INTENT(IN) :: localCellNumber
    !! Local cell number
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local face number in the cell
    INTEGER(I4B), INTENT(OUT) :: vertex(4)
    !! Local vertex numbers of the face, the first `tVertices` are set
    INTEGER(I4B), INTENT(OUT) :: tVertices
    !! Number of vertices of the face
    INTEGER(I4B), INTENT(OUT) :: edge(4)
    !! Local edge numbers of the face, the first `tEdges` are set
    INTEGER(I4B), INTENT(OUT) :: tEdges
    !! Number of edges of the face
  END SUBROUTINE GetFaceTopology
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE AbstractBC_Class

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
! date: 2024-06-11
! summary: Abstract mesh field, data defined element by element on a mesh
!
! This module defines [[AbstractMeshField_]]. The class stores finite
! element data element by element on a mesh. The data can be a scalar,
! a vector, or a matrix.
!
! The data inside an element can be constant. It can also vary in space,
! in time, or in space and time. You can define the data at nodes or at
! quadrature points.
!
! The concrete class is [[MeshField_]] in `MeshField_Class`. The tests of
! this module use `MeshField_`. They are in
! `src/modules/AbstractMeshField/examples/`.

MODULE AbstractMeshField_Class
USE AbstractMaterial_Class, ONLY: AbstractMaterial_
USE AbstractMaterial_Class, ONLY: AbstractMaterialPointer_
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FieldOpt_Class, ONLY: typefield => TypeFieldOpt
USE GlobalData, ONLY: DFP, I4B, LGT
USE HDF5File_Class, ONLY: HDF5File_
USE String_Class, ONLY: String
USE UserFunction_Class, ONLY: UserFunction_
USE UserFunction_Class, ONLY: UserFunctionPointer_
IMPLICIT NONE
PRIVATE

PUBLIC :: AbstractMeshField_
PUBLIC :: AbstractMeshFieldDeallocate
PUBLIC :: AbstractMeshFieldInitiate
PUBLIC :: AbstractMeshFieldGetShapeAndSize

!----------------------------------------------------------------------------
!                                                         AbstractMeshField_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-11
! summary: Abstract mesh field
!
! `AbstractMeshField_` stores the data of a finite element variable for
! each element of a mesh.
!
! Four options define the field.
!
! - `fieldType` says how the data changes from one element to another.
!   If it is constant, the field stores one set of data and uses it for
!   every element, so `tSize` is 1. If it is normal, every element has
!   its own data, so `tSize` is the total number of elements.
! - `varType` says how the data changes inside an element. It is
!   constant, space, time, or `spaceTime`.
! - `rank` is scalar, vector, or matrix.
! - `defineOn` is nodal or quadrature.
!
! The field keeps the data of all elements in one vector, `val`.
! It keeps the shape of that data in one vector, `ss`.
! For local element `e`, the data is `val(indxVal(e):indxVal(e+1)-1)`.
! Its shape is `ss(indxShape(e):indxShape(e+1)-1)`.
! The field keeps the data of one element in column major order.
! A vector field which varies in space has the shape
! `[spaceCompo, nns]`.
!
! The size of the shape vector of an element is `totalShape`.
!
! | rank   | constant | space or time | `spaceTime` |
! |--------|----------|---------------|-------------|
! | scalar | 1        | 1             | 2           |
! | vector | 1        | 2             | 3           |
! | matrix | 2        | 3             | 4           |
!
! Initiate allocates the memory but does not fill the values.
! Insert fills the values.
!
! @note
! Call Insert element by element, in increasing order of the local
! element number. Insert computes `indxVal(e+1)` from `indxVal(e)`.
! @endnote
!
! Set updates an element that Insert has already filled. The size of the
! data must not change.
!
! Formula:
!   $$ \mathrm{size}(e) = \mathrm{indxVal}(e+1) - \mathrm{indxVal}(e)
!   = \prod_{i=1}^{\mathrm{totalShape}} s_i(e) $$
!
! See also: [[MeshField_]], [[obj_Initiate4]], [[obj_Insert1]],
! [[obj_Set1]], [[obj_Get]]

TYPE, ABSTRACT :: AbstractMeshField_
  PRIVATE
  LOGICAL(LGT) :: isInit = .FALSE.
  !! True after an `Initiate` method has run
  INTEGER(I4B) :: fieldType = typefield%normal
  !! How the data changes from one element to another.
  !! Normal means every element has its own data.
  !! Constant means all elements share the same data.
  TYPE(String) :: name
  !! name of the field
  TYPE(String) :: engine
  !! Engine of the field, for example
  !! `NATIVE_SERIAL`, `NATIVE_OMP`, `NATIVE_MPI`, `PETSC`, `LIS_SERIAL`,
  !! `LIS_OMP`, `LIS_MPI`
  INTEGER(I4B) :: tSize = 0
  !! Number of elements that have data.
  !! It is 1 if `fieldType` is constant, else the total number of
  !! elements.
  INTEGER(I4B) :: defineOn = 0
  !! Nodal - nodal values
  !! Quadrature - quadrature values
  INTEGER(I4B) :: RANK = 0
  !! Scalar, Vector, Matrix
  INTEGER(I4B) :: varType = 0
  !! Constant, Space, Time, SpaceTime
  INTEGER(I4B) :: totalShape = 0
  !! Size of the shape vector of one element.
  !! It depends on the rank and on `varType`.
  !! For a scalar it is 1, or 2 for `spaceTime`.
  !! For a vector it is 1 if constant, 2 for space or time, and 3
  !! for `spaceTime`.
  !! For a matrix it is 2 if constant, 3 for space or time, and 4
  !! for `spaceTime`.
  INTEGER(I4B) :: maxShape(fevaropt%maxRank)
  !! Upper bound of the shape of the data of an element.
  !! It holds one bound for each dimension.
  INTEGER(I4B), ALLOCATABLE :: ss(:)
  !! Shape of the data of all elements.
  !! The shape of element `e` is `ss(indxShape(e):indxShape(e+1)-1)`.
  INTEGER(I4B), ALLOCATABLE :: indxShape(:)
  !! Index for shape, the size of `indxShape` is `tSize+1`
  INTEGER(I4B), ALLOCATABLE :: indxVal(:)
  !! Index for value, the size of `indxVal` is `tSize+1`.
  !! `indxVal(iel)` is the start index of element `iel`.
  !! `indxVal(iel+1)-indxVal(iel)` is the number of values in element
  !! `iel`.
  REAL(DFP), ALLOCATABLE :: val(:)
  !! Values of all elements.
  !! `val(indxVal(iel):indxVal(iel+1)-1)` belongs to local element
  !! `iel`. The shape in `ss` tells how to read these values.
  CLASS(AbstractMesh_), POINTER :: mesh => NULL()
  !! Mesh which contains the information of the finite element.

CONTAINS
  ! @ConstructorMethods
  PROCEDURE, PASS(obj) :: Initiate1 => obj_Initiate1
  !! Initiate by copying other fields, and different options
  PROCEDURE, PASS(obj) :: Initiate2 => obj_Initiate2
  !! Initiate from Abstract materials
  PROCEDURE, PASS(obj) :: Initiate3 => obj_Initiate3
  !! Initiate from user function
  PROCEDURE, PASS(obj) :: Initiate4 => obj_Initiate4
  !! Initiate from arguments
  PROCEDURE, PASS(obj) :: Initiate5 => obj_Initiate5
  !! Initiate from Abstract materials and quadrature field
  PROCEDURE, PASS(obj) :: Initiate6 => obj_Initiate6
  !! Initiate from user function and quadrature field
  PROCEDURE, PASS(obj) :: Initiate7 => obj_Initiate7
  !! Initiate from the shape of the data of each element
  PROCEDURE, PASS(obj) :: Initiate8 => obj_Initiate8
  !! Initiate one row per material property, blocks from the materials
  GENERIC, PUBLIC :: Initiate => Initiate1, Initiate2, Initiate3, &
    Initiate4, Initiate5, Initiate6, Initiate7, Initiate8
  !! Generic initiate method
  PROCEDURE, PUBLIC, PASS(obj) :: InitiateCellMeasure => &
    obj_InitiateCellMeasure
  !! Initiate a scalar field with the measure of every cell
  PROCEDURE, PUBLIC, PASS(obj) :: InitiateScalarSpaceFEVariable => &
    obj_InitiateScalarSpaceFEVariable
  !! Initiate a scalar space finite element variable [[FEVariable_]]
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Deallocate the field

  ! @IOMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the field
  PROCEDURE, PUBLIC, PASS(obj) :: IMPORT => obj_Import
  !! Import data from hdf5 file
  PROCEDURE, PUBLIC, PASS(obj) :: Export => obj_Export
  !! Export data in hdf5 file
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: WriteData_vtk => &
    obj_WriteData_vtk
  !! Export data in a VTK file
  GENERIC, PUBLIC :: WriteData => WriteData_vtk
  !! Write data in VTK file

  ! @GetMethods
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: Shape => obj_Shape
  !! Return shape
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: Get => obj_Get
  !! Getting the value
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: Get_ => obj_Get_
  !! Getting the value in FEVariable without allocation
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: InitiateFEVariable => &
    obj_InitiateFEVariable
  !! Initiate an FEVariable for Get_
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: GetElementValue_1 => &
    obj_GetElementValue_1
  !! Copy the values of an element into a rank-2 array
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: GetElementValue_2 => &
    obj_GetElementValue_2
  !! Copy the values of all or listed elements into a rank-3 array
  GENERIC, PUBLIC :: GetElementValue_ => GetElementValue_1, &
    GetElementValue_2
  !! Copy the values of elements into an array, without allocation
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: IsInitiated => &
    obj_IsInitiated
  !! Returns true after an `Initiate` method has run
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetMeshPointer => &
    obj_GetMeshPointer
  !! get mesh pointer
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetMaxNNE => &
    obj_GetMaxNNE
  !! Get the maximum number of nodes in space, read from `maxShape`
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetSpaceVectorField_ => &
    obj_GetSpaceVectorField_
  !! get the space values from vector mesh field without allocation.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetSpaceScalarField_ => &
    obj_GetSpaceScalarField_
  !! get the space values from Scalar mesh field without allocation.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetConstantScalarField_ => obj_GetConstantScalarField_
  !! get the Constant values from Scalar mesh field without allocation.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetRank => &
    obj_GetRank
  !! Get rank of the field
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetTotalElements => &
    obj_GetTotalElements
  !! Get the total number of elements, `tSize`
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetVarType => &
    obj_GetVarType
  !! Get `varType` of the field
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetDefineOn => &
    obj_GetDefineOn
  !! Get `defineOn` of the field
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: IsNodalVariable => &
    obj_IsNodalVariable
  !! Returns .true. if  `defineOn` is Nodal
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: IsQuadratureVariable => &
    obj_IsQuadratureVariable
  !! Returns .true. if  `defineOn` is Quadrature
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetTotalShape => &
    obj_GetTotalShape
  !! Get total shape of data, this the size of shape vector
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetShape => &
    obj_GetShape
  !! Get the shape of data for a given element

  ! @AddMethods
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: Add1 => obj_Add1
  !! Adding a value to an element
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: Add2 => obj_Add2
  !! Add a value to all the elements
  GENERIC, PUBLIC :: Add => Add1, Add2

  ! @SetMethods
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: Set1 => obj_Set1
  !! Setting the value by using `FEVariable_`
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: Set2 => obj_Set2
  !! Setting the value by using `UserFunction_`
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: Set3 => obj_Set3
  !! Setting the value by using material
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: Set4 => obj_Set4
  !! Set all values by using the FEVariable
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: Set5 => obj_Set5
  !! Set the value of an element by using the user function
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: Set6 => obj_Set6
  !! Set the values by using `AbstractMaterialPointer_`
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: Set7 => obj_Set7
  !! Set the values by using user function pointers
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: Set8 => obj_Set8
  !! Set one row per material property from the materials

  GENERIC, PUBLIC :: Set => Set1, Set2, Set3, Set4, Set5, Set6, Set7, &
    Set8
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: CopyValue => &
    obj_CopyValue
  !! Copy the values of another field with the same blocks
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: SetElementValue1 => &
    obj_SetElementValue1
  !! Copy a rank-2 array into the values of an element
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: SetElementValue2 => &
    obj_SetElementValue2
  !! Copy a rank-3 array into the values of all or listed elements
  GENERIC, PUBLIC :: SetElementValue => SetElementValue1, SetElementValue2
  !! Copy an array into the values of elements

  ! @InsertMethods
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: Insert1 => obj_Insert1
  !! Inserting the value by using `FEVariable_`
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: Insert2 => obj_Insert2
  !! Inserting the value by using `UserFunction_`
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: Insert3 => obj_Insert3
  !! Insertting the value by using material
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: Insert4 => obj_Insert4
  !! Insert all values by using the FEVariable
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: Insert5 => obj_Insert5
  !! Insert the value of one element by using a user function
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: Insert6 => obj_Insert6
  !!  Insert the values by using AbstractMaterialPointer
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: Insert7 => obj_Insert7
  !! Insert the values by using user functions
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: Insert8 => obj_Insert8
  !! Insert the values by using user functions and a quadrature field
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: Insert9 => obj_Insert9
  !! Insert the values in a element using user functions and
  !! quadrature points

  GENERIC, PUBLIC :: Insert => Insert1, Insert2, Insert3, Insert4, &
    Insert5, Insert6, Insert7, Insert8, Insert9
END TYPE AbstractMeshField_

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-24
! summary: Initiate by copying other fields, and different options
!
! Copies all the data of `obj2` into `obj`.
! This includes the options and the arrays `val`, `indxVal`, `ss` and
! `indxShape`. The copy is deep, so a later change in `obj2` does not
! change `obj`.
!
! The mesh pointer of `obj` points to the mesh of `obj2`.
! The mesh itself is not copied.
!
! Examples
!
! - [test 2](|classes|AbstractMeshField/examples/Initiate_test_2.F90)
!
! See also: [[obj_Initiate4]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate1(obj, obj2, copyFull, copyStructure, &
                                  usePointer)
    CLASS(AbstractMeshField_), INTENT(INOUT) :: obj
    !! mesh field to initiate
    CLASS(AbstractMeshField_), INTENT(INOUT) :: obj2
    !! mesh field to copy from
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: copyFull
    !! not used at present
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: copyStructure
    !! not used at present
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: usePointer
    !! not used at present
  END SUBROUTINE obj_Initiate1
END INTERFACE

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-24
! summary: Initiate from abstractMaterials
!
! Initiates the field from a property of a material.
! The material stores a user function for each property name.
! This method takes the user function called `name` from `material`.
! It then works like [[obj_Initiate3]] with that function.
!
! The method allocates memory. It does not fill the values.
!
! @note
! `name` must be a property of `material`. A debug build reports an
! error when it is not.
! @endnote
!
! Examples
!
! - [test 5](|classes|AbstractMeshField/examples/Initiate_test_5.F90)
!
! See also: [[obj_Initiate3]], [[obj_Initiate5]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate2(obj, mesh, material, name, engine, nnt)
    CLASS(AbstractMeshField_), INTENT(INOUT) :: obj
    !! AbstractMeshField
    CLASS(AbstractMesh_), TARGET, INTENT(IN) :: mesh
    !! mesh
    CLASS(AbstractMaterial_), INTENT(INOUT) :: material
    !! Abstract material
    CHARACTER(*), INTENT(IN) :: name
    !! name of the material property, also the name of the field
    CHARACTER(*), INTENT(IN) :: engine
    !! engine of the AbstractMeshField
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: nnt
    !! number of nodes in time, used when the data varies in time
  END SUBROUTINE obj_Initiate2
END INTERFACE

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-24
! summary: Initiate from UserFunction_
!
! Initiates the field from a user function. The function decides the
! rank and the variable type of the field.
!
! The method allocates memory. It does not fill the values. Use
! [[obj_Insert2]] to fill them.
!
! The method sets these options.
!
! - `fieldType` is normal, so every element has its own data.
! - `varType` is `func%GetArgType()`.
! - `rank` is `func%GetReturnType()`.
! - `defineOn` is nodal.
! - `engine` is the argument `engine`.
!
! The number of nodes in space is `mesh%GetMaxNNE()`.
! [[AbstractMeshFieldGetShapeAndSize]] gives the shape of the data.
!
! Examples
!
! - [test 3](|classes|AbstractMeshField/examples/Initiate_test_3.F90)
!
! See also: [[obj_Initiate2]], [[obj_Insert2]], [[obj_Set2]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate3(obj, mesh, func, name, engine, nnt)
    CLASS(AbstractMeshField_), INTENT(INOUT) :: obj
    !! AbstractMeshField
    CLASS(AbstractMesh_), TARGET, INTENT(IN) :: mesh
    !! mesh
    CLASS(UserFunction_), INTENT(INOUT) :: func
    !! User function
    CHARACTER(*), INTENT(IN) :: name
    !! name of the AbstractMeshField
    CHARACTER(*), INTENT(IN) :: engine
    !! engine of the AbstractMeshField
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: nnt
    !! number of nodes in time, used when the data varies in time
  END SUBROUTINE obj_Initiate3
END INTERFACE

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-29
! summary: Initiate AbstractMeshField_ from arguments
!
! Initiates the field from explicit options. The methods that take a
! user function or a material finish by calling this one.
!
! The method allocates memory. It does not fill the values. Use the
! `Insert` methods to fill them.
!
! If the field is already in use, the method deallocates it first.
!
! The method allocates memory as follows.
!
! 1. If `fieldType` is constant, the field stores data for one
!    element, so `tSize` is 1. Otherwise `tSize` is
!    `mesh%GetTotalElements()`.
! 2. The size of `s` becomes `totalShape`.
! 3. The vector `val` gets `PRODUCT(s) * tSize` entries.
!
! The array `s` is the largest shape of the data in one element.
! [[AbstractMeshFieldGetShapeAndSize]] gives `s` for a rank and a
! variable type.
!
! @note
! `SIZE(s)` must not exceed the maximum rank of a finite element
! variable. A debug build reports an error when it does.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractMeshField/examples/Initiate_test_1.F90)
!
! See also: [[obj_Insert1]], [[AbstractMeshFieldGetShapeAndSize]]

INTERFACE AbstractMeshFieldInitiate
  MODULE SUBROUTINE obj_Initiate4( &
    obj, name, fieldType, engine, defineOn, varType, RANK, s, mesh)
    CLASS(AbstractMeshField_), INTENT(INOUT) :: obj
    !! AbstractMeshField
    CHARACTER(*), INTENT(IN) :: name
    !! name of the field
    INTEGER(I4B), INTENT(IN) :: fieldType
    !! field type, normal or constant
    CHARACTER(*), INTENT(IN) :: engine
    !! engine
    INTEGER(I4B), INTENT(IN) :: defineOn
    !! define on Nodal or Quadrature
    INTEGER(I4B), INTENT(IN) :: varType
    !! variable type
    !! how the field varies inside the element
    !! space, time, `spaceTime`, constant
    INTEGER(I4B), INTENT(IN) :: RANK
    !! rank of the field, scalar, vector, matrix
    INTEGER(I4B), INTENT(IN) :: s(:)
    !! largest shape of the data in one element, `SIZE(s)` is `totalShape`
    CLASS(AbstractMesh_), TARGET, INTENT(IN) :: mesh
    !! mesh, the field keeps a pointer to it
  END SUBROUTINE obj_Initiate4
END INTERFACE AbstractMeshFieldInitiate

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-01
! summary: Initiate from the shape of the data of each element
!
! The shape of the data of element `iel` is `elemShape(:, iel)`. The
! method builds the blocks of all elements at once. It allocates the sum
! of the block sizes, so an element with less data takes less memory. A
! block can be empty (a zero entry in its shape). All values are zero.
!
! Use [[obj_Set1]], [[obj_SetElementValue1]] or [[obj_SetElementValue2]]
! to change the values afterwards. Do not call `Insert`, because the
! blocks already exist.
!
! `SIZE(elemShape, 1)` is the length of the shape, see [[obj_Initiate4]].
! `SIZE(elemShape, 2)` is the number of elements of the mesh, or 1 for a
! constant field. If it is 1 for a normal field, every element has the
! shape `elemShape(:, 1)`.
!
! Examples
!
! - [test 1](|classes|MeshField/examples/Initiate_test_7.F90)
!
! See also: [[obj_Initiate4]], [[obj_GetElementValue_1]],
! [[obj_GetElementValue_2]]

INTERFACE AbstractMeshFieldInitiate
  MODULE SUBROUTINE obj_Initiate7( &
    obj, name, fieldType, engine, defineOn, varType, RANK, elemShape, mesh)
    CLASS(AbstractMeshField_), INTENT(INOUT) :: obj
    !! mesh field
    CHARACTER(*), INTENT(IN) :: name
    !! name of the field
    INTEGER(I4B), INTENT(IN) :: fieldType
    !! field type, normal or constant
    CHARACTER(*), INTENT(IN) :: engine
    !! engine
    INTEGER(I4B), INTENT(IN) :: defineOn
    !! define on Nodal or Quadrature
    INTEGER(I4B), INTENT(IN) :: varType
    !! how the field varies inside the element: constant, space, time,
    !! `spaceTime`
    INTEGER(I4B), INTENT(IN) :: RANK
    !! rank of the field, scalar, vector, matrix
    INTEGER(I4B), INTENT(IN) :: elemShape(:, :)
    !! shape of the data of each element, `elemShape(totalShape, tSize)`,
    !! or one column for the same shape in every element
    CLASS(AbstractMesh_), TARGET, INTENT(IN) :: mesh
    !! mesh
  END SUBROUTINE obj_Initiate7
END INTERFACE AbstractMeshFieldInitiate

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-19
! summary: Initiate one row per material property, blocks from the
!   materials
!
! Initiates a vector field with one row per material property. Row `k`
! holds the property `propNames(k)`. The method allocates memory. It
! does not fill the values; call [[obj_Set8]] for that.
!
! The material of medium `medium` in an element gives the size of its
! block. With `n = SIZE(propNames)` the block has one of four shapes.
!
! - Empty if the element has no material, or a material number larger
!   than `SIZE(material)`.
! - `[n, 1]` if all functions `propNames(:)` of its material are
!   constant.
! - `[n, nns]` if `defineOn` is nodal and a function varies in space.
!   `nns` is the number of nodes of the element.
! - `[n, nips]` if `defineOn` is quadrature and a function varies in
!   space. `quadField` gives the number of quadrature points `nips`.
!
! With `rank` scalar and one property, the field is a scalar field
! instead. Its block is `[1]`, `[nns]` or `[nips]` by the same rules, or
! empty. [[obj_Get_]] gives a block of one value as a constant.
!
! The functions must be scalar, constant or functions of space. Every
! material that occurs must have all the properties.
!
! @note
! The method reads `quadField` only for quadrature values with a function
! of space. A debug build checks the functions, `quadField` and `rank`; a
! release build does not.
! @endnote
!
! Examples
!
! - [test 7](|classes|AbstractMeshField/examples/Initiate_test_7.F90)
! - [test 8](|classes|AbstractMeshField/examples/Initiate_test_8.F90)
!
! See also: [[obj_Set8]], [[obj_Initiate7]]

INTERFACE AbstractMeshFieldInitiate
  MODULE SUBROUTINE obj_Initiate8(obj, name, mesh, medium, material, &
                                  propNames, defineOn, engine, quadField, &
                                  RANK)
    CLASS(AbstractMeshField_), INTENT(INOUT) :: obj
    !! mesh field
    CHARACTER(*), INTENT(IN) :: name
    !! name of the field
    CLASS(AbstractMesh_), TARGET, INTENT(IN) :: mesh
    !! mesh
    INTEGER(I4B), INTENT(IN) :: medium
    !! medium of the mesh with the material of every element
    CLASS(AbstractMaterialPointer_), INTENT(INOUT) :: material(:)
    !! materials, indexed by the material number
    TYPE(String), INTENT(IN) :: propNames(:)
    !! names of the material properties, one row each
    INTEGER(I4B), INTENT(IN) :: defineOn
    !! nodal or quadrature
    CHARACTER(*), INTENT(IN) :: engine
    !! engine of the field
    CLASS(AbstractMeshField_), OPTIONAL, INTENT(INOUT) :: quadField
    !! coordinates of the quadrature points, used for quadrature values
    !! with a function of space
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: RANK
    !! vector (default), or scalar for one property
  END SUBROUTINE obj_Initiate8
END INTERFACE AbstractMeshFieldInitiate

!----------------------------------------------------------------------------
!                                       InitiateCellMeasure@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-29
! summary: Initiate a scalar field with the measure of every cell
!
! The field is scalar, constant in each cell and defined on the
! quadrature points. Each cell has one value: its length in 1D, area in
! 2D or volume in 3D.
!
! The measure is the sum of the effective weights of the shape data of
! the cell. [[FEDOF_:GetCellFEWorkData_]] gives the shape data, with the
! quadrature of `fedof`. An inactive cell gets zero.
!
! The field keeps a pointer to the mesh of `fedof`.
!
! Formula:
!
! $$ |K| = \sum_{q} J_q w_q $$
!
! Examples
!
! - [test 1](|classes|AbstractMeshField/examples/InitiateCellMeasure_test_1.F90)
!
! See also: [[obj_Initiate7]], [[obj_GetConstantScalarField_]]

INTERFACE
  MODULE SUBROUTINE obj_InitiateCellMeasure(obj, name, engine, fedof, &
                                            geofedof)
    CLASS(AbstractMeshField_), INTENT(INOUT) :: obj
    !! mesh field
    CHARACTER(*), INTENT(IN) :: name
    !! name of the field
    CHARACTER(*), INTENT(IN) :: engine
    !! engine of the field
    CLASS(FEDOF_), INTENT(INOUT) :: fedof
    !! degrees of freedom of the unknown, gives the quadrature and the mesh
    CLASS(FEDOF_), INTENT(INOUT) :: geofedof
    !! degrees of freedom of the geometry
  END SUBROUTINE obj_InitiateCellMeasure
END INTERFACE

!----------------------------------------------------------------------------
!                             InitiateScalarSpaceFEVariable@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2027-01-01
! summary: Initiate a scalar space [[FEVariable_]]
!
! Makes `ans` a scalar [[FEVariable_]] that varies in space. It has
! `tsize` values, all zero.
!
! The mesh field sets `defineOn` of `ans`. A nodal field gives a nodal
! variable. A quadrature field gives a quadrature variable. The
! rank of the field is not used, so a vector field also gives a scalar
! variable.
!
! The call replaces the old content of `ans`.
!
! Examples
!
! - [test 1](|classes|AbstractMeshField/examples/InitiateScalarSpaceFEVariable_test_1.F90)
!
! See also: [[obj_InitiateFEVariable]], [[obj_GetDefineOn]]

INTERFACE
  MODULE SUBROUTINE obj_InitiateScalarSpaceFEVariable(obj, ans, tsize)
    CLASS(AbstractMeshField_), INTENT(IN) :: obj
    !! mesh field, must be initiated
    TYPE(FEVariable_), INTENT(INOUT) :: ans
    !! scalar space finite element variable
    INTEGER(I4B), INTENT(IN) :: tsize
    !! number of values in `ans`: number of nodes for a nodal field,
    !! number of quadrature points for a quadrature field
  END SUBROUTINE obj_InitiateScalarSpaceFEVariable
END INTERFACE

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-24
! summary: Initiate from abstract materials and quadrature fields
!
! Initiates a field at quadrature points from a property of a material.
! The material stores a user function for each property name.
! This method takes the user function called `name` from `material`.
! It then works like [[obj_Initiate6]] with that function.
!
! The method allocates memory. It does not fill the values.
!
! @note
! `name` must be a property of `material`. A debug build reports an
! error when it is not.
! @endnote
!
! Examples
!
! - [test 6](|classes|AbstractMeshField/examples/Initiate_test_6.F90)
!
! See also: [[obj_Initiate6]], [[obj_Initiate2]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate5(obj, quadField, material, name, &
                                  engine, nnt)
    CLASS(AbstractMeshField_), INTENT(INOUT) :: obj
    !! AbstractMeshField
    CLASS(AbstractMeshField_), INTENT(INOUT) :: quadField
    !! vector mesh field which holds the quadrature points
    CLASS(AbstractMaterial_), INTENT(INOUT) :: material
    !! Abstract material
    CHARACTER(*), INTENT(IN) :: name
    !! name of the material property, also the name of the field
    CHARACTER(*), INTENT(IN) :: engine
    !! engine of the AbstractMeshField
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: nnt
    !! number of nodes in time, used when the data varies in time
  END SUBROUTINE obj_Initiate5
END INTERFACE

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-24
! summary: Initiate from UserFunction_ at quadrature points
!
! Initiates a field at the quadrature points of `quadField` from a user
! function. The function decides the rank and the variable type.
!
! The method allocates memory. It does not fill the values. Use
! [[obj_Insert9]] to fill them.
!
! The method sets these options.
!
! - `fieldType` is normal, so every element has its own data.
! - `varType` is `func%GetArgType()`.
! - `rank` is `func%GetReturnType()`.
! - `defineOn` is quadrature.
! - `engine` is the argument `engine`.
!
! The number of points in space is `quadField%GetMaxNNE()`. This is the
! largest number of quadrature points in an element. The mesh of the new
! field is the mesh of `quadField`.
!
! Examples
!
! - [test 4](|classes|AbstractMeshField/examples/Initiate_test_4.F90)
!
! See also: [[obj_Initiate5]], [[obj_Insert9]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate6(obj, quadField, func, name, engine, nnt)
    CLASS(AbstractMeshField_), INTENT(INOUT) :: obj
    !! AbstractMeshField
    CLASS(AbstractMeshField_), INTENT(INOUT) :: quadField
    !! vector mesh field which holds the quadrature points
    CLASS(UserFunction_), INTENT(INOUT) :: func
    !! User function
    CHARACTER(*), INTENT(IN) :: name
    !! name of the AbstractMeshField
    CHARACTER(*), INTENT(IN) :: engine
    !! engine of the AbstractMeshField
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: nnt
    !! number of nodes in time, used when the data varies in time
  END SUBROUTINE obj_Initiate6
END INTERFACE

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-21
! summary: Deallocates data in [[AbstractMeshField_]]
!
! Releases the data of the field and resets the options to their
! defaults. The method nullifies the mesh pointer. It does not
! deallocate the mesh itself.
!
! After this call, `obj%IsInitiated()` returns false.
!
! Changes:
!   - 2026-12-17: the binding is overridable, so a child class can also
!     release its own data
!
! Examples
!
! - [test 1](|classes|AbstractMeshField/examples/Deallocate_test_1.F90)
!
! See also: [[obj_IsInitiated]]

INTERFACE AbstractMeshFieldDeallocate
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(AbstractMeshField_), INTENT(INOUT) :: obj
    !! mesh field
  END SUBROUTINE obj_Deallocate
END INTERFACE AbstractMeshFieldDeallocate

!----------------------------------------------------------------------------
!                                                           Shape@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-02-17
! summary: This function returns the shape of data in an element
!
! Returns the shape of the data stored for one element.
! The size of the result is `totalShape`.
!
! The result depends on the rank and the variable type of the field.
!
! - Scalar: `[1]` for constant, `[nns]` for space, `[nnt]` for time,
!   and `[nns, nnt]` for `spaceTime`.
! - Vector: `[spaceCompo]` for constant, `[spaceCompo, nns]` for space,
!   `[spaceCompo, nnt]` for time, and `[spaceCompo, nns, nnt]` for
!   `spaceTime`.
! - Matrix: `[dim1, dim2]` for constant, `[dim1, dim2, nns]` for space,
!   `[dim1, dim2, nnt]` for time, and `[dim1, dim2, nns, nnt]` for
!   `spaceTime`.
!
! Here `nns` is the number of nodes in space and `nnt` is the number of
! nodes in time.
!
! @note
! Call this function after `Insert` has filled the element. `Insert`
! writes the shape of the element.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B), ALLOCATABLE(:) - shape of data in the element
!
! Examples
!
! - [test 1](|classes|AbstractMeshField/examples/Shape_test_1.F90)
!   vector field which varies in space
! - [test 2](|classes|AbstractMeshField/examples/Shape_test_2.F90)
!   constant field
!
! See also: [[obj_GetShape]], [[obj_GetTotalShape]]

INTERFACE
  MODULE FUNCTION obj_Shape(obj, globalElement, islocal) RESULT(ans)
    CLASS(AbstractMeshField_), INTENT(IN) :: obj
    !! mesh field
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global or local element number
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! if true then `globalElement` is a local element number
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! shape of data in the element, size of `ans` is `totalShape`
  END FUNCTION obj_Shape
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-02-17
! summary: Get the values of one element from AbstractMeshField_
!
! Copies the data of one element into `fevar`.
! The method reallocates `fevar%val` when it is too small.
!
! The method sets `fevar` as follows.
!
! 1. `fevar%len` is the number of values of the element.
! 2. `fevar%val(1:fevar%len)` holds the values.
! 3. `fevar%s` holds the shape of the data.
! 4. `fevar%rank`, `fevar%varType` and `fevar%defineOn` come from `obj`.
!    In a scalar field that varies in space, a block of one value is a
!    constant instead (see [[obj_Initiate8]]).
!
! If `fieldType` is constant, the field stores one element.
! The method returns that element for every `globalElement`.
!
! Examples
!
! - [test 1](|classes|AbstractMeshField/examples/Get__test_1.F90)
!
! See also: [[obj_Get_]], [[obj_Insert1]]

INTERFACE
  MODULE SUBROUTINE obj_Get(obj, globalElement, fevar, islocal)
    CLASS(AbstractMeshField_), INTENT(IN) :: obj
    !! mesh field
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global or local element
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! if true, then `globalElement` is a local element number
    TYPE(FEVariable_), INTENT(INOUT) :: fevar
    !! `FEVariable_` that receives the data of the element
  END SUBROUTINE obj_Get
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Get_@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-24
! summary: Get the values of one element without allocation
!
! This method works like [[obj_Get]], but it never allocates memory.
! The caller must initiate `fevar` first, with enough capacity.
! [[obj_InitiateFEVariable]] does this.
!
! The method copies the data of the element into `fevar%val`.
! It sets `fevar%len`, `fevar%s` and `fevar%varType`.
! It does not change `fevar%defineOn` and `fevar%rank`.
!
! `fevar%varType` is the variable type of the field. In a scalar field
! that varies in space, a block of one value is a constant instead. Such
! blocks come from a constant material in [[obj_Initiate8]].
!
! @note
! A debug build checks that `fevar%defineOn` equals `obj%defineOn`
! and that `fevar%rank` equals `obj%rank`. It also checks that
! `fevar%capacity` is at least the size of the element data.
! A release build skips these checks.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractMeshField/examples/Get__test_1.F90)
!
! See also: [[obj_Get]], [[obj_InitiateFEVariable]]

INTERFACE
  MODULE SUBROUTINE obj_Get_(obj, globalElement, fevar, islocal)
    CLASS(AbstractMeshField_), INTENT(IN) :: obj
    !! mesh field
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global or local element
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! if true, then `globalElement` is a local element number
    TYPE(FEVariable_), INTENT(INOUT) :: fevar
    !! initiated `FEVariable_` that receives the data of the element
  END SUBROUTINE obj_Get_
END INTERFACE

!----------------------------------------------------------------------------
!                                             InitiateFEVariable@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Initiate an FEVariable_ that can hold any element of the field
!
! [[obj_Get_]] never allocates memory, so the caller must give it a
! `fevar` with the right type and enough space. This method prepares
! such a `fevar`. Call it once before the loop over the elements.
!
! The method sets `fevar` as follows.
!
! 1. `fevar%rank`, `fevar%varType` and `fevar%defineOn` come from `obj`.
! 2. The capacity of `fevar` is enough for the largest element.
! 3. All values are zero.
!
! If `fevar` already has enough space, the method keeps it.
!
! Examples
!
! - [test 1](|classes|AbstractMeshField/examples/InitiateFEVariable_test_1.F90)
!
! See also: [[obj_Get_]]

INTERFACE
  MODULE SUBROUTINE obj_InitiateFEVariable(obj, fevar)
    CLASS(AbstractMeshField_), INTENT(IN) :: obj
    !! initiated mesh field
    TYPE(FEVariable_), INTENT(INOUT) :: fevar
    !! variable to pass to `Get_`
  END SUBROUTINE obj_InitiateFEVariable
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetElementValue_@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-01
! summary: Copy the values of an element into a rank-2 array
!
! The field keeps the data of an element column-major, with the shape `s`
! of the element. This method copies it into `ans(1:nrow, 1:ncol)` with
! `nrow = s(1)` and `ncol` the product of the other entries of `s`. For a
! vector field at quadrature points, `nrow` is the number of components
! and `ncol` is the number of points. For a shape of length one,
! `ncol = 1`. For an empty block `nrow` or `ncol` is zero.
!
! The method copies the values once, without a work `FEVariable_`. It
! takes a local element number (`islocal = .TRUE.`) as the index of the
! block, without a call to the mesh.
!
! Changes:
!   - 2026-12-23: the specific procedure is `obj_GetElementValue_1` of the
!     generic `GetElementValue_`, see [[obj_GetElementValue_2]] (#1968)
!
! Examples
!
! - [test 1](|classes|MeshField/examples/GetElementValue__test_1.F90)
!
! See also: [[obj_SetElementValue1]], [[obj_GetElementValue_2]],
! [[obj_Get_]]

INTERFACE
  MODULE SUBROUTINE obj_GetElementValue_1(obj, globalElement, islocal, &
                                          ans, nrow, ncol)
    CLASS(AbstractMeshField_), INTENT(IN) :: obj
    !! mesh field
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! element number, local if `islocal` is true
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: islocal
    !! if true, `globalElement` is a local element number
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! values of the element in `ans(1:nrow, 1:ncol)`; the caller allocates
    !! it
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! first entry of the shape of the element
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! product of the other entries of the shape
  END SUBROUTINE obj_GetElementValue_1
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetElementValue_@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Copy the values of all or listed elements into a rank-3 array
!
! Copies the block of element `k` into `ans(:, :, k)`, as
! [[obj_GetElementValue_1]] does for one element. The block fills
! `ans(1:nr, 1:nc, k)`. Here `nr` is the first entry of the shape of the
! element, and `nc` the product of the other entries. The rest of
! `ans(:, :, k)` is zero. So the method pads elements with fewer values,
! or an empty block, with zeros.
!
! The method copies these elements.
!
! - If `globalElement` is present, element `k` is `globalElement(k)`.
!   The numbers are local if `islocal` is true.
! - Otherwise element `k` is the local element `k`, for all elements of
!   the field. A constant field has one block.
!
! For a vector field at quadrature points, `ans` has the layout
! `(components, points, elements)`. `QuadratureDataUtility` takes the
! same layout.
!
! The method writes `ans(:, :, 1:n)`. The rest of `ans` keeps its
! values. The method does not allocate.
!
! @note
! A debug build checks that `ans` is large enough and that the listed
! elements are in range. A release build does not check.
! @endnote
!
! Examples
!
! - [test 2](|classes|MeshField/examples/GetElementValue__test_2.F90)
!
! See also: [[obj_GetElementValue_1]], [[obj_SetElementValue2]]

INTERFACE
  MODULE SUBROUTINE obj_GetElementValue_2(obj, ans, nrow, ncol, n, &
                                          globalElement, islocal)
    CLASS(AbstractMeshField_), INTENT(IN) :: obj
    !! mesh field
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :)
    !! values of element `k` in `ans(:, :, k)`, padded with zeros; the
    !! caller allocates it
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! largest first entry of the shapes of the elements
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! largest product of the other entries of the shapes
    INTEGER(I4B), INTENT(OUT) :: n
    !! number of elements written, `ans(:, :, 1:n)`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: globalElement(:)
    !! element numbers, local if `islocal` is true; all elements if absent
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: islocal
    !! if true, `globalElement` holds local element numbers
  END SUBROUTINE obj_GetElementValue_2
END INTERFACE

!----------------------------------------------------------------------------
!                                                   IsInitiated@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-28
! summary: Returns true if the mesh field is initiated
!
! Returns true after one of the `Initiate` methods has run.
! It returns false before that, and after `Deallocate`.
!
! Returns:
!   ans : LOGICAL(LGT) - true if an `Initiate` method has run on `obj`
!
! See also: [[obj_Deallocate]]

INTERFACE
  MODULE FUNCTION obj_IsInitiated(obj) RESULT(ans)
    CLASS(AbstractMeshField_), INTENT(IN) :: obj
    !! mesh field
    LOGICAL(LGT) :: ans
    !! true if an `Initiate` method has run on `obj`
  END FUNCTION obj_IsInitiated
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetMeshPointer@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-27
! summary: Returns the mesh pointer of the mesh field
!
! Returns a pointer to the mesh of the field.
! The pointer is not associated before `Initiate` and after `Deallocate`.
!
! Returns:
!   ans : `CLASS(AbstractMesh_), POINTER` - mesh of the mesh field
!
! See also: [[obj_Initiate4]]

INTERFACE
  MODULE FUNCTION obj_GetMeshPointer(obj) RESULT(ans)
    CLASS(AbstractMeshField_), INTENT(IN) :: obj
    !! mesh field
    CLASS(AbstractMesh_), POINTER :: ans
    !! mesh pointer
  END FUNCTION obj_GetMeshPointer
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetMaxNNE@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-27
! summary: Get maximum number of nodes in element
!
! Returns the largest number of nodes in space in one element.
! For quadrature data, it is the largest number of quadrature points.
!
! The method reads the answer from the component `maxShape`.
! The entry depends on the rank and on `varType`.
!
! | rank   | constant or time | space or `spaceTime` |
! |--------|------------------|----------------------|
! | scalar | 1                | `maxShape(1)`        |
! | vector | 1                | `maxShape(2)`        |
! | matrix | 1                | `maxShape(3)`        |
!
! Returns:
!   ans : INTEGER(I4B) - maximum number of spatial nodes in an element
!
! See also: [[obj_Shape]]

INTERFACE
  MODULE FUNCTION obj_GetMaxNNE(obj) RESULT(ans)
    CLASS(AbstractMeshField_), INTENT(IN) :: obj
    !! mesh field
    INTEGER(I4B) :: ans
    !! maximum number of spatial nodes in an element
  END FUNCTION obj_GetMaxNNE
END INTERFACE

!----------------------------------------------------------------------------
!                                            GetSpaceVectorField_@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-27
! summary: Get the element value of a vector mesh field in space
!
! Returns the values of one element of a vector field. The field must
! have rank vector and `varType` space.
!
! The result `ans` is a two-dimensional array. The first index is the
! space component. The second index is the spatial point.
!
! The method writes `ans(1:nrow, 1:ncol)` and leaves the rest of `ans`.
! Make `ans` large enough, for example
! `ans(spaceCompo, obj%GetMaxNNE())`.
!
! If `fieldType` is constant, the method returns the one stored element
! for every `globalElement`.
!
! @note
! A debug build reports an error when the rank is not vector or
! `varType` is not space.
! @endnote
!
! See also: [[obj_GetSpaceScalarField_]]

INTERFACE
  MODULE SUBROUTINE obj_GetSpaceVectorField_( &
    obj, globalElement, ans, nrow, ncol, islocal)
    CLASS(AbstractMeshField_), INTENT(IN) :: obj
    !! abstract mesh field
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! element level value of vector mesh field
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and cols in ans
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: islocal
    !! if true, `globalElement` is a local element number.
    !! Default is false: `globalElement` is a global element number.
  END SUBROUTINE obj_GetSpaceVectorField_
END INTERFACE

!----------------------------------------------------------------------------
!                                            GetSpaceScalarField_@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-27
! summary: Get the element value of a scalar mesh field in space
!
! Returns the values of one element of a scalar field. The field must
! have rank scalar and `varType` space.
!
! The result `ans` is a one-dimensional array. It holds the value at
! each spatial node, or at each quadrature point.
!
! The method writes `ans(1:tsize)` and leaves the rest of `ans`.
! Make `ans` large enough, for example `ans(obj%GetMaxNNE())`.
!
! If `fieldType` is constant, the method returns the one stored element
! for every `globalElement`.
!
! @note
! A debug build reports an error when the rank is not scalar or
! `varType` is not space.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractMeshField/examples/GetSpaceScalarField__test_1.F90)
!
! See also: [[obj_GetSpaceVectorField_]],
! [[obj_GetConstantScalarField_]]

INTERFACE
  MODULE SUBROUTINE obj_GetSpaceScalarField_( &
    obj, globalElement, ans, tsize, islocal)
    CLASS(AbstractMeshField_), INTENT(IN) :: obj
    !! abstract mesh field
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! Global element number
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! values of the element, the method writes `ans(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `ans`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: islocal
    !! if true, `globalElement` is a local element number.
    !! Default is false: `globalElement` is a global element number.
  END SUBROUTINE obj_GetSpaceScalarField_
END INTERFACE

!----------------------------------------------------------------------------
!                                         GetConstantScalarField_@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-27
! summary: Get the element value of a constant scalar mesh field
!
! Returns the value of one element of a scalar field. The field must
! have rank scalar and `varType` constant. The result `ans` is one real
! number.
!
! If `fieldType` is constant, the method returns the one stored element
! for every `globalElement`.
!
! @note
! A debug build reports an error when the rank is not scalar or
! `varType` is not constant.
! @endnote
!
! See also: [[obj_GetSpaceScalarField_]]

INTERFACE
  MODULE SUBROUTINE obj_GetConstantScalarField_( &
    obj, globalElement, ans, islocal)
    CLASS(AbstractMeshField_), INTENT(IN) :: obj
    !! abstract mesh field
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! Global element number
    REAL(DFP), INTENT(INOUT) :: ans
    !! value of the element
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: islocal
    !! if true, `globalElement` is a local element number.
    !! Default is false: `globalElement` is a global element number.
  END SUBROUTINE obj_GetConstantScalarField_
END INTERFACE

!----------------------------------------------------------------------------
!                                                         GetRank@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-27
! summary: Get the rank of mesh field
!
! Returns the rank of the data in the field.
! The rank is scalar, vector, or matrix. Use the constants of
! `TypeFEVariableOpt` to compare it.
!
! The rank is 0 before `Initiate` and after `Deallocate`.
!
! Returns:
!   ans : INTEGER(I4B) - rank of the field

INTERFACE
  MODULE FUNCTION obj_GetRank(obj) RESULT(ans)
    CLASS(AbstractMeshField_), INTENT(IN) :: obj
    !! mesh field
    INTEGER(I4B) :: ans
    !! rank of the field
  END FUNCTION obj_GetRank
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetTotalElements@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-27
! summary: Get the total number of elements in obj
!
! Returns the number of elements that have data in the field.
! This number is `tSize`.
!
! It is 1 if `fieldType` is constant. Otherwise it is the total number
! of elements in the mesh. It is 0 before `Initiate` and after
! `Deallocate`.
!
! Returns:
!   ans : INTEGER(I4B) - number of elements with data

INTERFACE
  MODULE FUNCTION obj_GetTotalElements(obj) RESULT(ans)
    CLASS(AbstractMeshField_), INTENT(IN) :: obj
    !! mesh field
    INTEGER(I4B) :: ans
    !! total number of elements stored in obj
  END FUNCTION obj_GetTotalElements
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetVarType@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-27
! summary: Get the varType of obj
!
! Returns how the data of the field varies.
! The value is `constant`, `space`, `time` or `spaceTime`.
! Compare it with `TypeFEVariableOpt`.
!
! Returns:
!   ans : INTEGER(I4B) - constant, space, time or `spaceTime`

INTERFACE
  MODULE FUNCTION obj_GetVarType(obj) RESULT(ans)
    CLASS(AbstractMeshField_), INTENT(IN) :: obj
    !! mesh field
    INTEGER(I4B) :: ans
    !! constant, space, time or `spaceTime`
  END FUNCTION obj_GetVarType
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetDefineOn@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-27
! summary: Get the DefineOn of obj
!
! Returns where the field holds its data.
! The value is `nodal` for nodal data, or `quadrature` for data at
! quadrature points. Compare it with `TypeFEVariableOpt`.
!
! Returns:
!   ans : INTEGER(I4B) - nodal or quadrature

INTERFACE
  MODULE FUNCTION obj_GetDefineOn(obj) RESULT(ans)
    CLASS(AbstractMeshField_), INTENT(IN) :: obj
    !! mesh field
    INTEGER(I4B) :: ans
    !! nodal or quadrature
  END FUNCTION obj_GetDefineOn
END INTERFACE

!----------------------------------------------------------------------------
!                                                 IsNodalVariable@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2027-01-01
! summary: Returns true if the field is defined on the nodes
!
! Returns true if the field holds its values at the nodes.
! Returns false if it holds them at the quadrature points.
!
! The result is also false for a field that is not initiated.
!
! Returns:
!   ans : LOGICAL(LGT) - true if `defineOn` is `nodal`
!
! Examples
!
! - [test 1](|classes|AbstractMeshField/examples/IsNodalVariable_test_1.F90)
!
! See also: [[obj_IsQuadratureVariable]], [[obj_GetDefineOn]]

INTERFACE
  MODULE FUNCTION obj_IsNodalVariable(obj) RESULT(ans)
    CLASS(AbstractMeshField_), INTENT(IN) :: obj
    !! mesh field
    LOGICAL(LGT) :: ans
    !! true if the field is defined on the nodes
  END FUNCTION obj_IsNodalVariable
END INTERFACE

!----------------------------------------------------------------------------
!                                             IsQuadratureVariable@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2027-01-01
! summary: Returns true if the field is defined on the quadrature points
!
! Returns true if the field holds its values at the quadrature points.
! Returns false if it holds them at the nodes.
!
! The result is also false for a field that is not initiated.
!
! Returns:
!   ans : LOGICAL(LGT) - true if `defineOn` is `quadrature`
!
! Examples
!
! - [test 1](|classes|AbstractMeshField/examples/IsQuadratureVariable_test_1.F90)
!
! See also: [[obj_IsNodalVariable]], [[obj_GetDefineOn]]

INTERFACE
  MODULE FUNCTION obj_IsQuadratureVariable(obj) RESULT(ans)
    CLASS(AbstractMeshField_), INTENT(IN) :: obj
    !! mesh field
    LOGICAL(LGT) :: ans
    !! true if the field is defined on the quadrature points
  END FUNCTION obj_IsQuadratureVariable
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GetTotalShape@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-27
! summary: Get the total shape of obj
!
! Returns the number of entries in the shape vector of one element.
! This is the length of the vector that [[obj_Shape]] returns.
! It depends on the rank and on `varType`.
!
! | rank   | constant | space or time | `spaceTime` |
! |--------|----------|---------------|-------------|
! | scalar | 1        | 1             | 2           |
! | vector | 1        | 2             | 3           |
! | matrix | 2        | 3             | 4           |
!
! The value is 0 before `Initiate` and after `Deallocate`.
!
! Returns:
!   ans : INTEGER(I4B) - number of entries in the shape vector
!
! See also: [[obj_Shape]], [[obj_GetShape]]

INTERFACE
  MODULE FUNCTION obj_GetTotalShape(obj) RESULT(ans)
    CLASS(AbstractMeshField_), INTENT(IN) :: obj
    !! mesh field
    INTEGER(I4B) :: ans
    !! number of entries in the shape vector
  END FUNCTION obj_GetTotalShape
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetShape@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-27
! summary: Get the shape of data in an element
!
! Gets the shape of the data of one element, without allocating memory.
! It works like [[obj_Shape]], but writes the shape into `ans(1:tsize)`.
!
! If `fieldType` is constant, the field stores a single element.
! The method returns its shape for every `globalElement`.
!
! @note
! `ans` must hold at least `obj%GetTotalShape()` entries.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractMeshField/examples/Shape_test_1.F90)
!   uses `GetShape` in a vector field that varies in space
! - [test 2](|classes|AbstractMeshField/examples/Shape_test_2.F90)
!   uses `GetShape` in a constant field
!
! See also: [[obj_Shape]], [[obj_GetTotalShape]]

INTERFACE
  MODULE SUBROUTINE obj_GetShape(obj, globalElement, islocal, ans, tsize)
    CLASS(AbstractMeshField_), INTENT(IN) :: obj
    !! mesh field
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global or local element number
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! if true, then `globalElement` is a local element number
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! shape of the data in the element, in `ans(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written in `ans`
  END SUBROUTINE obj_GetShape
END INTERFACE

!----------------------------------------------------------------------------
!                                  ScalarMeshFieldGetShapeAndSize@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-31
! summary:  Get shape and size of scalar and stscalar within the element
!
! Computes the shape `s(1:tsize)` of scalar data in one element.
! The shape depends on `varType`.
!
! - constant: `s = [1]`
! - space: `s = [nns]`
! - time: `s = [nnt]`
! - `spaceTime`: `s = [nns, nnt]`
!
! A debug build reports an error when `varType` is unknown, or when a
! needed `nns` or `nnt` is missing.
!
! See also: [[AbstractMeshFieldGetShapeAndSize]]

INTERFACE
  MODULE SUBROUTINE ScalarMeshFieldGetShapeAndSize(varType, s, tsize, &
                                                   nns, nnt)
    INTEGER(I4B), INTENT(IN) :: varType
    !! constant, space, time or `spaceTime`
    INTEGER(I4B), INTENT(INOUT) :: s(4)
    !! shape of the data, in `s(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written in `s`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: nns
    !! number of nodes or quadrature points in an element
    !! needed when `varType` is space or `spaceTime`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: nnt
    !! number of nodes or quadrature points in a time element
    !! needed when `varType` is time or `spaceTime`
  END SUBROUTINE ScalarMeshFieldGetShapeAndSize
END INTERFACE

!----------------------------------------------------------------------------
!                                  VectorMeshFieldGetShapeAndSize@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-31
! summary:  Get shape and size of vector and stvector within the element
!
! Computes the shape `s(1:tsize)` of vector data in one element.
! The shape depends on `varType`.
!
! - constant: `s = [spaceCompo]`
! - space: `s = [spaceCompo, nns]`
! - time: `s = [spaceCompo, nnt]`
! - `spaceTime`: `s = [spaceCompo, nns, nnt]`
!
! A debug build reports an error when `varType` is unknown, or when
! `spaceCompo` or a needed `nns` or `nnt` is missing.
!
! See also: [[AbstractMeshFieldGetShapeAndSize]]

INTERFACE
  MODULE SUBROUTINE VectorMeshFieldGetShapeAndSize( &
    varType, s, tsize, spaceCompo, nns, nnt)
    INTEGER(I4B), INTENT(IN) :: varType
    !! constant, space, time or `spaceTime`
    INTEGER(I4B), INTENT(INOUT) :: s(4)
    !! shape of the data, in `s(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written in `s`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: spaceCompo
    !! number of space components, always needed
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: nns
    !! number of nodes or quadrature points in an element
    !! needed when `varType` is space or `spaceTime`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: nnt
    !! number of nodes or quadrature points in a time element
    !! needed when `varType` is time or `spaceTime`
  END SUBROUTINE VectorMeshFieldGetShapeAndSize
END INTERFACE

!----------------------------------------------------------------------------
!                                  TensorMeshFieldGetShapeAndSize@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-31
! summary:  Get shape and size of tensor and sttensor within the element
!
! Computes the shape `s(1:tsize)` of matrix data in one element.
! The shape depends on `varType`.
!
! - constant: `s = [dim1, dim2]`
! - space: `s = [dim1, dim2, nns]`
! - time: `s = [dim1, dim2, nnt]`
! - `spaceTime`: `s = [dim1, dim2, nns, nnt]`
!
! A debug build reports an error when `varType` is unknown, or when
! `dim1`, `dim2` or a needed `nns` or `nnt` is missing.
!
! See also: [[AbstractMeshFieldGetShapeAndSize]]

INTERFACE
  MODULE SUBROUTINE TensorMeshFieldGetShapeAndSize( &
    varType, s, tsize, dim1, dim2, nns, nnt)
    INTEGER(I4B), INTENT(IN) :: varType
    !! constant, space, time or `spaceTime`
    INTEGER(I4B), INTENT(INOUT) :: s(4)
    !! shape of the data, in `s(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written in `s`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: dim1, dim2
    !! sizes of the two dimensions, always needed
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: nns
    !! number of nodes or quadrature points in an element
    !! needed when `varType` is space or `spaceTime`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: nnt
    !! number of nodes or quadrature points in a time element
    !! needed when `varType` is time or `spaceTime`
  END SUBROUTINE TensorMeshFieldGetShapeAndSize
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetShapeAndSize@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-31
! summary:  Get shape and size of data within the element
!
! Computes the shape of the data in one element, from the rank and the
! `varType`. The shape is `s(1:tsize)`.
! This is the value of `s` that [[obj_Initiate4]] needs.
!
! The routine picks one of the rank-specific routines.
! Use `rank` scalar, vector or matrix. See the three routines below
! for the shape of each case.
!
! - Scalar: [[ScalarMeshFieldGetShapeAndSize]]
! - Vector: [[VectorMeshFieldGetShapeAndSize]]
! - Matrix: [[TensorMeshFieldGetShapeAndSize]]
!
! Pass the optional arguments that the rank and `varType` need.
! Leave out the others.
! A debug build reports an error when `rank` or `varType` is unknown,
! or when a needed argument is missing.
!
! Examples
!
! - [test 1](|classes|AbstractMeshField/examples/GetShapeAndSize_test_1.F90)
!
! See also: [[obj_Initiate4]]

INTERFACE
  MODULE SUBROUTINE AbstractMeshFieldGetShapeAndSize( &
    RANK, varType, s, tsize, spaceCompo, dim1, dim2, nns, nnt)
    INTEGER(I4B), INTENT(IN) :: RANK
    !! rank of the field: scalar, vector or matrix
    INTEGER(I4B), INTENT(IN) :: varType
    !! constant, space, time or `spaceTime`
    INTEGER(I4B), INTENT(INOUT) :: s(4)
    !! shape of the data, in `s(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written in `s`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: spaceCompo
    !! number of space components, needed when `rank` is vector
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: dim1, dim2
    !! sizes of the two dimensions, needed when `rank` is matrix
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: nns, nnt
    !! number of points in space and in time per element.
    !! Pass `nns` when `varType` is space or `spaceTime`.
    !! Pass `nnt` when `varType` is time or `spaceTime`.
  END SUBROUTINE AbstractMeshFieldGetShapeAndSize
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-02-17
! summary: Display the content
!
! Prints the message `msg` and then the state of the mesh field.
! It prints to the screen, or to the unit `unitNo` if present.
!
! If `obj` is not initiated, it prints `msg` and `isInit` and nothing else.
! Otherwise it prints these items.
!
! 1. `name`, `fieldType`, `engine` and `tSize`.
! 2. `defineOn`, `rank`, `varType` and `totalShape`.
! 3. For `val`, `indxVal`, `ss` and `indxShape`: whether the array
!    exists, and its size.
! 4. Whether the mesh pointer points to a mesh.
!
! @note
! A debug build also prints the entries of `val`, `indxVal`, `ss` and
! `indxShape`.
! @endnote
!
! Changes:
!   - 2026-12-17: the binding is overridable, so a child class can show
!     its own data
!
! Examples
!
! - [test 1](|classes|AbstractMeshField/examples/Display_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitNo)
    CLASS(AbstractMeshField_), INTENT(INOUT) :: obj
    !! mesh field
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before the content
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit number of the output; default is the screen
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                         IMPORT@HDFMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-02-17
! summary: Import from hdf5file
!
! Reads a mesh field from a group of an HDF5 file.
! The file must be open with read permission.
! It must hold the datasets that [[obj_Export]] writes.
!
! The method first deallocates `obj` with its `DEALLOCATE` binding.
! Then it reads these datasets.
!
! - `BoolR0/isInit`: optional, the default is true.
! - `StringR0/fieldType`: a string, for example `NORMAL`.
! - `IntR0/tSize`, `IntR0/defineOn`, `IntR0/rank`, `IntR0/varType` and
!   `IntR0/totalShape`.
! - `StringR0/name` and `StringR0/engine`.
! - `IntR1/maxShape`.
! - `IntR1/ss`, `IntR1/indxShape`, `IntR1/indxVal` and `RealR1/val`:
!   the method reads each one when the file has it.
!
! @note
! The HDF5 file does not store the mesh. Pass `mesh` to connect the
! field to its mesh. Without `mesh`, the mesh pointer of `obj` stays
! not associated. Then methods that need the mesh do not work, for
! example `Get` on a field whose `fieldType` is normal.
! @endnote
!
! A debug build also checks the file. It reports an error when the file
! is not open, has no read permission, or lacks a required dataset.
! If `mesh` is present and `fieldType` is not constant, it checks that
! `tSize` equals `mesh%GetTotalElements()`.
!
! Changes:
!   - 2026-12-18: Reads `fieldType` from `StringR0`, not `IntR0`. A file
!     written before this change cannot be imported (#1490).
!   - 2026-12-23: The binding is no longer `NON_OVERRIDABLE`. A child
!     that overrides `DEALLOCATE` can override `IMPORT` too, so that the
!     import keeps the data of the child, see [[RayleighDamping_]]
!     (#1957).
!
! Examples
!
! - [test 1](|classes|AbstractMeshField/examples/Import_test_1.F90)
!   exports a space scalar field, imports it, and compares the values
! - [test 2](|classes|AbstractMeshField/examples/Export_test_2.F90)
!   exports and imports a constant field
!
! See also: [[obj_Export]]

INTERFACE
  MODULE SUBROUTINE obj_Import(obj, hdf5, group, mesh)
    CLASS(AbstractMeshField_), INTENT(INOUT) :: obj
    !! mesh field, deallocated and then filled from the file
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file, open with read permission
    CHARACTER(*), INTENT(IN) :: group
    !! name of the group that holds the mesh field
    CLASS(AbstractMesh_), TARGET, OPTIONAL, INTENT(IN) :: mesh
    !! mesh of the field; `obj` keeps a pointer to it
  END SUBROUTINE obj_Import
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Export@HDFMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-02-17
! summary: Export to hdf5file
!
! Writes the mesh field into a group of an HDF5 file.
!
! The file must be open with write permission. Use the mode `"NEW"`,
! `"WRITE"` or `"OVERWRITE"`.
!
! The routine writes these datasets inside `group`:
!
! - `BoolR0/isInit`
! - `IntR0/tSize`, `IntR0/defineOn`, `IntR0/rank`, `IntR0/varType`,
!   `IntR0/totalShape`
! - `StringR0/fieldType` (for example `NORMAL`), `StringR0/name`,
!   `StringR0/engine`
! - `IntR1/maxShape`
! - `IntR1/ss`, `IntR1/indxShape`, `IntR1/indxVal`, `RealR1/val`
!
! The routine skips the last four datasets when the data does not exist.
!
! An extension of the class can override `Export`. It calls this routine
! first and then writes its own datasets in `group`.
!
! Changes:
!   - 2026-12-18: `fieldType` is written to `StringR0`, not `IntR0`
!     (#1490).
!   - 2026-12-23: the binding can be overridden (#1968).
!
! Examples
!
! - [test 1](|classes|AbstractMeshField/examples/Export_test_1.F90)
! - [test 2](|classes|AbstractMeshField/examples/Export_test_2.F90)
!   the place of `fieldType`
!
! See also: [[obj_Import]]

INTERFACE
  MODULE SUBROUTINE obj_Export(obj, hdf5, group)
    CLASS(AbstractMeshField_), INTENT(INOUT) :: obj
    !! mesh field to export
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file, open with write permission
    CHARACTER(*), INTENT(IN) :: group
    !! name of the group that receives the datasets
  END SUBROUTINE obj_Export
END INTERFACE

!----------------------------------------------------------------------------
!                                                      WriteData@VTKMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-02-17
! summary: Export to vtk file
!
! Writes the mesh field to a VTK PolyData file (`.vtp`).
!
! The routine writes scalar, vector and matrix fields. For any other
! rank it writes nothing. A vector field gets `spaceCompo` components
! per point. A matrix field of shape `[dim1, dim2, n]` gets
! `dim1 * dim2` components per point, in the order of the stored
! values (column-major: the first column of the matrix first).
!
! `nodeCoordField` holds the coordinates of the points where the data of
! `obj` lives. These can be the interpolation points or the quadrature
! points of the mesh field. It must have the same number of elements as
! `obj`.
!
! @note
! `nodeCoordField` must be a vector mesh field of space type. Each
! element holds three components per point.
! @endnote
!
! The number of elements is taken from the fields, not from the mesh,
! so a field imported without a mesh can be written. A constant field
! stores one element only and cannot be written; a debug build raises
! an error for it.
!
! Changes:
!   - 2026-12-18: A vector field uses its stored elements, not the
!     cells of the mesh, and is checked in a debug build (#1487).
!   - 2026-12-18: A matrix field is written at the points of
!     `nodeCoordField` with `dim1 * dim2` components; before, it wrote
!     its values as the points (#1484).
!
! Examples
!
! - [test 1](|classes|AbstractMeshField/examples/WriteData_test_1.F90)
!   with interpolation points and with quadrature points
! - [test 2](|classes|AbstractMeshField/examples/WriteData_test_2.F90)
!   a vector field without a mesh, and a constant field
! - [test 3](|classes|AbstractMeshField/examples/WriteData_test_3.F90)
!   a matrix field

INTERFACE
  MODULE SUBROUTINE obj_WriteData_vtk(obj, nodeCoordField, filename)
    CLASS(AbstractMeshField_), INTENT(INOUT) :: obj
    !! mesh field to write
    CLASS(AbstractMeshField_), INTENT(INOUT) :: nodeCoordField
    !! vector mesh field with the coordinates of the points
    CHARACTER(*), INTENT(IN) :: filename
    !! name of the VTK PolyData file
  END SUBROUTINE obj_WriteData_vtk
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-02-17
! summary: Set values in AbstractMeshField_ from FEVariable
!
! Sets the values of one element from an `FEVariable_`.
!
! Fill the element first with an `Insert` method. The size of the data
! must not change.
!
! If the mesh field is of constant type, it stores one value for the
! whole mesh. In that case the routine ignores `globalElement`.
!
! Examples
!
! - [test 1](|classes|AbstractMeshField/examples/Set_test_1.F90)
!   with one element and with all elements
!
! See also: [[obj_Set4]], [[obj_Insert1]]

INTERFACE
  MODULE SUBROUTINE obj_Set1(obj, globalElement, islocal, fevar)
    CLASS(AbstractMeshField_), INTENT(INOUT) :: obj
    !! mesh field
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! element number, global or local according to `islocal`
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! if true, `globalElement` is a local element number
    TYPE(FEVariable_), INTENT(IN) :: fevar
    !! values to store in the element
  END SUBROUTINE obj_Set1
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-02-17
! summary: Set values in AbstractMeshField_
!
! Sets the values of all elements from a `UserFunction_`.
!
! Fill the mesh field first with an `Insert` method.
!
! If the mesh field is of constant type, the routine takes the value
! from `func` and stores it once. `times` is not used in this case.
!
! Otherwise, for each element the routine does these steps:
!
! 1. It gets the coordinates of the element nodes from the mesh.
! 2. It evaluates `func` at these coordinates.
! 3. It stores the result in the element.
!
! `func` gets the three coordinates (x, y, z) of each point, also in
! 1D and 2D; a space-time function gets the time last, (x, y, z, t).
! So a space-time function has `numArgs = 4`.
!
! Changes:
!   - 2026-12-18: Passes 3 coordinate rows to `func`, not `nsd`, as
!     the other Insert and Set methods do (#1486).
!
! Examples
!
! - [test 3](|classes|AbstractMeshField/examples/Initiate_test_3.F90)
!   calls `Set(func)` after `Initiate`
! - [test 3](|classes|AbstractMeshField/examples/Insert_test_3.F90)
!   a space-time function in 2D
!
! See also: [[obj_Set5]], [[obj_Insert2]]

INTERFACE
  MODULE SUBROUTINE obj_Set2(obj, func, times)
    CLASS(AbstractMeshField_), INTENT(INOUT) :: obj
    !! mesh field
    CLASS(UserFunction_), INTENT(INOUT) :: func
    !! user function that gives the values
    REAL(DFP), OPTIONAL, INTENT(IN) :: times(:)
    !! times at which to evaluate `func`, for the variable types
    !! `Time` and `SpaceTime`
  END SUBROUTINE obj_Set2
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-02-17
! summary: Set values in AbstractMeshField_ by AbstractMaterial
!
! Sets the values of all elements from a user function of a material.
!
! The routine takes the user function called `name` from `material`.
! Then it sets the values as [[obj_Set2]] does.
!
! Examples
!
! - [test 5](|classes|AbstractMeshField/examples/Initiate_test_5.F90)
!   calls `Set(material, name)` after `Initiate`
!
! See also: [[obj_Set2]], [[obj_Insert3]]

INTERFACE
  MODULE SUBROUTINE obj_Set3(obj, material, name, times)
    CLASS(AbstractMeshField_), INTENT(INOUT) :: obj
    !! mesh field
    CLASS(AbstractMaterial_), INTENT(INOUT) :: material
    !! material that holds the user function
    CHARACTER(*), INTENT(IN) :: name
    !! name of the user function in `material`
    REAL(DFP), OPTIONAL, INTENT(IN) :: times(:)
    !! times at which to evaluate the function, for the variable types
    !! `Time` and `SpaceTime`
  END SUBROUTINE obj_Set3
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-02-17
! summary: Set values in AbstractMeshField_ using FeVariable
!
! Sets the same `FEVariable_` in all elements of the mesh field.
!
! Fill the mesh field first with an `Insert` method. A constant mesh
! field has one value. The routine sets that value.
!
! Examples
!
! - [test 1](|classes|AbstractMeshField/examples/Set_test_1.F90)
!
! See also: [[obj_Set1]], [[obj_Insert4]]

INTERFACE
  MODULE SUBROUTINE obj_Set4(obj, fevar)
    CLASS(AbstractMeshField_), INTENT(INOUT) :: obj
    !! mesh field
    TYPE(FEVariable_), INTENT(IN) :: fevar
    !! values to store in every element
  END SUBROUTINE obj_Set4
END INTERFACE

!----------------------------------------------------------------------------
!                                                              Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-02-17
! summary: Set values in AbstractMeshField_ by UserFunction
!
! Sets the values of one element from a `UserFunction_`.
!
! Fill the element first with an `Insert` method.
!
! The routine evaluates `func` at the coordinates of the element nodes.
! It stores the result in the element. See [[obj_Set2]] for all elements.
!
! If the mesh field is of constant type, the routine takes the value
! from `func` and stores it once. `globalElement` and `times` are not
! used in this case.
!
! `func` gets the three coordinates (x, y, z) of each point, also in
! 1D and 2D; a space-time function gets the time last, (x, y, z, t).
! So a space-time function has `numArgs = 4`.
!
! Changes:
!   - 2026-12-18: Passes 3 coordinate rows to `func`, not `nsd`, as
!     the other Insert and Set methods do (#1486).
!
! Examples
!
! - [test 2](|classes|AbstractMeshField/examples/Set_test_2.F90)
!   with one element and with all elements
! - [test 3](|classes|AbstractMeshField/examples/Insert_test_3.F90)
!   a space-time function in 2D
!
! See also: [[obj_Set2]], [[obj_Insert5]]

INTERFACE
  MODULE SUBROUTINE obj_Set5(obj, func, globalElement, islocal, times)
    CLASS(AbstractMeshField_), INTENT(INOUT) :: obj
    !! mesh field
    CLASS(UserFunction_), INTENT(INOUT) :: func
    !! user function that gives the values
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! element number, global or local according to `islocal`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: islocal
    !! if true, `globalElement` is a local element number.
    !! Default is false: `globalElement` is a global element number.
    REAL(DFP), OPTIONAL, INTENT(IN) :: times(:)
    !! times at which to evaluate `func`, for the variable types
    !! `Time` and `SpaceTime`
  END SUBROUTINE obj_Set5
END INTERFACE

!----------------------------------------------------------------------------
!                                                              Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-08-13
! summary: Set AbstractMeshField_ using AbstractMaterial and medium
!
! Sets the values of all elements from the user functions of a list of
! materials.
!
! The routine does these steps:
!
! 1. It takes the user function called `name` from each entry of
!    `material`.
! 2. It sets the values with these functions, as [[obj_Set7]] does.
!
! Examples
!
! - [test 4](|classes|AbstractMeshField/examples/Set_test_4.F90)
!
! See also: [[obj_Set7]], [[obj_Insert6]]

INTERFACE
  MODULE SUBROUTINE obj_Set6(obj, medium, material, name, times)
    CLASS(AbstractMeshField_), INTENT(INOUT) :: obj
    !! mesh field
    INTEGER(I4B), INTENT(IN) :: medium
    !! medium number
    CLASS(AbstractMaterialPointer_), INTENT(INOUT) :: material(:)
    !! materials, one per material number of the medium
    CHARACTER(*), INTENT(IN) :: name
    !! name of the user function in each material
    REAL(DFP), OPTIONAL, INTENT(IN) :: times(:)
    !! times at which to evaluate the functions, for the variable
    !! types `Time` and `SpaceTime`
  END SUBROUTINE obj_Set6
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-08-13
! summary: Set AbstractMeshField_ using user functions and medium
!
! Sets the values of all elements from a list of user functions.
!
! The mesh must hold the material number of each element for `medium`.
! For each element, the routine does these steps:
!
! 1. It reads the material number of the element for `medium`.
! 2. It picks the entry of `func` with this index.
! 3. It sets the element with this function, as [[obj_Set5]] does.
!
! @note
! Every entry of `func` must point to a user function. The material
! number of each element must lie between 1 and `SIZE(func)`.
! @endnote
!
! Examples
!
! - [test 3](|classes|AbstractMeshField/examples/Set_test_3.F90)
!
! See also: [[obj_Set6]], [[obj_Insert7]]

INTERFACE
  MODULE SUBROUTINE obj_Set7(obj, medium, func, times)
    CLASS(AbstractMeshField_), INTENT(INOUT) :: obj
    !! mesh field
    INTEGER(I4B), INTENT(IN) :: medium
    !! medium number
    CLASS(UserFunctionPointer_), INTENT(INOUT) :: func(:)
    !! user functions, indexed by the material number
    REAL(DFP), OPTIONAL, INTENT(IN) :: times(:)
    !! times at which to evaluate the functions, for the variable
    !! types `Time` and `SpaceTime`
  END SUBROUTINE obj_Set7
END INTERFACE

!----------------------------------------------------------------------------
!                                                              Set@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-19
! summary: Set one row per material property from the materials
!
! Fills a field built by [[obj_Initiate8]] with the same `medium`,
! `material` and `propNames`. Row `k` of the block of an element holds
! the property `propNames(k)` of its material. A scalar field (`rank`
! scalar in [[obj_Initiate8]]) holds the one property in its block.
!
! - A block with one column gets the values at the origin. The method
!   evaluates them once per material.
! - Otherwise it evaluates the functions at the nodes of the element
!   (nodal field) or at the points of `quadField` (quadrature field).
!
! A function of space gets the arguments (x, y, z), and t = 0 if it
! takes four arguments. Call this method again to refill the field, for
! example after the properties change.
!
! The method reads `quadField` only for the blocks with more than one
! column of a quadrature field, as [[obj_Initiate8]] does. So it accepts
! the same `quadField` as [[obj_Initiate8]]: if no property varies in
! space, `quadField` can be absent or not initiated.
!
! @note
! A debug build checks the functions and the rows and columns of every
! block; a release build does not.
! @endnote
!
! Changes:
!
!   - 2027-01-02: The blocks of `obj` give the size of the work arrays.
!     Before, the method called `GetMaxNNE` of a present `quadField`,
!     and stopped in a debug build if it was not initiated (#1993).
!
! Examples
!
! - [test 5](|classes|AbstractMeshField/examples/Set_test_5.F90)
! - [test 6](|classes|AbstractMeshField/examples/Set_test_6.F90)
!   a `quadField` that is not initiated, constant properties
! - [test 8](|classes|AbstractMeshField/examples/Initiate_test_8.F90)
!
! See also: [[obj_Initiate8]], [[obj_Set6]]

INTERFACE
  MODULE SUBROUTINE obj_Set8(obj, medium, material, propNames, quadField)
    CLASS(AbstractMeshField_), INTENT(INOUT) :: obj
    !! mesh field, after `Initiate8`
    INTEGER(I4B), INTENT(IN) :: medium
    !! medium of the mesh with the material of every element
    CLASS(AbstractMaterialPointer_), INTENT(INOUT) :: material(:)
    !! materials, indexed by the material number
    TYPE(String), INTENT(IN) :: propNames(:)
    !! names of the material properties, one row each
    CLASS(AbstractMeshField_), OPTIONAL, INTENT(INOUT) :: quadField
    !! coordinates of the quadrature points, for a quadrature field
  END SUBROUTINE obj_Set8
END INTERFACE

!----------------------------------------------------------------------------
!                                                      CopyValue@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Copy the values of another field with the same blocks
!
! Copies the values of `obj2` into `obj`. The name, engine, mesh and
! shapes of `obj` do not change. It allocates nothing, so the copy is
! cheap.
!
! A typical use is a quantity stored on two time levels. A commit copies
! the current values into the committed values. A revert does the
! opposite.
!
! @note
! `obj` and `obj2` must have the same blocks. Same blocks means the same
! number of elements and the same data shape in each element. For a full
! copy of another field, use `Initiate(obj2=...)`.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractMeshField/examples/CopyValue_test_1.F90)
!
! See also: [[obj_Initiate1]], [[obj_Set1]]

INTERFACE
  MODULE SUBROUTINE obj_CopyValue(obj, obj2)
    CLASS(AbstractMeshField_), INTENT(INOUT) :: obj
    !! mesh field to copy into
    CLASS(AbstractMeshField_), INTENT(IN) :: obj2
    !! mesh field to copy from, with the same blocks as `obj`
  END SUBROUTINE obj_CopyValue
END INTERFACE

!----------------------------------------------------------------------------
!                                                SetElementValue@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-01
! summary: Copy a rank-2 array into the values of an element
!
! The counterpart of [[obj_GetElementValue_1]]. The array
! `val(1:nrow, 1:ncol)` holds the data of the element in the same layout.
! Here `nrow` is the first entry of the shape of the element, and `ncol`
! the product of the other entries. The method reads `val(1:nrow, 1:ncol)`,
! and `val` can be larger than the block.
!
! The block of the element must exist (from `Insert` or [[obj_Initiate7]]).
! The method changes its values and keeps its shape and its place.
!
! Changes:
!   - 2026-12-23: the specific procedure is `obj_SetElementValue1` of the
!     generic `SetElementValue`, see [[obj_SetElementValue2]] (#1968)
!
! Examples
!
! - [test 1](|classes|MeshField/examples/SetElementValue_test_1.F90)
!
! See also: [[obj_GetElementValue_1]], [[obj_SetElementValue2]],
! [[obj_Set1]]

INTERFACE
  MODULE SUBROUTINE obj_SetElementValue1(obj, globalElement, islocal, val)
    CLASS(AbstractMeshField_), INTENT(INOUT) :: obj
    !! mesh field
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! element number, local if `islocal` is true
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: islocal
    !! if true, `globalElement` is a local element number
    REAL(DFP), INTENT(IN) :: val(:, :)
    !! values of the element in `val(1:nrow, 1:ncol)`
  END SUBROUTINE obj_SetElementValue1
END INTERFACE

!----------------------------------------------------------------------------
!                                                SetElementValue@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Copy a rank-3 array into the values of all or listed elements
!
! The counterpart of [[obj_GetElementValue_2]]. The array `val(:, :, k)`
! holds the data of element `k`, as [[obj_SetElementValue1]] reads it for
! one element. The method reads `val(1:nr, 1:nc, k)`. Here `nr` is the
! first entry of the shape of the element, and `nc` the product of the
! other entries. It ignores the rest of `val(:, :, k)`, so the padded
! array of [[obj_GetElementValue_2]] can come back unchanged.
!
! The method sets these elements.
!
! - If `globalElement` is present, element `k` is `globalElement(k)`.
!   The numbers are local if `islocal` is true.
! - Otherwise element `k` is the local element `k`, for all elements of
!   the field. A constant field has one block.
!
! The blocks must exist (from `Insert` or [[obj_Initiate7]]). The method
! changes their values and keeps their shapes and their places.
!
! @note
! A debug build checks that `val` is large enough and that the listed
! elements are in range. A release build does not check.
! @endnote
!
! Examples
!
! - [test 2](|classes|MeshField/examples/SetElementValue_test_2.F90)
!
! See also: [[obj_SetElementValue1]], [[obj_GetElementValue_2]]

INTERFACE
  MODULE SUBROUTINE obj_SetElementValue2(obj, val, globalElement, islocal)
    CLASS(AbstractMeshField_), INTENT(INOUT) :: obj
    !! mesh field
    REAL(DFP), INTENT(IN) :: val(:, :, :)
    !! values of element `k` in `val(:, :, k)`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: globalElement(:)
    !! element numbers, local if `islocal` is true; all elements if absent
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: islocal
    !! if true, `globalElement` holds local element numbers
  END SUBROUTINE obj_SetElementValue2
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Insert@InsertMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-14
! summary: Insert values in AbstractMeshField_
!
! Inserts the values of `fevar` into one element of the mesh field.
! The data size may differ from element to element.
! It must not exceed the maximum shape given in `Initiate`.
!
! If `fieldType` is constant, the values go to element 1.
! In that case it does not use `globalElement`.
!
! @note
! Each element starts where the previous one ends. Insert the elements
! in increasing local element number, starting from 1.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractMeshField/examples/Initiate_test_1.F90)
! - [test 2](|classes|AbstractMeshField/examples/Initiate_test_2.F90)
!
! See also: [[obj_Set1]], [[obj_Get]]

INTERFACE
  MODULE SUBROUTINE obj_Insert1(obj, globalElement, islocal, fevar)
    CLASS(AbstractMeshField_), INTENT(INOUT) :: obj
    !! mesh field
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! element number, global or local, see `islocal`
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! if true, `globalElement` is a local element number
    TYPE(FEVariable_), INTENT(IN) :: fevar
    !! values to insert
  END SUBROUTINE obj_Insert1
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Insert@InsertMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-02-17
! summary: Insert values in AbstractMeshField_
!
! Inserts the values of a user function into all elements.
!
! If `fieldType` is constant, it evaluates the function once.
! The result goes to element 1.
!
! Otherwise, for each element in turn, this routine does the following.
!
! 1. It reads the nodal coordinates of the element.
! 2. It evaluates `func` at these coordinates.
! 3. It inserts the result, see [[obj_Insert1]].
!
! `func` gets the three coordinates (x, y, z) of each point, also in
! 1D and 2D; a space-time function gets the time last, (x, y, z, t).
! So a space-time function has `numArgs = 4`.
!
! Changes:
!   - 2026-12-18: Passes 3 coordinate rows to `func`, not `nsd`, as
!     the other Insert and Set methods do (#1486).
!
! Examples
!
! - [test 3](|classes|AbstractMeshField/examples/Initiate_test_3.F90)
! - [test 3](|classes|AbstractMeshField/examples/Insert_test_3.F90)
!   a space-time function in 2D
!
! See also: [[obj_Insert5]], [[obj_Set2]]

INTERFACE
  MODULE SUBROUTINE obj_Insert2(obj, func, times)
    CLASS(AbstractMeshField_), INTENT(INOUT) :: obj
    !! mesh field
    CLASS(UserFunction_), INTENT(INOUT) :: func
    !! user function
    REAL(DFP), OPTIONAL, INTENT(IN) :: times(:)
    !! time vector, used when the variable type is `Time` or `SpaceTime`
  END SUBROUTINE obj_Insert2
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Insert@InsertMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-02-17
! summary: Insert values in AbstractMeshField_ by AbstractMaterial
!
! Inserts the values of a material property into all elements.
!
! 1. It looks up the user function stored in `material` under `name`.
! 2. It inserts the values of that function, see [[obj_Insert2]].
!
! Examples
!
! - [test 5](|classes|AbstractMeshField/examples/Initiate_test_5.F90)
!
! See also: [[obj_Insert2]], [[obj_Set3]]

INTERFACE
  MODULE SUBROUTINE obj_Insert3(obj, material, name, times)
    CLASS(AbstractMeshField_), INTENT(INOUT) :: obj
    !! mesh field
    CLASS(AbstractMaterial_), INTENT(INOUT) :: material
    !! material that holds the user function
    CHARACTER(*), INTENT(IN) :: name
    !! name of the material property in `material`
    REAL(DFP), OPTIONAL, INTENT(IN) :: times(:)
    !! time vector, used when the variable type is `Time` or `SpaceTime`
  END SUBROUTINE obj_Insert3
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Insert@InsertMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-02-17
! summary: Insert values in AbstractMeshField_
!
! Inserts the same `fevar` into every element.
!
! If `fieldType` is constant, it fills element 1 and nothing else.
!
! Examples
!
! - [test 1](|classes|AbstractMeshField/examples/Set_test_1.F90)
!
! See also: [[obj_Insert1]], [[obj_Set4]]

INTERFACE
  MODULE SUBROUTINE obj_Insert4(obj, fevar)
    CLASS(AbstractMeshField_), INTENT(INOUT) :: obj
    !! mesh field
    TYPE(FEVariable_), INTENT(IN) :: fevar
    !! values to insert in each element
  END SUBROUTINE obj_Insert4
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Insert@InsertMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-08-18
! summary: Insert values in AbstractMeshField from userFunction
!
! Inserts the values of a user function into one element.
! This is like [[obj_Insert2]], but for a single element.
!
! If `fieldType` is constant, it evaluates the function once.
! The result goes to element 1.
!
! Otherwise, this routine evaluates `func` at the nodal coordinates of
! the element. It then inserts the result, see [[obj_Insert1]].
! `func` gets the three coordinates (x, y, z) of each point, also in
! 1D and 2D; a space-time function gets the time last, (x, y, z, t).
! So a space-time function has `numArgs = 4`.
!
! If `islocal` is absent, `globalElement` is a global element number.
!
! @note
! Insert the elements in increasing local element number, starting
! from 1.
! @endnote
!
! Examples
!
! - [test 2](|classes|AbstractMeshField/examples/Set_test_2.F90)
! - [test 3](|classes|AbstractMeshField/examples/Insert_test_3.F90)
!   a space-time function in 2D
!
! See also: [[obj_Insert2]], [[obj_Set5]]

INTERFACE
  MODULE SUBROUTINE obj_Insert5(obj, func, globalElement, islocal, times)
    CLASS(AbstractMeshField_), INTENT(INOUT) :: obj
    !! mesh field
    CLASS(UserFunction_), INTENT(INOUT) :: func
    !! user function
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! element number, global or local, see `islocal`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: islocal
    !! if true, `globalElement` is a local element number.
    !! Default is false: `globalElement` is a global element number.
    REAL(DFP), OPTIONAL, INTENT(IN) :: times(:)
    !! time vector, used when the variable type is `Time` or `SpaceTime`
  END SUBROUTINE obj_Insert5
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Insert@InsertMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-08-13
! summary: Insert AbstractMeshField_ using AbstractMaterial and medium
!
! Inserts material properties into all elements, by medium.
!
! 1. For each entry of `material`, it looks up the user function
!    stored under `name`.
! 2. It inserts the values of these functions, see [[obj_Insert7]].
!
! Examples
!
! - [test 4](|classes|AbstractMeshField/examples/Set_test_4.F90)
!
! See also: [[obj_Insert7]], [[obj_Set6]]

INTERFACE
  MODULE SUBROUTINE obj_Insert6(obj, medium, material, name, times)
    CLASS(AbstractMeshField_), INTENT(INOUT) :: obj
    !! mesh field
    INTEGER(I4B), INTENT(IN) :: medium
    !! medium number
    CLASS(AbstractMaterialPointer_), INTENT(INOUT) :: material(:)
    !! materials, indexed by the material number of an element
    CHARACTER(*), INTENT(IN) :: name
    !! name of the material property in each material
    REAL(DFP), OPTIONAL, INTENT(IN) :: times(:)
    !! time vector, used when the variable type is `Time` or `SpaceTime`
  END SUBROUTINE obj_Insert6
END INTERFACE

!----------------------------------------------------------------------------
!                                                        Insert@InsertMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-08-13
! summary: Insert AbstractMeshField_ using user functions and medium
!
! Inserts the values of user functions into all elements, by medium.
!
! For each element in turn, this routine does the following.
!
! 1. It reads the material number of the element for `medium`.
! 2. It picks `func(n)`, where `n` is that material number.
! 3. It inserts the values of that function, see [[obj_Insert5]].
!
! The mesh must hold material information for `medium`.
!
! Examples
!
! - [test 3](|classes|AbstractMeshField/examples/Set_test_3.F90)
!
! See also: [[obj_Insert6]], [[obj_Set7]]

INTERFACE
  MODULE SUBROUTINE obj_Insert7(obj, medium, func, times)
    CLASS(AbstractMeshField_), INTENT(INOUT) :: obj
    !! mesh field
    INTEGER(I4B), INTENT(IN) :: medium
    !! medium number
    CLASS(UserFunctionPointer_), INTENT(INOUT) :: func(:)
    !! user functions, indexed by the material number of an element
    REAL(DFP), OPTIONAL, INTENT(IN) :: times(:)
    !! time vector, used when the variable type is `Time` or `SpaceTime`
  END SUBROUTINE obj_Insert7
END INTERFACE

!----------------------------------------------------------------------------
!                                                        Insert@InsertMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-08-13
! summary: Insert AbstractMeshField_ using user functions and quadField
!
! Inserts the values of user functions at quadrature points into all
! elements, by medium.
!
! For each element in turn, this routine does the following.
!
! 1. It reads the material number of the element for `medium`.
! 2. It picks `func(n)`, where `n` is that material number.
! 3. It evaluates that function at the quadrature points of the element
!    stored in `quadField`, and inserts the result, see [[obj_Insert9]].
!
! The mesh must hold material information for `medium`.
!
! Examples
!
! - [test 1](|classes|AbstractMeshField/examples/Insert_test_1.F90)
!
! See also: [[obj_Insert9]], [[obj_Insert7]]

INTERFACE
  MODULE SUBROUTINE obj_Insert8(obj, quadField, medium, func, times)
    CLASS(AbstractMeshField_), INTENT(INOUT) :: obj
    !! mesh field
    CLASS(AbstractMeshField_), INTENT(INOUT) :: quadField
    !! vector mesh field that holds the quadrature points
    INTEGER(I4B), INTENT(IN) :: medium
    !! medium number
    CLASS(UserFunctionPointer_), INTENT(INOUT) :: func(:)
    !! user functions, indexed by the material number of an element
    REAL(DFP), OPTIONAL, INTENT(IN) :: times(:)
    !! time vector, used when the variable type is `Time` or `SpaceTime`
  END SUBROUTINE obj_Insert8
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Insert@InsertMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-08-18
! summary: Insert values in an element from userFunction at quad points
!
! Inserts the values of a user function at quadrature points into one
! element.
! This is like [[obj_Insert5]], but `func` uses the quadrature points
! in `quadField` instead of the nodal coordinates.
!
! If `fieldType` is constant, it evaluates the function once.
! The result goes to element 1.
!
! Otherwise, this routine reads the quadrature points of the element
! from `quadField`. It evaluates `func` there and inserts the result,
! see [[obj_Insert1]].
! `func` gets the three coordinates (x, y, z) of each point, also in
! 1D and 2D; a space-time function gets the time last, (x, y, z, t).
! So a space-time function has `numArgs = 4`.
!
! If `islocal` is absent, `globalElement` is a global element number.
!
! @note
! Insert the elements in increasing local element number, starting
! from 1.
! @endnote
!
! Changes:
!   - 2026-12-18: Converts `globalElement` to a local number first, so
!     an absent `islocal` is not passed to a required argument (#1483).
!
! Examples
!
! - [test 4](|classes|AbstractMeshField/examples/Initiate_test_4.F90)
! - [test 6](|classes|AbstractMeshField/examples/Initiate_test_6.F90)
! - [test 2](|classes|AbstractMeshField/examples/Insert_test_2.F90)
!   global element numbers, `islocal` absent
! - [test 3](|classes|AbstractMeshField/examples/Insert_test_3.F90)
!   a space-time function in 2D
!
! See also: [[obj_Initiate6]], [[obj_Insert8]]

INTERFACE
  MODULE SUBROUTINE obj_Insert9(obj, quadField, func, globalElement, &
                                islocal, times)
    CLASS(AbstractMeshField_), INTENT(INOUT) :: obj
    !! mesh field
    CLASS(AbstractMeshField_), INTENT(INOUT) :: quadField
    !! vector mesh field that holds the quadrature points
    CLASS(UserFunction_), INTENT(INOUT) :: func
    !! user function
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! element number, global or local, see `islocal`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: islocal
    !! if true, `globalElement` is a local element number.
    !! Default is false: `globalElement` is a global element number.
    REAL(DFP), OPTIONAL, INTENT(IN) :: times(:)
    !! time vector, used when the variable type is `Time` or `SpaceTime`
  END SUBROUTINE obj_Insert9
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Add@AddMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-02-17
! summary: Add values to AbstractMeshField_
!
! Adds `scale * fevar` to the values of one element.
! Use it to update a mesh field that is already filled.
!
! If `fieldType` is constant, it updates the values of element 1.
! In that case it does not use `globalElement`.
!
! @note
! Fill the element with an `Insert` method first.
! `fevar` must have the same size as the data of the element.
! A debug build raises an error and returns without a change otherwise.
! @endnote
!
! Formula:
!
! $$\mathbf{v}_e \leftarrow \mathbf{v}_e + \alpha \, \mathbf{f}$$
!
! where \(\mathbf{v}_e\) is the data of element e, \(\alpha\) is `scale`,
! and \(\mathbf{f}\) is `fevar%val`.
!
! Changes:
!   - 2026-12-18: A wrong size of `fevar` returns after the debug error
!     instead of reading past its end (#1485).
!
! Examples
!
! - [test 1](|classes|AbstractMeshField/examples/Add_test_1.F90)
! - [test 2](|classes|AbstractMeshField/examples/Add_test_2.F90)
! - [test 3](|classes|AbstractMeshField/examples/Add_test_3.F90)
!   `fevar` of the wrong size
!
! See also: [[obj_Add2]], [[obj_Set1]]

INTERFACE
  MODULE SUBROUTINE obj_Add1(obj, globalElement, islocal, scale, fevar)
    CLASS(AbstractMeshField_), INTENT(INOUT) :: obj
    !! mesh field
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! element number, global or local, see `islocal`
    LOGICAL(LGT), INTENT(IN) :: islocal
    !! if true, `globalElement` is a local element number
    REAL(DFP), INTENT(IN) :: scale
    !! factor that multiplies `fevar`
    TYPE(FEVariable_), INTENT(IN) :: fevar
    !! values to add
  END SUBROUTINE obj_Add1
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Add@AddMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-02-17
! summary: Add values to AbstractMeshField_
!
! Adds `scale * fevar` to the values of every element of the mesh.
! The result is the same as calling [[obj_Add1]] once for each element.
!
! @note
! Fill the elements with an `Insert` method first.
! `fevar` must have the same size as the data of one element.
! A debug build raises an error and returns without a change otherwise.
! @endnote
!
! Formula:
!
! $$\mathbf{v}_e \leftarrow \mathbf{v}_e + \alpha \, \mathbf{f}
!   \quad \forall e$$
!
! where \(\mathbf{v}_e\) is the data of element e, \(\alpha\) is `scale`,
! and \(\mathbf{f}\) is `fevar%val`.
!
! Changes:
!   - 2026-12-18: A wrong size of `fevar` returns after the debug error
!     instead of reading past its end (#1485).
!
! Examples
!
! - [test 1](|classes|AbstractMeshField/examples/Add_test_1.F90)
! - [test 2](|classes|AbstractMeshField/examples/Add_test_2.F90)
! - [test 3](|classes|AbstractMeshField/examples/Add_test_3.F90)
!   `fevar` of the wrong size
!
! See also: [[obj_Add1]]

INTERFACE
  MODULE SUBROUTINE obj_Add2(obj, scale, fevar)
    CLASS(AbstractMeshField_), INTENT(INOUT) :: obj
    !! mesh field
    REAL(DFP), INTENT(IN) :: scale
    !! factor that multiplies `fevar`
    TYPE(FEVariable_), INTENT(IN) :: fevar
    !! values to add to each element
  END SUBROUTINE obj_Add2
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE AbstractMeshField_Class

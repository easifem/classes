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
! date: 2025-07-30
! summary: Mesh field, concrete class of AbstractMeshField_
!
! This module defines [[MeshField_]], the concrete class of
! [[AbstractMeshField_]]. A mesh field stores the data of a finite
! element variable for each element of a mesh. `MeshField_` inherits
! all its methods from [[AbstractMeshField_]].
!
! The module also provides these helper routines:
!
! - Constructors for scalar, vector and tensor mesh fields, and their
!   space-time versions: [[ScalarMeshFieldInitiate]],
!   [[STScalarMeshFieldInitiate]], [[VectorMeshFieldInitiate]],
!   [[STVectorMeshFieldInitiate]], [[TensorMeshFieldInitiate]] and
!   [[STTensorMeshFieldInitiate]]. They compute the shape of the data
!   from simple arguments such as `nns`, `nnt`, `spaceCompo`, `dim1`
!   and `dim2`. Then they initiate the field.
! - Routines for interpolation points and quadrature points:
!   [[InitiateInterpolationPoints]], [[SetInterpolationPoints]],
!   [[InitiateQuadraturePoints]] and [[SetQuadraturePoints]].
! - [[MeshFieldDeallocate]], which deallocates a vector of mesh fields
!   or a vector of pointers to mesh fields.

MODULE MeshField_Class
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE AbstractMeshField_Class, ONLY: AbstractMeshField_
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE GlobalData, ONLY: DFP, I4B, LGT
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

PRIVATE

PUBLIC :: MeshField_
PUBLIC :: MeshFieldPointer_
PUBLIC :: MeshFieldDeallocate
PUBLIC :: ScalarMeshFieldInitiate
PUBLIC :: STScalarMeshFieldInitiate
PUBLIC :: VectorMeshFieldInitiate
PUBLIC :: STVectorMeshFieldInitiate
PUBLIC :: TensorMeshFieldInitiate
PUBLIC :: STTensorMeshFieldInitiate
PUBLIC :: ScalarMeshFieldInitiate4
PUBLIC :: STScalarMeshFieldInitiate4
PUBLIC :: VectorMeshFieldInitiate4
PUBLIC :: STVectorMeshFieldInitiate4
PUBLIC :: TensorMeshFieldInitiate4
PUBLIC :: STTensorMeshFieldInitiate4
PUBLIC :: InitiateInterpolationPoints
PUBLIC :: SetInterpolationPoints
PUBLIC :: InitiateQuadraturePoints
PUBLIC :: SetQuadraturePoints

!----------------------------------------------------------------------------
!                                                            MeshField_Class
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-30
! summary: Mesh field, concrete class of AbstractMeshField_
!
! `MeshField_` stores the data of a finite element variable for each
! element of a mesh. The data can be a scalar, a vector or a matrix.
!
! The type adds no component and no method to [[AbstractMeshField_]].
! See [[AbstractMeshField_]] for the data layout and the methods.
!
! See also: [[AbstractMeshField_]], [[MeshFieldPointer_]],
! [[ScalarMeshFieldInitiate]]

TYPE, EXTENDS(AbstractMeshField_) :: MeshField_
END TYPE MeshField_

!----------------------------------------------------------------------------
!                                                         MeshFieldPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-30
! summary: Pointer to MeshField_
!
! `MeshFieldPointer_` wraps a pointer to a [[MeshField_]]. Use it to
! build a vector of pointers to mesh fields.
!
! See also: [[MeshFieldDeallocate]]

TYPE :: MeshFieldPointer_
  CLASS(MeshField_), POINTER :: ptr => NULL()
  !! pointer to mesh field
END TYPE MeshFieldPointer_

!----------------------------------------------------------------------------
!                                             Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-12
! summary:  Deallocate the vector of MeshField_
!
! Deallocates the data of every mesh field in the vector. Then it
! deallocates the vector itself.
!
! If `obj` is not allocated, nothing happens.
!
! Examples
!
! - [test 1](|classes|MeshField/examples/Deallocate_test_1.F90)
!
! See also: [[obj_Deallocate_Ptr_Vector]]

INTERFACE MeshFieldDeallocate
  MODULE SUBROUTINE obj_Deallocate_Vector(obj)
    TYPE(MeshField_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! vector of mesh fields
  END SUBROUTINE obj_Deallocate_Vector
END INTERFACE MeshFieldDeallocate

!----------------------------------------------------------------------------
!                                             Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-12
! summary:  Deallocate the vector of MeshFieldPointer_
!
! Deallocates the data of every mesh field that the vector points to.
! Then it deallocates the vector itself.
!
! For each entry with an associated pointer, it does two things.
!
! 1. It deallocates the data of the mesh field.
! 2. It nullifies the pointer.
!
! An entry with a null pointer is skipped. The target of a pointer
! stays in memory, only its data is deallocated.
!
! If `obj` is not allocated, nothing happens.
!
! Examples
!
! - [test 2](|classes|MeshField/examples/Deallocate_test_2.F90)
!
! See also: [[obj_Deallocate_Vector]]

INTERFACE MeshFieldDeallocate
  MODULE SUBROUTINE obj_Deallocate_Ptr_Vector(obj)
    TYPE(MeshFieldPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! vector of pointers to mesh fields
  END SUBROUTINE obj_Deallocate_Ptr_Vector
END INTERFACE MeshFieldDeallocate

!----------------------------------------------------------------------------
!                                ScalarMeshFieldInitiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-30
! summary: Initiate a scalar mesh field
!
! Initiates a scalar mesh field. It allocates the memory only.
! Use `Insert` or `Set` to fill the values.
!
! The shape `s` of the data in each element depends on `varType`.
!
! - If `varType` is constant, `s = [1]`.
! - Otherwise, `s = [nns]`.
!
! `varType` must be constant or space. For a field that depends on
! time, use [[STScalarMeshFieldInitiate]]. Debug builds raise an error
! for time or `spaceTime`; release builds do not check.
!
! Changes:
!   - 2026-12-18: Debug builds reject `varType` time and `spaceTime`
!     (#1492).
!
! Examples
!
! - [test 1](|classes|MeshField/examples/ScalarMeshFieldInitiate_test_1.F90)
!   with a space dependent field
! - [test 2](|classes|MeshField/examples/ScalarMeshFieldInitiate_test_2.F90)
!   with a constant field
! - [test 4](|classes|MeshField/examples/ScalarMeshFieldInitiate_test_4.F90)
!   time and `spaceTime` raise an error in debug builds
!
! See also: [[STScalarMeshFieldInitiate]]

INTERFACE
  MODULE SUBROUTINE ScalarMeshFieldInitiate( &
    obj, name, fieldType, varType, engine, defineOn, nns, mesh)
    CLASS(MeshField_), INTENT(INOUT) :: obj
    !! mesh field to initiate
    CHARACTER(*), INTENT(IN) :: name
    !! name of the field
    INTEGER(I4B), INTENT(IN) :: fieldType
    !! field type, normal or constant
    INTEGER(I4B), INTENT(IN) :: varType
    !! variable type: constant or space
    CHARACTER(*), INTENT(IN) :: engine
    !! engine of the field
    INTEGER(I4B), INTENT(IN) :: defineOn
    !! where the data is defined: nodal or quadrature
    INTEGER(I4B), INTENT(IN) :: nns
    !! number of nodes in space in an element; not used if constant
    CLASS(AbstractMesh_), TARGET, INTENT(IN) :: mesh
    !! mesh on which the field is defined
  END SUBROUTINE ScalarMeshFieldInitiate
END INTERFACE

!----------------------------------------------------------------------------
!                              STScalarMeshFieldInitiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-30
! summary: Initiate a space-time scalar mesh field
!
! Initiates a scalar mesh field that can depend on space and time.
! It allocates the memory only. Use `Insert` or `Set` to fill the
! values.
!
! The shape `s` of the data in each element depends on `varType`.
!
! - If `varType` is constant, `s = [1]`.
! - If `varType` is time, `s = [nnt]`.
! - Otherwise, `s = [nns, nnt]`.
!
! Examples
!
! - [test 1](|classes|MeshField/examples/STScalarMeshFieldInitiate_test_1.F90)
!
! See also: [[ScalarMeshFieldInitiate]]

INTERFACE
  MODULE SUBROUTINE STScalarMeshFieldInitiate( &
    obj, name, fieldType, varType, engine, defineOn, nns, nnt, mesh)
    CLASS(MeshField_), INTENT(INOUT) :: obj
    !! mesh field to initiate
    CHARACTER(*), INTENT(IN) :: name
    !! name of the field
    INTEGER(I4B), INTENT(IN) :: fieldType
    !! field type, normal or constant
    INTEGER(I4B), INTENT(IN) :: varType
    !! variable type: constant, time or `spaceTime`
    CHARACTER(*), INTENT(IN) :: engine
    !! engine of the field
    INTEGER(I4B), INTENT(IN) :: defineOn
    !! where the data is defined: nodal or quadrature
    INTEGER(I4B), INTENT(IN) :: nns
    !! number of nodes in space in an element
    INTEGER(I4B), INTENT(IN) :: nnt
    !! number of nodes in time
    CLASS(AbstractMesh_), TARGET, INTENT(IN) :: mesh
    !! mesh on which the field is defined
  END SUBROUTINE STScalarMeshFieldInitiate
END INTERFACE

!----------------------------------------------------------------------------
!                                 VectorMeshFieldInitiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-30
! summary: Initiate a vector mesh field
!
! Initiates a vector mesh field. It allocates the memory only.
! Use `Insert` or `Set` to fill the values.
!
! The shape `s` of the data in each element depends on `varType`.
!
! - If `varType` is constant, `s = [spaceCompo]`.
! - Otherwise, `s = [spaceCompo, nns]`.
!
! `varType` must be constant or space. For a field that depends on
! time, use [[STVectorMeshFieldInitiate]]. Debug builds raise an error
! for time or `spaceTime`; release builds do not check.
!
! Changes:
!   - 2026-12-18: Debug builds reject `varType` time and `spaceTime`
!     (#1492).
!
! Examples
!
! - [test 1](|classes|MeshField/examples/VectorMeshFieldInitiate_test_1.F90)
! - [test 3](|classes|MeshField/examples/VectorMeshFieldInitiate_test_3.F90)
!   time and `spaceTime` raise an error in debug builds
!
! See also: [[STVectorMeshFieldInitiate]]

INTERFACE
  MODULE SUBROUTINE VectorMeshFieldInitiate( &
    obj, name, fieldType, varType, engine, defineOn, spaceCompo, nns, mesh)
    CLASS(MeshField_), INTENT(INOUT) :: obj
    !! mesh field to initiate
    CHARACTER(*), INTENT(IN) :: name
    !! name of the field
    INTEGER(I4B), INTENT(IN) :: fieldType
    !! field type, normal or constant
    INTEGER(I4B), INTENT(IN) :: varType
    !! variable type: constant or space
    CHARACTER(*), INTENT(IN) :: engine
    !! engine of the field
    INTEGER(I4B), INTENT(IN) :: defineOn
    !! where the data is defined: nodal or quadrature
    INTEGER(I4B), INTENT(IN) :: spaceCompo
    !! number of space components
    INTEGER(I4B), INTENT(IN) :: nns
    !! number of nodes in space in an element; not used if constant
    CLASS(AbstractMesh_), TARGET, INTENT(IN) :: mesh
    !! mesh on which the field is defined
  END SUBROUTINE VectorMeshFieldInitiate
END INTERFACE

!----------------------------------------------------------------------------
!                                STVectorMeshFieldInitiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-30
! summary: Initiate a space-time vector mesh field
!
! Initiates a vector mesh field that can depend on space and time.
! It allocates the memory only. Use `Insert` or `Set` to fill the
! values.
!
! The shape `s` of the data in each element depends on `varType`.
!
! - If `varType` is constant, `s = [spaceCompo]`.
! - If `varType` is time, `s = [spaceCompo, nnt]`.
! - Otherwise, `s = [spaceCompo, nns, nnt]`.
!
! Changes:
!   - 2026-12-18: `varType` time gives `[spaceCompo, nnt]`, not
!     `[spaceCompo, nns, nnt]` (#1492).
!
! Examples
!
! - [test 1](|classes|MeshField/examples/STVectorMeshFieldInitiate_test_1.F90)
! - [test 3](|classes|MeshField/examples/STVectorMeshFieldInitiate_test_3.F90)
!   with a time field
!
! See also: [[VectorMeshFieldInitiate]]

INTERFACE
  MODULE SUBROUTINE STVectorMeshFieldInitiate( &
    obj, name, fieldType, varType, engine, defineOn, spaceCompo, nns, &
    nnt, mesh)
    CLASS(MeshField_), INTENT(INOUT) :: obj
    !! mesh field to initiate
    CHARACTER(*), INTENT(IN) :: name
    !! name of the field
    INTEGER(I4B), INTENT(IN) :: fieldType
    !! field type, normal or constant
    INTEGER(I4B), INTENT(IN) :: varType
    !! variable type: constant, time or `spaceTime`
    CHARACTER(*), INTENT(IN) :: engine
    !! engine of the field
    INTEGER(I4B), INTENT(IN) :: defineOn
    !! where the data is defined: nodal or quadrature
    INTEGER(I4B), INTENT(IN) :: spaceCompo
    !! number of space components
    INTEGER(I4B), INTENT(IN) :: nns
    !! number of nodes in space in an element
    INTEGER(I4B), INTENT(IN) :: nnt
    !! number of nodes in time
    CLASS(AbstractMesh_), TARGET, INTENT(IN) :: mesh
    !! mesh on which the field is defined
  END SUBROUTINE STVectorMeshFieldInitiate
END INTERFACE

!----------------------------------------------------------------------------
!                                  TensorMeshFieldInitiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-30
! summary: Initiate a tensor mesh field
!
! Initiates a tensor mesh field. Each tensor is a matrix of size
! `dim1` by `dim2`. It allocates the memory only. Use `Insert` or
! `Set` to fill the values.
!
! The shape `s` of the data in each element depends on `varType`.
!
! - If `varType` is constant, `s = [dim1, dim2]`.
! - Otherwise, `s = [dim1, dim2, nns]`.
!
! `varType` must be constant or space. For a field that depends on
! time, use [[STTensorMeshFieldInitiate]]. Debug builds raise an error
! for time or `spaceTime`; release builds do not check.
!
! Changes:
!   - 2026-12-18: Debug builds reject `varType` time and `spaceTime`
!     (#1492).
!
! Examples
!
! - [test 1](|classes|MeshField/examples/TensorMeshFieldInitiate_test_1.F90)
! - [test 3](|classes|MeshField/examples/TensorMeshFieldInitiate_test_3.F90)
!   time and `spaceTime` raise an error in debug builds
!
! See also: [[STTensorMeshFieldInitiate]]

INTERFACE
  MODULE SUBROUTINE TensorMeshFieldInitiate( &
    obj, name, fieldType, varType, engine, defineOn, dim1, dim2, &
    nns, mesh)
    CLASS(MeshField_), INTENT(INOUT) :: obj
    !! mesh field to initiate
    CHARACTER(*), INTENT(IN) :: name
    !! name of the field
    INTEGER(I4B), INTENT(IN) :: fieldType
    !! field type, normal or constant
    INTEGER(I4B), INTENT(IN) :: varType
    !! variable type: constant or space
    CHARACTER(*), INTENT(IN) :: engine
    !! engine of the field
    INTEGER(I4B), INTENT(IN) :: defineOn
    !! where the data is defined: nodal or quadrature
    INTEGER(I4B), INTENT(IN) :: dim1
    !! number of rows of the tensor
    INTEGER(I4B), INTENT(IN) :: dim2
    !! number of columns of the tensor
    INTEGER(I4B), INTENT(IN) :: nns
    !! number of nodes in space in an element; not used if constant
    CLASS(AbstractMesh_), TARGET, INTENT(IN) :: mesh
    !! mesh on which the field is defined
  END SUBROUTINE TensorMeshFieldInitiate
END INTERFACE

!----------------------------------------------------------------------------
!                                STTensorMeshFieldInitiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-28
! summary: Initiate a space-time tensor mesh field
!
! Initiates a space-time tensor mesh field. Each tensor is a matrix of
! size `dim1` by `dim2`. It allocates the memory only. Use `Insert` or
! `Set` to fill the values.
!
! The shape `s` of the data in each element depends on `varType`.
!
! - If `varType` is constant, `s = [dim1, dim2]`.
! - If `varType` is time, `s = [dim1, dim2, nnt]`.
! - Otherwise, `s = [dim1, dim2, nns, nnt]`.
!
! For a field that does not depend on time, use
! [[TensorMeshFieldInitiate]].
!
! Changes:
!   - 2026-12-18: `varType` time gives `[dim1, dim2, nnt]`, not
!     `[dim1, dim2, nns, nnt]` (#1492).
!
! Examples
!
! - [test 1](|classes|MeshField/examples/STTensorMeshFieldInitiate_test_1.F90)
! - [test 3](|classes|MeshField/examples/STTensorMeshFieldInitiate_test_3.F90)
!   with a time field
!
! See also: [[TensorMeshFieldInitiate]]

INTERFACE
  MODULE SUBROUTINE STTensorMeshFieldInitiate( &
    obj, name, fieldType, varType, engine, defineOn, dim1, dim2, nns, nnt, &
    mesh)
    CLASS(MeshField_), INTENT(INOUT) :: obj
    !! mesh field to initiate
    CHARACTER(*), INTENT(IN) :: name
    !! name of the field
    INTEGER(I4B), INTENT(IN) :: fieldType
    !! field type, normal or constant
    INTEGER(I4B), INTENT(IN) :: varType
    !! variable type: constant, time or space-time
    CHARACTER(*), INTENT(IN) :: engine
    !! engine of the field
    INTEGER(I4B), INTENT(IN) :: defineOn
    !! where the data is defined: nodal or quadrature
    INTEGER(I4B), INTENT(IN) :: dim1
    !! number of rows of the tensor
    INTEGER(I4B), INTENT(IN) :: dim2
    !! number of columns of the tensor
    INTEGER(I4B), INTENT(IN) :: nns
    !! number of nodes in space in an element; not used if constant
    !! or time
    INTEGER(I4B), INTENT(IN) :: nnt
    !! number of nodes in time in an element; not used if constant
    CLASS(AbstractMesh_), TARGET, INTENT(IN) :: mesh
    !! mesh on which the field is defined
  END SUBROUTINE STTensorMeshFieldInitiate
END INTERFACE

!----------------------------------------------------------------------------
!                                ScalarMeshFieldInitiate4@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-28
! summary: Initiate a scalar mesh field from a user function
!
! Initiates a scalar mesh field that matches a user function `func`.
! It allocates the memory only. Use `Insert` or `Set` to fill the
! values.
!
! The routine calls [[ScalarMeshFieldInitiate]] with these choices.
!
! - If the argument type of `func` is constant, `fieldType` and
!   `varType` are both constant.
! - Otherwise `fieldType` is normal. `varType` is `func%GetArgType()`.
! - `defineOn` is nodal.
! - `nns` is `mesh%GetMaxNNE()`.
!
! The return type of `func` must be a scalar.
! Debug builds check this. Release builds do not.
!
! Changes:
!   - 2026-12-18: Public. `nnt` removed; it was not used (#1493).
!
! Examples
!
! - [test 3](|classes|MeshField/examples/ScalarMeshFieldInitiate_test_3.F90)
!   from a space function and from a constant function
!
! See also: [[ScalarMeshFieldInitiate]]

INTERFACE
  MODULE SUBROUTINE ScalarMeshFieldInitiate4( &
    obj, mesh, func, name, engine)
    CLASS(MeshField_), INTENT(INOUT) :: obj
    !! mesh field to initiate
    CLASS(AbstractMesh_), TARGET, INTENT(IN) :: mesh
    !! mesh on which the field is defined
    CLASS(UserFunction_), INTENT(INOUT) :: func
    !! user function that defines the field
    CHARACTER(*), INTENT(IN) :: name
    !! name of the field
    CHARACTER(*), INTENT(IN) :: engine
    !! engine of the field
  END SUBROUTINE ScalarMeshFieldInitiate4
END INTERFACE

!----------------------------------------------------------------------------
!                              STScalarMeshFieldInitiate4@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-28
! summary: Initiate a space-time scalar mesh field from a user function
!
! Initiates a space-time scalar mesh field that matches a user function
! `func`. It allocates the memory only. Use `Insert` or `Set` to fill
! the values.
!
! The routine calls [[STScalarMeshFieldInitiate]] with these choices.
!
! - If the argument type of `func` is constant, `fieldType` and
!   `varType` are both constant.
! - Otherwise `fieldType` is normal. `varType` is `func%GetArgType()`.
! - `defineOn` is nodal.
! - `nns` is `mesh%GetMaxNNE()`.
!
! The return type of `func` must be a scalar.
! Debug builds check this. Release builds do not.
!
! Changes:
!   - 2026-12-18: Public. `nnt` is required (#1493).
!
! Examples
!
! - [test 2](|classes|MeshField/examples/STScalarMeshFieldInitiate_test_2.F90)
!   from a space-time function and from a constant function
!
! See also: [[STScalarMeshFieldInitiate]]

INTERFACE
  MODULE SUBROUTINE STScalarMeshFieldInitiate4( &
    obj, mesh, func, name, engine, nnt)
    CLASS(MeshField_), INTENT(INOUT) :: obj
    !! mesh field to initiate
    CLASS(AbstractMesh_), TARGET, INTENT(IN) :: mesh
    !! mesh on which the field is defined
    CLASS(UserFunction_), INTENT(INOUT) :: func
    !! user function that defines the field
    CHARACTER(*), INTENT(IN) :: name
    !! name of the field
    CHARACTER(*), INTENT(IN) :: engine
    !! engine of the field
    INTEGER(I4B), INTENT(IN) :: nnt
    !! number of nodes in time
  END SUBROUTINE STScalarMeshFieldInitiate4
END INTERFACE

!----------------------------------------------------------------------------
!                                VectorMeshFieldInitiate4@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-28
! summary: Initiate a vector mesh field from a user function
!
! Initiates a vector mesh field that matches a user function `func`.
! It allocates the memory only. Use `Insert` or `Set` to fill the
! values.
!
! The routine calls [[VectorMeshFieldInitiate]] with these choices.
!
! - If the argument type of `func` is constant, `fieldType` and
!   `varType` are both constant.
! - Otherwise `fieldType` is normal. `varType` is `func%GetArgType()`.
! - `defineOn` is nodal.
! - `spaceCompo` is `func%GetNumReturns()`.
! - `nns` is `mesh%GetMaxNNE()`.
!
! The return type of `func` must be a vector.
! Debug builds check this. Release builds do not.
!
! Changes:
!   - 2026-12-18: Public. `nnt` removed; it was not used (#1493).
!
! Examples
!
! - [test 2](|classes|MeshField/examples/VectorMeshFieldInitiate_test_2.F90)
!   from a space function and from a constant function
!
! See also: [[VectorMeshFieldInitiate]]

INTERFACE
  MODULE SUBROUTINE VectorMeshFieldInitiate4( &
    obj, mesh, func, name, engine)
    CLASS(MeshField_), INTENT(INOUT) :: obj
    !! mesh field to initiate
    CLASS(AbstractMesh_), TARGET, INTENT(IN) :: mesh
    !! mesh on which the field is defined
    CLASS(UserFunction_), INTENT(INOUT) :: func
    !! user function that defines the field
    CHARACTER(*), INTENT(IN) :: name
    !! name of the field
    CHARACTER(*), INTENT(IN) :: engine
    !! engine of the field
  END SUBROUTINE VectorMeshFieldInitiate4
END INTERFACE

!----------------------------------------------------------------------------
!                              STVectorMeshFieldInitiate4@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-28
! summary: Initiate a space-time vector mesh field from a user function
!
! Initiates a space-time vector mesh field that matches a user function
! `func`. It allocates the memory only. Use `Insert` or `Set` to fill
! the values.
!
! The routine calls [[STVectorMeshFieldInitiate]] with these choices.
!
! - If the argument type of `func` is constant, `fieldType` and
!   `varType` are both constant.
! - Otherwise `fieldType` is normal. `varType` is `func%GetArgType()`.
! - `defineOn` is nodal.
! - `spaceCompo` is `func%GetNumReturns()`.
! - `nns` is `mesh%GetMaxNNE()`.
!
! The return type of `func` must be a vector.
! Debug builds check this. Release builds do not.
!
! Changes:
!   - 2026-12-18: Public. `nnt` is required (#1493).
!
! Examples
!
! - [test 2](|classes|MeshField/examples/STVectorMeshFieldInitiate_test_2.F90)
!   from a space-time function and from a constant function
!
! See also: [[STVectorMeshFieldInitiate]]

INTERFACE
  MODULE SUBROUTINE STVectorMeshFieldInitiate4( &
    obj, mesh, func, name, engine, nnt)
    CLASS(MeshField_), INTENT(INOUT) :: obj
    !! mesh field to initiate
    CLASS(AbstractMesh_), TARGET, INTENT(IN) :: mesh
    !! mesh on which the field is defined
    CLASS(UserFunction_), INTENT(INOUT) :: func
    !! user function that defines the field
    CHARACTER(*), INTENT(IN) :: name
    !! name of the field
    CHARACTER(*), INTENT(IN) :: engine
    !! engine of the field
    INTEGER(I4B), INTENT(IN) :: nnt
    !! number of nodes in time
  END SUBROUTINE STVectorMeshFieldInitiate4
END INTERFACE

!----------------------------------------------------------------------------
!                                TensorMeshFieldInitiate4@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-28
! summary: Initiate a tensor mesh field from a user function
!
! Initiates a tensor mesh field that matches a user function `func`.
! It allocates the memory only. Use `Insert` or `Set` to fill the
! values.
!
! The routine calls [[TensorMeshFieldInitiate]] with these choices.
!
! - If the argument type of `func` is constant, `fieldType` and
!   `varType` are both constant.
! - Otherwise `fieldType` is normal. `varType` is `func%GetArgType()`.
! - `defineOn` is nodal.
! - `dim1` and `dim2` come from `func%GetReturnShape()`.
! - `nns` is `mesh%GetMaxNNE()`.
!
! The return type of `func` must be a matrix.
! Debug builds check this. Release builds do not.
!
! Changes:
!   - 2026-12-18: Public. `nnt` removed; it was not used (#1493).
!
! Examples
!
! - [test 2](|classes|MeshField/examples/TensorMeshFieldInitiate_test_2.F90)
!   from a space function and from a constant function
!
! See also: [[TensorMeshFieldInitiate]]

INTERFACE
  MODULE SUBROUTINE TensorMeshFieldInitiate4( &
    obj, mesh, func, name, engine)
    CLASS(MeshField_), INTENT(INOUT) :: obj
    !! mesh field to initiate
    CLASS(AbstractMesh_), TARGET, INTENT(IN) :: mesh
    !! mesh on which the field is defined
    CLASS(UserFunction_), INTENT(INOUT) :: func
    !! user function that defines the field
    CHARACTER(*), INTENT(IN) :: name
    !! name of the field
    CHARACTER(*), INTENT(IN) :: engine
    !! engine of the field
  END SUBROUTINE TensorMeshFieldInitiate4
END INTERFACE

!----------------------------------------------------------------------------
!                              STTensorMeshFieldInitiate4@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-28
! summary: Initiate a space-time tensor mesh field from a user function
!
! Initiates a space-time tensor mesh field that matches a user function
! `func`. It allocates the memory only. Use `Insert` or `Set` to fill
! the values.
!
! The routine calls [[STTensorMeshFieldInitiate]] with these choices.
!
! - If the argument type of `func` is constant, `fieldType` and
!   `varType` are both constant.
! - Otherwise `fieldType` is normal. `varType` is `func%GetArgType()`.
! - `defineOn` is nodal.
! - `dim1` and `dim2` come from `func%GetReturnShape()`.
! - `nns` is `mesh%GetMaxNNE()`.
!
! The return type of `func` must be a matrix.
! Debug builds check this. Release builds do not.
!
! Changes:
!   - 2026-12-18: Public. `nnt` is required (#1493).
!
! Examples
!
! - [test 2](|classes|MeshField/examples/STTensorMeshFieldInitiate_test_2.F90)
!   from a space-time function and from a constant function
!
! See also: [[STTensorMeshFieldInitiate]]

INTERFACE
  MODULE SUBROUTINE STTensorMeshFieldInitiate4( &
    obj, mesh, func, name, engine, nnt)
    CLASS(MeshField_), INTENT(INOUT) :: obj
    !! mesh field to initiate
    CLASS(AbstractMesh_), TARGET, INTENT(IN) :: mesh
    !! mesh on which the field is defined
    CLASS(UserFunction_), INTENT(INOUT) :: func
    !! user function that defines the field
    CHARACTER(*), INTENT(IN) :: name
    !! name of the field
    CHARACTER(*), INTENT(IN) :: engine
    !! engine of the field
    INTEGER(I4B), INTENT(IN) :: nnt
    !! number of nodes in time
  END SUBROUTINE STTensorMeshFieldInitiate4
END INTERFACE

!----------------------------------------------------------------------------
!                            InitiateInterpolationPoints@InterpolationMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-27
! summary: Initiate a vector mesh field of interpolation points
!
! Creates a vector mesh field that holds the interpolation points of
! each element.
!
! The routine does the following.
!
! 1. Finds the maximum number of interpolation points in an element.
!    It uses the finite elements of `fedof`, with the given `order`
!    and `ipType`.
! 2. Initiates `obj` by [[VectorMeshFieldInitiate]]. The field is named
!    `"xij"`. It has three components, a normal field type, a space
!    variable type, and `defineOn` set to nodal.
! 3. Fills `obj` by [[SetInterpolationPoints]].
!
! The data of an element is a matrix of shape `(3, n)`. Here `n` is the
! number of interpolation points in that element.
!
! Examples
!
! - [test 1](|classes|MeshField/examples/InitiateInterpolationPoints_test_1.F90)
!
! See also: [[SetInterpolationPoints]], [[InitiateQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE InitiateInterpolationPoints( &
    obj, order, ipType, fedof, mesh, engine)
    CLASS(MeshField_), INTENT(INOUT) :: obj
    !! mesh field to initiate
    INTEGER(I4B), INTENT(IN) :: order(3), ipType(3)
    !! order and interpolation point type in the x, y and z directions
    TYPE(FEDOF_), INTENT(INOUT) :: fedof
    !! finite element degrees of freedom; sets the elements used
    CLASS(AbstractMesh_), TARGET, INTENT(IN) :: mesh
    !! mesh on which the field is defined
    CHARACTER(*), INTENT(IN) :: engine
    !! engine of the field
  END SUBROUTINE InitiateInterpolationPoints
END INTERFACE

!----------------------------------------------------------------------------
!                                SetInterpolationPoints@InterpolationMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-27
! summary: Fill a vector mesh field with interpolation points
!
! Fills an initiated vector mesh field with the interpolation points of
! each element.
!
! For each element, the routine does the following.
!
! 1. Gets the nodal coordinates of the element from `mesh`.
! 2. Computes the interpolation points with the finite element of
!    `fedof`.
! 3. Inserts the points in `obj`.
!
! The data of an element is a matrix of shape `(3, n)`. Here `n` is the
! number of interpolation points in that element.
!
! @note
! `obj` must be a vector mesh field with three components and a space
! variable type. Its `nns` must be at least the maximum number of
! interpolation points in an element. [[InitiateInterpolationPoints]]
! sets this up for you.
! @endnote
!
! Examples
!
! - [test 1](|classes|MeshField/examples/SetInterpolationPoints_test_1.F90)
!
! See also: [[InitiateInterpolationPoints]]

INTERFACE
  MODULE SUBROUTINE SetInterpolationPoints(obj, order, ipType, fedof, mesh)
    CLASS(MeshField_), INTENT(INOUT) :: obj
    !! vector mesh field to fill; see the note above
    INTEGER(I4B), INTENT(IN) :: order(3), ipType(3)
    !! order and interpolation point type in the x, y and z directions
    TYPE(FEDOF_), INTENT(INOUT) :: fedof
    !! finite element degrees of freedom; sets the elements used
    CLASS(AbstractMesh_), TARGET, INTENT(IN) :: mesh
    !! mesh on which the field is defined
  END SUBROUTINE SetInterpolationPoints
END INTERFACE

!----------------------------------------------------------------------------
!                                 InitiateQuadraturePoints@QuadratureMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-11-07
! summary: Initiate a vector mesh field of quadrature points
!
! Creates a vector mesh field that holds the physical coordinates of the
! quadrature points of each element.
!
! The routine does the following.
!
! 1. Finds the maximum number of quadrature points in an element with
!    `fedof%GetMaxTotalQuadraturePoints()`.
! 2. Initiates `obj` by [[VectorMeshFieldInitiate]]. The field is named
!    `"xij"`. It has three components, a normal field type, a space
!    variable type, and `defineOn` set to quadrature.
! 3. Fills `obj` by [[SetQuadraturePoints]].
!
! The data of an element is a matrix of shape `(3, n)`. Here `n` is the
! number of quadrature points in that element.
!
! Examples
!
! - [test 1](|classes|MeshField/examples/InitiateQuadraturePoints_test_1.F90)
!
! See also: [[SetQuadraturePoints]], [[InitiateInterpolationPoints]]

INTERFACE
  MODULE SUBROUTINE InitiateQuadraturePoints( &
    obj, fedof, mesh, geofedof, engine)
    CLASS(MeshField_), INTENT(INOUT) :: obj
    !! mesh field to initiate
    TYPE(FEDOF_), INTENT(INOUT) :: fedof
    !! finite element degrees of freedom; sets the quadrature points
    TYPE(FEDOF_), INTENT(INOUT) :: geofedof
    !! finite element degrees of freedom of the geometry
    CLASS(AbstractMesh_), TARGET, INTENT(IN) :: mesh
    !! mesh on which the field is defined
    CHARACTER(*), INTENT(IN) :: engine
    !! engine of the field
  END SUBROUTINE InitiateQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                      SetQuadraturePoints@QuadratureMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-11-07
! summary: Sets the physical coordinates of the quadrature points
!
! Fills a vector mesh field with the physical coordinates of the
! quadrature points of every element in `mesh`.
! The field must be initiated and empty.
!
! For each element, the routine does these steps.
!
! 1. Gets the quadrature points from the finite element of `fedof`.
! 2. Gets the shape functions of the geometry element of `geofedof`
!    at these points.
! 3. Interpolates the nodal coordinates of the element to the points.
! 4. Inserts the coordinates in `obj`.
!
! @note
! `obj` must be a vector mesh field defined on quadrature points.
! It needs `spaceCompo = 3`, `varType = space` and
! `nns = fedof%GetMaxTotalQuadraturePoints()`.
! @endnote
!
! Formula:
!
! $$\mathbf{x}(\xi_q) = \sum_{a} N_a(\xi_q) \, \mathbf{x}_a$$
!
! Here \(N_a\) are the shape functions of `geofedof`, \(\mathbf{x}_a\)
! are the nodal coordinates, and \(\xi_q\) are the quadrature points.
!
! Examples
!
! - [test 1](|classes|MeshField/examples/SetQuadraturePoints_test_1.F90)
!
! See also: [[InitiateQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE SetQuadraturePoints(obj, fedof, geofedof, mesh)
    CLASS(MeshField_), INTENT(INOUT) :: obj
    !! vector mesh field to fill
    TYPE(FEDOF_), INTENT(INOUT) :: fedof, geofedof
    !! finite element degrees of freedom of the field and of the geometry
    CLASS(AbstractMesh_), TARGET, INTENT(IN) :: mesh
    !! mesh on which the field is defined
  END SUBROUTINE SetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE MeshField_Class

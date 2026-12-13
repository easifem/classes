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
! date: 2021-08-26
! summary: Factory functions that allocate fields for a chosen engine
!
! This module has two groups of procedures.
!
! The factory functions allocate a field of the type that fits an engine.
! They return a pointer to the field.
! The field is allocated but not initiated.
! The caller initiates it and deallocates it.
!
! The `Initiate...Fields` generics allocate and initiate a vector of
! field pointers.
!
! The engine is `"NATIVE_SERIAL"` or `"LIS_OMP"`.
! The `"LIS_OMP"` engine gives the `Lis` child types.
! Not every factory supports every engine.
! See the docblock of each function.

MODULE FieldFactory
USE GlobalData, ONLY: I4B, LGT, DFP
USE String_Class, ONLY: String
USE FEDOF_Class, ONLY: FEDOF_, FEDOFPointer_
USE ExceptionHandler_Class, ONLY: e
USE AbstractNodeField_Class, ONLY: AbstractNodeField_

USE AbstractMatrixField_Class, ONLY: AbstractMatrixField_
USE MatrixField_Class, ONLY: MatrixField_, MatrixFieldPointer_
USE BlockMatrixField_Class, ONLY: BlockMatrixField_

USE BlockNodeField_Class, ONLY: BlockNodeField_
USE ScalarField_Class, ONLY: ScalarField_, ScalarFieldPointer_
USE STScalarField_Class, ONLY: STScalarField_, STScalarFieldPointer_
USE VectorField_Class, ONLY: VectorField_, VectorFieldPointer_
USE STVectorField_Class, ONLY: STVectorField_, STVectorFieldPointer_

IMPLICIT NONE

PRIVATE

CHARACTER(*), PARAMETER :: modName = "FieldFactory"

PUBLIC :: AbstractMatrixFieldFactory
PUBLIC :: MatrixFieldFactory
PUBLIC :: BlockMatrixFieldFactory
PUBLIC :: InitiateMatrixFields

PUBLIC :: NodeFieldFactory
PUBLIC :: BlockNodeFieldFactory
PUBLIC :: ScalarFieldFactory
PUBLIC :: VectorFieldFactory
PUBLIC :: STScalarFieldFactory
PUBLIC :: STVectorFieldFactory
PUBLIC :: InitiateScalarFields
PUBLIC :: InitiateVectorFields
PUBLIC :: InitiateSTScalarFields
PUBLIC :: InitiateSTVectorFields

!----------------------------------------------------------------------------
!                                                        MatrixFieldFactory
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-26
! summary: Allocate a matrix field chosen by engine and name
!
! The function allocates a child of [[AbstractMatrixField_]].
! The type depends on `engine` and `name`:
!
! - `"NATIVE_SERIAL"` and `"MATRIX"`: [[MatrixField_]]
! - `"NATIVE_SERIAL"` and `"BLOCKMATRIX"`: [[BlockMatrixField_]]
! - `"LIS_OMP"` and `"MATRIX"`: [[MatrixFieldLis_]]
! - `"LIS_OMP"` and `"BLOCKMATRIX"`: [[BlockMatrixFieldLis_]]
!
! The match ignores letter case.
! The result is allocated but not initiated.
! The caller deallocates it.
!
! For any other combination, the function raises an error.
! It then allocates a [[MatrixField_]].
!
! Examples
!
! - [test 1](|classes|FieldFactory/examples/AbstractMatrixFieldFactory_test_1.F90)
!
! See also: [[MatrixFieldFactory]], [[BlockMatrixFieldFactory]]

INTERFACE
  MODULE FUNCTION AbstractMatrixFieldFactory(engine, name) RESULT(Ans)
    CLASS(AbstractMatrixField_), POINTER :: ans
    !! allocated field, not initiated
    CHARACTER(*), INTENT(IN) :: engine
    !! name of the engine, `"NATIVE_SERIAL"` or `"LIS_OMP"`
    CHARACTER(*), INTENT(IN) :: name
    !! kind of matrix, `"MATRIX"` or `"BLOCKMATRIX"`
  END FUNCTION AbstractMatrixFieldFactory
END INTERFACE

!----------------------------------------------------------------------------
!                                                        MatrixFieldFactory
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-26
! summary: Allocate a [[MatrixField_]] or a child of it for an engine
!
! The type of the result depends on `engine`:
!
! - `"NATIVE_SERIAL"`: [[MatrixField_]]
! - `"LIS_OMP"`: [[MatrixFieldLis_]]
!
! The match ignores letter case.
! The result is allocated but not initiated.
! The caller deallocates it.
!
! @note
! For any other engine, the result stays unallocated.
! A debug build also raises an error.
! @endnote
!
! Examples
!
! - [test 1](|classes|FieldFactory/examples/MatrixFieldFactory_test_1.F90)
!
! See also: [[AbstractMatrixFieldFactory]]

INTERFACE
  MODULE FUNCTION MatrixFieldFactory(engine) RESULT(Ans)
    CLASS(MatrixField_), POINTER :: ans
    !! allocated field, not initiated
    CHARACTER(*), INTENT(IN) :: engine
    !! name of the engine, `"NATIVE_SERIAL"` or `"LIS_OMP"`
  END FUNCTION MatrixFieldFactory
END INTERFACE

!----------------------------------------------------------------------------
!                                                   BlockMatrixFieldFactory
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-26
! summary: Allocate a [[BlockMatrixField_]] or a child of it for an engine
!
! The type of the result depends on `engine`:
!
! - `"NATIVE_SERIAL"`: [[BlockMatrixField_]]
! - `"LIS_OMP"`: [[BlockMatrixFieldLis_]]
!
! The match ignores letter case.
! The result is allocated but not initiated.
! The caller deallocates it.
!
! For any other engine, the function raises an error.
! It then allocates a [[BlockMatrixField_]].
!
! Examples
!
! - [test 1](|classes|FieldFactory/examples/BlockMatrixFieldFactory_test_1.F90)
!
! See also: [[AbstractMatrixFieldFactory]]

INTERFACE
  MODULE FUNCTION BlockMatrixFieldFactory(engine) RESULT(Ans)
    CLASS(BlockMatrixField_), POINTER :: ans
    !! allocated field, not initiated
    CHARACTER(*), INTENT(IN) :: engine
    !! name of the engine, `"NATIVE_SERIAL"` or `"LIS_OMP"`
  END FUNCTION BlockMatrixFieldFactory
END INTERFACE

!----------------------------------------------------------------------------
!                                                         NodeFieldFactory
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-26
! summary: Allocate a node field chosen by engine and data type
!
! The function allocates a child of [[AbstractNodeField_]].
! Only the engine `"NATIVE_SERIAL"` works.
! Then `datatype` selects the type:
!
! - `"SCALAR"`: [[ScalarField_]]
! - `"ST_SCALAR"`: [[STScalarField_]]
! - `"VECTOR"`: [[VectorField_]]
! - `"ST_VECTOR"`: [[STVectorField_]]
! - `"BLOCK"`: [[BlockNodeField_]]
!
! The match is case sensitive.
! The result is allocated but not initiated.
! The caller deallocates it.
!
! @note
! The engine `"LIS_OMP"` raises an error here.
! Use [[ScalarFieldFactory]], [[VectorFieldFactory]] and the related
! functions to get the `Lis` types.
! @endnote
!
! Other engines and unknown data types raise an error.
! The result then stays unassociated.
!
! Examples
!
! - [test 1](|classes|FieldFactory/examples/NodeFieldFactory_test_1.F90)

INTERFACE
  MODULE FUNCTION NodeFieldFactory(engine, datatype) RESULT(Ans)
    CHARACTER(*), INTENT(IN) :: engine
    !! name of the engine, `"NATIVE_SERIAL"`
    CHARACTER(*), INTENT(IN) :: datatype
    !! `"SCALAR"`, `"ST_SCALAR"`, `"VECTOR"`, `"ST_VECTOR"` or `"BLOCK"`
    CLASS(AbstractNodeField_), POINTER :: ans
    !! allocated field, not initiated
  END FUNCTION NodeFieldFactory
END INTERFACE

!----------------------------------------------------------------------------
!                                                      BlockNodeFieldFactory
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-26
! summary: Allocate a [[BlockNodeField_]] for an engine
!
! Only the engine `"NATIVE_SERIAL"` works.
! The match is case sensitive.
! The result is allocated but not initiated.
! The caller deallocates it.
!
! Other engines, including `"LIS_OMP"`, raise an error.
! The result then stays unallocated.
!
! Examples
!
! - [test 1](|classes|FieldFactory/examples/BlockNodeFieldFactory_test_1.F90)

INTERFACE
  MODULE FUNCTION BlockNodeFieldFactory(engine) RESULT(Ans)
    CHARACTER(*), INTENT(IN) :: engine
    !! name of the engine, `"NATIVE_SERIAL"`
    CLASS(BlockNodeField_), POINTER :: ans
    !! allocated field, not initiated
  END FUNCTION BlockNodeFieldFactory
END INTERFACE

!----------------------------------------------------------------------------
!                                                         ScalarFieldFactory
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-26
! summary: Allocate a [[ScalarField_]] or a child of it for an engine
!
! The type of the result depends on `engine`:
!
! - `"NATIVE_SERIAL"`: [[ScalarField_]]
! - `"LIS_OMP"`: [[ScalarFieldLis_]]
!
! The match ignores letter case.
! The result is allocated but not initiated.
! The caller deallocates it.
!
! @note
! For any other engine, the result stays unallocated.
! A debug build also raises an error.
! @endnote
!
! Examples
!
! - [test 1](|classes|FieldFactory/examples/ScalarFieldFactory_test_1.F90)

INTERFACE
  MODULE FUNCTION ScalarFieldFactory(engine) RESULT(Ans)
    CHARACTER(*), INTENT(IN) :: engine
    !! name of the engine, `"NATIVE_SERIAL"` or `"LIS_OMP"`
    CLASS(ScalarField_), POINTER :: ans
    !! allocated field, not initiated
  END FUNCTION ScalarFieldFactory
END INTERFACE

!----------------------------------------------------------------------------
!                                                         VectorFieldFactory
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-26
! summary: Allocate a [[VectorField_]] or a child of it for an engine
!
! The type of the result depends on `engine`:
!
! - `"NATIVE_SERIAL"`: [[VectorField_]]
! - `"LIS_OMP"`: [[VectorFieldLis_]]
!
! The match is case sensitive.
! The result is allocated but not initiated.
! The caller deallocates it.
! Other engines raise an error.
!
! @note
! With `"LIS_OMP"` the program must initialize LIS before it uses the
! field, see [[LisOmpEngine_]].
! @endnote
!
! Changes:
!   - 2026-12-08: `"LIS_OMP"` is supported, see easifem/classes#717.
!
! Examples
!
! - [test 1](|classes|FieldFactory/examples/VectorFieldFactory_test_1.F90)

INTERFACE
  MODULE FUNCTION VectorFieldFactory(engine) RESULT(Ans)
    CHARACTER(*), INTENT(IN) :: engine
    !! name of the engine, for example "NATIVE_SERIAL" or "LIS_OMP"
    CLASS(VectorField_), POINTER :: ans
    !! allocated field, not initiated
  END FUNCTION VectorFieldFactory
END INTERFACE

!----------------------------------------------------------------------------
!                                                      STScalarFieldFactory
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-26
! summary: Allocate a [[STScalarField_]] or a child of it for an engine
!
! The type of the result depends on `engine`:
!
! - `"NATIVE_SERIAL"`: [[STScalarField_]]
! - `"LIS_OMP"`: [[STScalarFieldLis_]]
!
! The match is case sensitive.
! The result is allocated but not initiated.
! The caller deallocates it.
! Other engines raise an error.
!
! @note
! With `"LIS_OMP"` the program must initialize LIS before it uses the
! field, see [[LisOmpEngine_]].
! @endnote
!
! Changes:
!   - 2026-12-08: `"LIS_OMP"` is supported, see easifem/classes#717.
!
! Examples
!
! - [test 1](|classes|FieldFactory/examples/STScalarFieldFactory_test_1.F90)

INTERFACE
  MODULE FUNCTION STScalarFieldFactory(engine) RESULT(Ans)
    CHARACTER(*), INTENT(IN) :: engine
    !! name of the engine, for example "NATIVE_SERIAL" or "LIS_OMP"
    CLASS(STScalarField_), POINTER :: ans
    !! allocated field, not initiated
  END FUNCTION STScalarFieldFactory
END INTERFACE

!----------------------------------------------------------------------------
!                                                      STVectorFieldFactory
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-26
! summary: Allocate a [[STVectorField_]] or a child of it for an engine
!
! The type of the result depends on `engine`:
!
! - `"NATIVE_SERIAL"`: [[STVectorField_]]
! - `"LIS_OMP"`: [[STVectorFieldLis_]]
!
! The match is case sensitive.
! The result is allocated but not initiated.
! The caller deallocates it.
! Other engines raise an error.
!
! @note
! With `"LIS_OMP"` the program must initialize LIS before it uses the
! field, see [[LisOmpEngine_]].
! @endnote
!
! Changes:
!   - 2026-12-08: `"LIS_OMP"` is supported, see easifem/classes#717.
!
! Examples
!
! - [test 1](|classes|FieldFactory/examples/STVectorFieldFactory_test_1.F90)

INTERFACE
  MODULE FUNCTION STVectorFieldFactory(engine) RESULT(Ans)
    CHARACTER(*), INTENT(IN) :: engine
    !! name of the engine, for example "NATIVE_SERIAL" or "LIS_OMP"
    CLASS(STVectorField_), POINTER :: ans
    !! allocated field, not initiated
  END FUNCTION STVectorFieldFactory
END INTERFACE

!----------------------------------------------------------------------------
!                                               Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-03-29
! summary: Initiate several scalar fields that share one setup
!
! Allocates and initiates the scalar fields in `obj`.
! All fields use the same `fieldType`, `engine`, `fedof` and `geofedof`.
! The names differ.
!
! This is a module routine. It is not a method of [[ScalarField_]].
! Use the generic name `InitiateScalarFields`.
!
! @warning
! This routine is not implemented yet.
! It does not touch `obj`.
! A debug build raises an error.
! @endwarning
!
! See also: [[ScalarField_Initiate2]]

INTERFACE
  MODULE SUBROUTINE ScalarField_Initiate1(obj, names, fieldType, engine, &
                                          fedof, geofedof)
    TYPE(ScalarFieldPointer_), INTENT(INOUT) :: obj(:)
    !! pointers to the scalar fields, none may be associated
    TYPE(String), INTENT(IN) :: names(:)
    !! names of the fields, `SIZE(names)` must not exceed `SIZE(obj)`
    INTEGER(I4B), INTENT(IN) :: fieldType
    !! field type of all fields, see [[AbstractNodeField_]]
    CHARACTER(*), INTENT(IN) :: engine
    !! engine of all fields, for example `"NATIVE_SERIAL"`
    CLASS(FEDOF_), TARGET, INTENT(IN) :: fedof, geofedof
    !! degrees of freedom of the field and of the geometry
  END SUBROUTINE ScalarField_Initiate1
END INTERFACE

INTERFACE InitiateScalarFields
  MODULE PROCEDURE ScalarField_Initiate1
END INTERFACE InitiateScalarFields

!----------------------------------------------------------------------------
!                                               Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-03-29
! summary: Initiate several scalar fields with individual setups
!
! Allocates and initiates the scalar fields in `obj`.
! Field `ii` uses `names(ii)`, `fieldType(ii)`, `engine(ii)`,
! `fedof(ii)` and `geofedof(ii)`.
!
! This is a module routine. It is not a method of [[ScalarField_]].
! Use the generic name `InitiateScalarFields`.
!
! @warning
! This routine is not implemented yet.
! It does not touch `obj`.
! A debug build raises an error.
! @endwarning
!
! See also: [[ScalarField_Initiate1]]

INTERFACE
  MODULE SUBROUTINE ScalarField_Initiate2( &
    obj, names, fieldType, engine, fedof, geofedof)
    TYPE(ScalarFieldPointer_), INTENT(INOUT) :: obj(:)
    !! pointers to the scalar fields, none may be associated
    TYPE(String), INTENT(IN) :: names(:)
    !! names of the fields, same size as `obj`
    INTEGER(I4B), INTENT(IN) :: fieldType(:)
    !! field type of each field, same size as `obj`
    TYPE(String), INTENT(IN) :: engine(:)
    !! engine of each field, same size as `obj`
    TYPE(FEDOFPointer_), INTENT(IN) :: fedof(:), geofedof(:)
    !! degrees of freedom of each field and of its geometry,
    !! same size as `obj`, every pointer must point to a target
  END SUBROUTINE ScalarField_Initiate2
END INTERFACE

INTERFACE InitiateScalarFields
  MODULE PROCEDURE ScalarField_Initiate2
END INTERFACE InitiateScalarFields

!----------------------------------------------------------------------------
!                                               Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date:  2023-12-16
! summary: Initiate several space-time scalar fields that share one setup
!
! Allocates and initiates the space-time scalar fields in `obj`.
! All fields use the same `timeCompo`, `fieldType`, `engine`, `fedof`
! and `geofedof`. The names differ.
!
! This is a module routine. It is not a method of [[STScalarField_]].
! Use the generic name `InitiateSTScalarFields`.
!
! @warning
! This routine is not implemented yet.
! It does not touch `obj`.
! A debug build raises an error.
! @endwarning
!
! See also: [[STScalarField_Initiate2]]

INTERFACE
  MODULE SUBROUTINE STScalarField_Initiate1( &
    obj, names, timeCompo, fieldType, engine, fedof, geofedof)
    TYPE(STScalarFieldPointer_), INTENT(INOUT) :: obj(:)
    !! pointers to the fields, none may be associated
    TYPE(String), INTENT(IN) :: names(:)
    !! names of the fields, `SIZE(names)` must not exceed `SIZE(obj)`
    INTEGER(I4B), INTENT(IN) :: timeCompo
    !! number of time components of all fields
    INTEGER(I4B), INTENT(IN) :: fieldType
    !! field type of all fields, see [[AbstractNodeField_]]
    CHARACTER(*), INTENT(IN) :: engine
    !! engine of all fields, for example `"NATIVE_SERIAL"`
    CLASS(FEDOF_), TARGET, INTENT(IN) :: fedof, geofedof
    !! degrees of freedom of the field and of the geometry
  END SUBROUTINE STScalarField_Initiate1
END INTERFACE

INTERFACE InitiateSTScalarFields
  MODULE PROCEDURE STScalarField_Initiate1
END INTERFACE InitiateSTScalarFields

!----------------------------------------------------------------------------
!                                               Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date:  2023-12-16
! summary: Initiate several space-time scalar fields with individual setups
!
! Allocates and initiates the space-time scalar fields in `obj`.
! Field `ii` uses `names(ii)`, `timeCompo(ii)`, `fieldType(ii)`,
! `engine(ii)`, `fedof(ii)` and `geofedof(ii)`.
!
! This is a module routine. It is not a method of [[STScalarField_]].
! Use the generic name `InitiateSTScalarFields`.
!
! @warning
! This routine is not implemented yet.
! It does not touch `obj`.
! A debug build raises an error.
! @endwarning
!
! See also: [[STScalarField_Initiate1]]

INTERFACE
  MODULE SUBROUTINE STScalarField_Initiate2( &
    obj, names, timeCompo, fieldType, engine, fedof, geofedof)
    TYPE(STScalarFieldPointer_), INTENT(INOUT) :: obj(:)
    !! pointers to the fields, none may be associated
    TYPE(String), INTENT(IN) :: names(:)
    !! names of the fields, same size as `obj`
    INTEGER(I4B), INTENT(IN) :: timeCompo(:)
    !! number of time components of each field, same size as `obj`
    INTEGER(I4B), INTENT(IN) :: fieldType(:)
    !! field type of each field, same size as `obj`
    TYPE(String), INTENT(IN) :: engine(:)
    !! engine of each field, same size as `obj`
    TYPE(FEDOFPointer_), INTENT(IN) :: fedof(:), geofedof(:)
    !! degrees of freedom of each field and of its geometry,
    !! same size as `obj`, every pointer must point to a target
  END SUBROUTINE STScalarField_Initiate2
END INTERFACE

INTERFACE InitiateSTScalarFields
  MODULE PROCEDURE STScalarField_Initiate2
END INTERFACE InitiateSTScalarFields

!----------------------------------------------------------------------------
!                                               Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-03-29
! summary: Initiate several vector fields that share one setup
!
! Allocates and initiates the vector fields in `obj`.
! All fields use the same `spaceCompo`, `fieldType`, `engine`, `fedof`
! and `geofedof`. The names differ.
!
! This is a module routine. It is not a method of [[VectorField_]].
! Use the generic name `InitiateVectorFields`.
!
! @warning
! This routine is not implemented yet.
! It does not touch `obj`.
! A debug build raises an error.
! @endwarning
!
! See also: [[VectorField_Initiate2]]

INTERFACE
  MODULE SUBROUTINE VectorField_Initiate1( &
    obj, names, spaceCompo, fieldType, engine, fedof, geofedof)
    TYPE(VectorFieldPointer_), INTENT(INOUT) :: obj(:)
    !! pointers to the vector fields, none may be associated
    TYPE(String), INTENT(IN) :: names(:)
    !! names of the fields, `SIZE(names)` must not exceed `SIZE(obj)`
    INTEGER(I4B), INTENT(IN) :: spaceCompo
    !! number of space components of all fields
    INTEGER(I4B), INTENT(IN) :: fieldType
    !! field type of all fields, see [[AbstractNodeField_]]
    CHARACTER(*), INTENT(IN) :: engine
    !! engine of all fields, for example `"NATIVE_SERIAL"`
    CLASS(FEDOF_), TARGET, INTENT(IN) :: fedof, geofedof
    !! degrees of freedom of the field and of the geometry
  END SUBROUTINE VectorField_Initiate1
END INTERFACE

INTERFACE InitiateVectorFields
  MODULE PROCEDURE VectorField_Initiate1
END INTERFACE InitiateVectorFields

!----------------------------------------------------------------------------
!                                               Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-03-29
! summary: Initiate several vector fields with individual setups
!
! Allocates and initiates the vector fields in `obj`.
! Field `ii` uses `names(ii)`, `spaceCompo(ii)`, `fieldType(ii)`,
! `engine(ii)`, `fedof(ii)` and `geofedof(ii)`.
!
! This is a module routine. It is not a method of [[VectorField_]].
! Use the generic name `InitiateVectorFields`.
!
! @warning
! This routine is not implemented yet.
! It does not touch `obj`.
! A debug build raises an error.
! @endwarning
!
! See also: [[VectorField_Initiate1]]

INTERFACE
  MODULE SUBROUTINE VectorField_Initiate2( &
    obj, names, spaceCompo, fieldType, engine, fedof, geofedof)
    TYPE(VectorFieldPointer_), INTENT(INOUT) :: obj(:)
    !! pointers to the vector fields, none may be associated
    TYPE(String), INTENT(IN) :: names(:)
    !! names of the fields, same size as `obj`
    INTEGER(I4B), INTENT(IN) :: spaceCompo(:)
    !! number of space components of each field, same size as `obj`
    INTEGER(I4B), INTENT(IN) :: fieldType(:)
    !! field type of each field, same size as `obj`
    TYPE(String), INTENT(IN) :: engine(:)
    !! engine of each field, same size as `obj`
    TYPE(FEDOFPointer_), INTENT(IN) :: fedof(:), geofedof(:)
    !! degrees of freedom of each field and of its geometry,
    !! same size as `obj`, every pointer must point to a target
  END SUBROUTINE VectorField_Initiate2
END INTERFACE

INTERFACE InitiateVectorFields
  MODULE PROCEDURE VectorField_Initiate2
END INTERFACE InitiateVectorFields

!----------------------------------------------------------------------------
!                                               Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date:  2023-12-16
! summary: Initiate several space-time vector fields that share one setup
!
! Allocates and initiates the space-time vector fields in `obj`.
! All fields use the same `spaceCompo`, `timeCompo`, `fieldType`,
! `engine`, `fedof` and `geofedof`. The names differ.
!
! This is a module routine. It is not a method of [[STVectorField_]].
! Use the generic name `InitiateSTVectorFields`.
!
! @warning
! This routine is not implemented yet.
! It does not touch `obj`.
! A debug build raises an error.
! @endwarning
!
! See also: [[STVectorField_Initiate2]]

INTERFACE
  MODULE SUBROUTINE STVectorField_Initiate1( &
    obj, names, spaceCompo, timeCompo, fieldType, engine, fedof, geofedof)
    TYPE(STVectorFieldPointer_), INTENT(INOUT) :: obj(:)
    !! pointers to the fields, none may be associated
    TYPE(String), INTENT(IN) :: names(:)
    !! names of the fields, `SIZE(names)` must not exceed `SIZE(obj)`
    INTEGER(I4B), INTENT(IN) :: spaceCompo
    !! number of space components of all fields
    INTEGER(I4B), INTENT(IN) :: timeCompo
    !! number of time components of all fields
    INTEGER(I4B), INTENT(IN) :: fieldType
    !! field type of all fields, see [[AbstractNodeField_]]
    CHARACTER(*), INTENT(IN) :: engine
    !! engine of all fields, for example `"NATIVE_SERIAL"`
    CLASS(FEDOF_), TARGET, INTENT(IN) :: fedof, geofedof
    !! degrees of freedom of the field and of the geometry
  END SUBROUTINE STVectorField_Initiate1
END INTERFACE

INTERFACE InitiateSTVectorFields
  MODULE PROCEDURE STVectorField_Initiate1
END INTERFACE InitiateSTVectorFields

!----------------------------------------------------------------------------
!                                               Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date:  2023-12-16
! summary: Initiate several space-time vector fields with individual setups
!
! Allocates and initiates the space-time vector fields in `obj`.
! Field `ii` uses `names(ii)`, `spaceCompo(ii)`, `timeCompo(ii)`,
! `fieldType(ii)`, `engine(ii)`, `fedof(ii)` and `geofedof(ii)`.
!
! This is a module routine. It is not a method of [[STVectorField_]].
! Use the generic name `InitiateSTVectorFields`.
!
! @warning
! This routine is not implemented yet.
! It does not touch `obj`.
! A debug build raises an error.
! @endwarning
!
! See also: [[STVectorField_Initiate1]]

INTERFACE
  MODULE SUBROUTINE STVectorField_Initiate2( &
    obj, names, spaceCompo, timeCompo, fieldType, engine, fedof, geofedof)
    TYPE(STVectorFieldPointer_), INTENT(INOUT) :: obj(:)
    !! pointers to the fields, none may be associated
    TYPE(String), INTENT(IN) :: names(:)
    !! names of the fields, same size as `obj`
    INTEGER(I4B), INTENT(IN) :: spaceCompo(:)
    !! number of space components of each field, same size as `obj`
    INTEGER(I4B), INTENT(IN) :: timeCompo(:)
    !! number of time components of each field, same size as `obj`
    INTEGER(I4B), INTENT(IN) :: fieldType(:)
    !! field type of each field, same size as `obj`
    TYPE(String), INTENT(IN) :: engine(:)
    !! engine of each field, same size as `obj`
    TYPE(FEDOFPointer_), INTENT(IN) :: fedof(:), geofedof(:)
    !! degrees of freedom of each field and of its geometry,
    !! same size as `obj`, every pointer must point to a target
  END SUBROUTINE STVectorField_Initiate2
END INTERFACE

INTERFACE InitiateSTVectorFields
  MODULE PROCEDURE STVectorField_Initiate2
END INTERFACE InitiateSTVectorFields

!----------------------------------------------------------------------------
!                                               Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-03-29
! summary: Initiate several matrix fields that share one setup
!
! Allocates and initiates the matrix fields in `obj`.
! All fields use the same `matrixProps`, `spaceCompo`, `timeCompo`,
! `fieldType`, `engine`, `fedof` and `geofedof`. The names differ.
!
! This is a module routine. It is not a method of [[MatrixField_]].
! Use the generic name `InitiateMatrixFields`.
!
! @warning
! This routine is not implemented yet.
! It does not touch `obj`.
! A debug build raises an error.
! @endwarning
!
! See also: [[MatrixField_Initiate2]]

INTERFACE
  MODULE SUBROUTINE MatrixField_Initiate1( &
    obj, names, matrixProps, spaceCompo, timeCompo, fieldType, engine, &
    fedof, geofedof)
    TYPE(MatrixFieldPointer_), INTENT(INOUT) :: obj(:)
    !! pointers to the matrix fields, none may be associated
    TYPE(String), INTENT(IN) :: names(:)
    !! names of the fields, `SIZE(names)` must not exceed `SIZE(obj)`
    CHARACTER(*), INTENT(IN) :: matrixProps
    !! matrix properties of all fields, see [[AbstractMatrixField_]]
    INTEGER(I4B), INTENT(IN) :: spaceCompo
    !! number of space components of all fields
    INTEGER(I4B), INTENT(IN) :: timeCompo
    !! number of time components of all fields
    INTEGER(I4B), INTENT(IN) :: fieldType
    !! field type of all fields, see [[AbstractNodeField_]]
    CHARACTER(*), INTENT(IN) :: engine
    !! engine of all fields, for example `"NATIVE_SERIAL"`
    CLASS(FEDOF_), TARGET, INTENT(IN) :: fedof, geofedof
    !! degrees of freedom of the field and of the geometry
  END SUBROUTINE MatrixField_Initiate1
END INTERFACE

INTERFACE InitiateMatrixFields
  MODULE PROCEDURE MatrixField_Initiate1
END INTERFACE InitiateMatrixFields

!----------------------------------------------------------------------------
!                                               Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-03-29
! summary: Initiate several matrix fields with individual setups
!
! Allocates and initiates the matrix fields in `obj`.
! Field `ii` uses `names(ii)`, `matrixProps(ii)`, `spaceCompo(ii)`,
! `timeCompo(ii)`, `fieldType(ii)`, `engine(ii)`, `fedof(ii)` and
! `geofedof(ii)`.
!
! This is a module routine. It is not a method of [[MatrixField_]].
! Use the generic name `InitiateMatrixFields`.
!
! @warning
! This routine is not implemented yet.
! It does not touch `obj`.
! A debug build raises an error.
! @endwarning
!
! See also: [[MatrixField_Initiate1]]

INTERFACE
  MODULE SUBROUTINE MatrixField_Initiate2( &
    obj, names, matrixProps, spaceCompo, timeCompo, fieldType, engine, &
    fedof, geofedof)
    TYPE(MatrixFieldPointer_), INTENT(INOUT) :: obj(:)
    !! pointers to the matrix fields, none may be associated
    TYPE(String), INTENT(IN) :: names(:)
    !! names of the fields, same size as `obj`
    TYPE(String), INTENT(IN) :: matrixProps(:)
    !! matrix properties of each field, same size as `obj`
    INTEGER(I4B), INTENT(IN) :: spaceCompo(:)
    !! number of space components of each field, same size as `obj`
    INTEGER(I4B), INTENT(IN) :: timeCompo(:)
    !! number of time components of each field, same size as `obj`
    INTEGER(I4B), INTENT(IN) :: fieldType(:)
    !! field type of each field, same size as `obj`
    TYPE(String), INTENT(IN) :: engine(:)
    !! engine of each field, same size as `obj`
    TYPE(FEDOFPointer_), INTENT(IN) :: fedof(:), geofedof(:)
    !! degrees of freedom of each field and of its geometry,
    !! same size as `obj`, every pointer must point to a target
  END SUBROUTINE MatrixField_Initiate2
END INTERFACE

INTERFACE InitiateMatrixFields
  MODULE PROCEDURE MatrixField_Initiate2
END INTERFACE InitiateMatrixFields

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE FieldFactory

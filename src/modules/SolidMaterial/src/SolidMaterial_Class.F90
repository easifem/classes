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

!> authors: Vikas Sharma, Ph. D.
! date: 27 Aug 2021
! summary: This module defines a class called [[SolidMaterial_]]
!
!# Introduction
!
! This module defines a class called [[SolidMaterial_]], which defines a
! solid material and its behavior. Other than defining the class,
! this module makes a routine called
! [[SolidMaterial_Class:SetSolidMaterialParam]] public.
! This routine can be used for setting the options in [[ParameterList_]]
! object.
!
! The material owns its `stressStrainModel`. `Deallocate` and the
! finalizer free it. `Initiate`, `ImportFromToml` and `IMPORT` free an old
! model first. `SetStressStrainModel` hands a model created elsewhere over
! to the material. `GetStressStrainModelPointer` and
! `GetInfinitesimalStrainModelPointer` give pointers that do not own the
! model: do not deallocate them.
!
! A material has at most one model. The inputs of the model are properties
! of the same material. `CheckModelInputs` checks this when the model is
! imported or handed over.
!
!@warning
! Do not copy a material with an intrinsic assignment: the copy would
! share the model, and both would free it.
!@endwarning
!
! Changes:
!   - 2026-12-02: the material owns its model (classes#663). `Deallocate`
!     frees it; new `SetStressStrainModel` and
!     `GetInfinitesimalStrainModelPointer`. In toml the key `name` of the
!     table of the model selects the model (classes#664).
!   - 2026-12-04: `CheckModelInputs`; `ImportFromToml` and
!     `SetStressStrainModel` call it.
!   - 2026-12-06: the material evaluates the parameters of its model at
!     points: `GetModelProps`, `GetTotalModelProps`,
!     `HasModelInputArgType`. `CheckModelInputs` keeps the function of
!     each input.

MODULE SolidMaterial_Class
USE AbstractDomain_Class, ONLY: AbstractDomain_
USE AbstractInfinitesimalStrainModel_Class, ONLY: &
  AbstractInfinitesimalStrainModel_
USE AbstractMaterial_Class, ONLY: AbstractMaterial_
USE AbstractSolidMechanicsModel_Class, ONLY: AbstractSolidMechanicsModel_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP, I4B, LGT
USE HDF5File_Class, ONLY: HDF5File_
USE MeshSelection_Class, ONLY: MeshSelection_, MeshSelectionPointer_
USE String_Class, ONLY: String
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_
USE UserFunction_Class, ONLY: UserFunctionPointer_

IMPLICIT NONE

PRIVATE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "SolidMaterial_Class"
#endif

PUBLIC :: SolidMaterial_
PUBLIC :: SolidMaterialPointer_
PUBLIC :: SolidMaterialDeallocate
PUBLIC :: SolidMaterialReallocate
PUBLIC :: AddSolidMaterial
PUBLIC :: GetSolidMaterialPointer
PUBLIC :: TypeSolidMaterial
PUBLIC :: SolidMaterialImportFromToml
PUBLIC :: SolidMaterialNamesFromToml

!----------------------------------------------------------------------------
!                                                            SolidMaterial_
!----------------------------------------------------------------------------

!> authors: Vikas Sharma, Ph. D.
! date: 1 Oct 2021
! summary: SolidMaterial class for material modeling of solids
!
! SolidMaterial class is a child of AbstractMaterial_.
! It is used for modeling the behavior of solids.

TYPE, EXTENDS(AbstractMaterial_) :: SolidMaterial_
  CLASS(AbstractSolidMechanicsModel_), POINTER :: stressStrainModel => NULL()
    !! stress strain behaviour of the solid; the material owns it
  TYPE(UserFunctionPointer_), ALLOCATABLE, PRIVATE :: modelInput(:)
    !! function of the property of each input of the model (not owning;
    !! null for an input without a property); set by `CheckModelInputs`
  LOGICAL(LGT), ALLOCATABLE, PRIVATE :: isModelInputGiven(:)
    !! the input has a property of the material
CONTAINS
  PRIVATE

  ! @ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  FINAL :: obj_Final

  ! @IOMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display

  ! @HDFMethods
  PROCEDURE, PUBLIC, PASS(obj) :: IMPORT => obj_Import
  PROCEDURE, PUBLIC, PASS(obj) :: Export => obj_Export

  ! @TomlMethods
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1

  ! @GetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: GetStressStrainModelPointer => &
    obj_GetStressStrainModelPointer
  !! Pointer to the model, not owning
  PROCEDURE, PUBLIC, PASS(obj) :: GetInfinitesimalStrainModelPointer => &
    obj_GetInfinitesimalStrainModelPointer
  !! Pointer to the model as an infinitesimal strain model, not owning

  ! @SetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: SetStressStrainModel => &
    obj_SetStressStrainModel
  !! Hand a model over to the material

  ! @ModelMethods
  PROCEDURE, PUBLIC, PASS(obj) :: CheckModelInputs => obj_CheckModelInputs
  !! Check that the inputs of the model are properties of the material
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalModelProps => &
    obj_GetTotalModelProps
  !! Number of parameters of the model
  PROCEDURE, PUBLIC, PASS(obj) :: HasModelInputArgType => &
    obj_HasModelInputArgType
  !! Is an input of the model a function of this kind of argument
  PROCEDURE, PUBLIC, PASS(obj) :: GetModelProps => obj_GetModelProps
  !! Parameters of the model at points
END TYPE SolidMaterial_

!----------------------------------------------------------------------------
!                                                       TypeSolidMaterial
!----------------------------------------------------------------------------

TYPE(SolidMaterial_), PARAMETER :: TypeSolidMaterial = SolidMaterial_()

!----------------------------------------------------------------------------
!                                                     SolidMaterialPointer_
!----------------------------------------------------------------------------

TYPE :: SolidMaterialPointer_
  CLASS(SolidMaterial_), POINTER :: ptr => NULL()
END TYPE SolidMaterialPointer_

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-24
! summary: This routine initiates the instance of `SolidMaterial`
!
!# Introduction
! This routine initiates the instance of `SolidMaterial_`.
! It reads the arguments and sets the options of `SolidMaterial`
!
!- `SolidMaterial/name`
!- `SolidMaterial/stresStrainModel`
!
! This routine calls the [[MaterialFactory:SolidMechanicsModelFactory]] to
! construct the [[SolidMaterial_:stressStrainModel]].
!
! The method first deallocates an old [[SolidMaterial_:stressStrainModel]]. An
! unknown model name raises a `[CONFIG ERROR]` and leaves the material
! without a model.
!
! This method does not initiate the stressStrainModel,
! after this method call, user should get the pointer of
! stressStrainModel and call Initiate method on it.
!
! Examples
!
! - [test 1](|classes|SolidMaterial/examples/Initiate_test_1.F90)
! - [test 2](|classes|SolidMaterial/examples/Initiate_test_2.F90)

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj, name, stressStrainModel)
    CLASS(SolidMaterial_), INTENT(INOUT) :: obj
    CHARACTER(*), INTENT(IN) :: name
    !! It is the name of the material
    CHARACTER(*), OPTIONAL, INTENT(IN) :: stressStrainModel
    !! Name of the child-class of `AbstractSolidMechanicsModel_`
    !! For example `LinearElasticModel`
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> authors: Vikas Sharma, Ph. D.
! date: 27 Aug 2021
! summary: This routine deallocates the instance
!
!# Introduction
!
! This routine deallocates the memory allocated to the instance of
! `SolidMaterial_`.
!
! It also deallocates [[SolidMaterial_:stressStrainModel]], which the
! material owns. A second call does nothing more.
!
! Examples
!
! - [test 1](|classes|SolidMaterial/examples/Deallocate_test_1.F90)
! - [test 3](|classes|SolidMaterial/examples/Deallocate_test_3.F90)

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(SolidMaterial_), INTENT(INOUT) :: obj
    !! solid material
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                    FreeStressStrainModel@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-02
! summary: Deallocate the model of the material (private)
!
! Calls the `Deallocate` of the model, deallocates it, and nullifies the
! pointer. It also forgets the functions of the inputs of the model. It
! does nothing if the material has no model.

INTERFACE
  MODULE SUBROUTINE SolidMaterialFreeModel(obj)
    CLASS(SolidMaterial_), INTENT(INOUT) :: obj
    !! solid material
  END SUBROUTINE SolidMaterialFreeModel
END INTERFACE

INTERFACE SolidMaterialDeallocate
  MODULE PROCEDURE obj_Deallocate
END INTERFACE SolidMaterialDeallocate

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary:  Deallocate the vector
!
! Examples
!
! - [test 2](|classes|SolidMaterial/examples/Deallocate_test_2.F90)

INTERFACE
  MODULE SUBROUTINE Deallocate_Vector(obj)
    TYPE(SolidMaterial_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
  END SUBROUTINE Deallocate_Vector
END INTERFACE

INTERFACE SolidMaterialDeallocate
  MODULE PROCEDURE Deallocate_Vector
END INTERFACE SolidMaterialDeallocate

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary:  Deallocate the vector of pointer
!
! Examples
!
! - [test 2](|classes|SolidMaterial/examples/Deallocate_test_2.F90)

INTERFACE
  MODULE SUBROUTINE Deallocate_Ptr_Vector(obj)
    TYPE(SolidMaterialPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
  END SUBROUTINE Deallocate_Ptr_Vector
END INTERFACE

INTERFACE SolidMaterialDeallocate
  MODULE PROCEDURE Deallocate_Ptr_Vector
END INTERFACE SolidMaterialDeallocate

!----------------------------------------------------------------------------
!                                              Reallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary:  Reallocate the vector
!
! Examples
!
! - [test 1](|classes|SolidMaterial/examples/Reallocate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE Reallocate_Vector(obj, tsize)
    TYPE(SolidMaterial_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    INTEGER(I4B), INTENT(IN) :: tsize
  END SUBROUTINE Reallocate_Vector
END INTERFACE

INTERFACE SolidMaterialReallocate
  MODULE PROCEDURE Reallocate_Vector
END INTERFACE SolidMaterialReallocate

!----------------------------------------------------------------------------
!                                              Reallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary:  Reallocate the vector of pointer
!
! Examples
!
! - [test 1](|classes|SolidMaterial/examples/Reallocate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE Reallocate_Ptr_Vector(obj, tsize)
    TYPE(SolidMaterialPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    INTEGER(I4B), INTENT(IN) :: tsize
  END SUBROUTINE Reallocate_Ptr_Vector
END INTERFACE

INTERFACE SolidMaterialReallocate
  MODULE PROCEDURE Reallocate_Ptr_Vector
END INTERFACE SolidMaterialReallocate

!----------------------------------------------------------------------------
!                                                   Final@ConstructorMethods
!----------------------------------------------------------------------------

!> authors: Vikas Sharma, Ph. D.
! date: 27 Aug 2021
! summary: This routine deallocates the instance

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(SolidMaterial_), INTENT(INOUT) :: obj
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                 AddSolidMaterial@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-24
! summary:  Add a solid material to the vector of SolidMaterialPointer_
!
!# Introduction
!
! This routine adds a solid material to the vector of SolidMaterialPointer_.
! It uses the [[MaterialFactory:SolidMaterialFactory]] to get the
! correct SolidMaterial_ pointer and set it to
! obj(materialNo)%ptr.
! If region and solidMaterialToMesh are provided,
! then it sets solidMaterialToMesh(materialNo) = region.
!
! Note that this method will not initiate obj(materialNo)%ptr
! After this call user has to call Initiate method on it
!
! Without materialName the routine only sets the region, so it can be
! called again for a material that already exists. In debug builds it
! checks `materialNo` against `tMaterials`, against the size of
! `solidMaterialToMesh` when a region is set, and, when a material is
! added, against the size of `obj` and that `obj(materialNo)` is free.
!
! Changes:
!   - 2026-12-18: Setting only the region no longer fails the debug
!     check of `obj(materialNo)` (#1284).
!
! Examples
!
! - [test 1](|classes|SolidMaterial/examples/AddSolidMaterial_test_1.F90)
! - [test 2](|classes|SolidMaterial/examples/AddSolidMaterial_test_2.F90)
! - [test 3](|classes|SolidMaterial/examples/AddSolidMaterial_test_3.F90)
!   set only the region of an existing material

INTERFACE
  MODULE SUBROUTINE obj_AddSolidMaterial( &
    obj, tMaterials, materialNo, materialName, solidMaterialToMesh, &
    region)
    TYPE(SolidMaterialPointer_), INTENT(INOUT) :: obj(:)
    INTEGER(I4B), INTENT(IN) :: tMaterials
    INTEGER(I4B), INTENT(IN) :: materialNo
    CHARACTER(*), OPTIONAL, INTENT(IN) :: materialName
    !! Name of the material
    !! If it is provided then we call SolidMaterialFactory to
    !! get a correct SolidMaterial_ pointer and
    !! set it to obj(materialNo)%ptr
    TYPE(MeshSelection_), OPTIONAL, INTENT(IN) :: region
    !! If region is present then it is set to the solidMaterialToMesh
    TYPE(MeshSelection_), OPTIONAL, INTENT(INOUT) :: solidMaterialToMesh(:)
    ! If solidMaterialToMesh is provided, then we check if region is present.
    ! If both are present, the we set
    ! solidMaterialToMesh(materialNo) = region
  END SUBROUTINE obj_AddSolidMaterial
END INTERFACE

INTERFACE AddSolidMaterial
  MODULE PROCEDURE obj_AddSolidMaterial
END INTERFACE AddSolidMaterial

!----------------------------------------------------------------------------
!                                         GetSolidMaterialPointer@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-08
! summary:  Get a solid material pointer
!
! Examples
!
! - [test 1](|classes|SolidMaterial/examples/GetSolidMaterialPointer_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetSolidMaterialPointer(obj, materialNo) RESULT(ans)
    TYPE(SolidMaterialPointer_), INTENT(INOUT) :: obj(:)
    INTEGER(I4B), INTENT(IN) :: materialNo
    CLASS(SolidMaterial_), POINTER :: ans
  END FUNCTION obj_GetSolidMaterialPointer
END INTERFACE

INTERFACE GetSolidMaterialPointer
  MODULE PROCEDURE obj_GetSolidMaterialPointer
END INTERFACE GetSolidMaterialPointer

!----------------------------------------------------------------------------
!                                     GetStressStrainModelPointer@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-02-10
! summary: Get stressStrainModel pointer
!
! The result points to [[SolidMaterial_:stressStrainModel]], or is null if
! the material has no model. The material keeps owning the model: do not
! deallocate the result.
!
! Examples
!
! - [test 1](|classes|SolidMaterial/examples/GetStressStrainModelPointer_test_1.F90)
! - [test 2](|classes|SolidMaterial/examples/GetStressStrainModelPointer_test_2.F90)

INTERFACE
  MODULE FUNCTION obj_GetStressStrainModelPointer(obj) RESULT(ans)
    CLASS(SolidMaterial_), INTENT(IN) :: obj
    !! solid material
    CLASS(AbstractSolidMechanicsModel_), POINTER :: ans
    !! the model, or null
  END FUNCTION obj_GetStressStrainModelPointer
END INTERFACE

!----------------------------------------------------------------------------
!                              GetInfinitesimalStrainModelPointer@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-02
! summary: Pointer to the model as an infinitesimal strain model
!
! The result points to [[SolidMaterial_:stressStrainModel]] if it is an
! `AbstractInfinitesimalStrainModel_`, otherwise it is null. The material
! keeps owning the model: do not deallocate the result.
!
! Examples
!
! - [test 1](|classes|SolidMaterial/examples/GetInfinitesimalStrainModelPointer_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetInfinitesimalStrainModelPointer(obj) RESULT(ans)
    CLASS(SolidMaterial_), INTENT(IN) :: obj
    !! solid material
    CLASS(AbstractInfinitesimalStrainModel_), POINTER :: ans
    !! the model, or null
  END FUNCTION obj_GetInfinitesimalStrainModelPointer
END INTERFACE

!----------------------------------------------------------------------------
!                                          SetStressStrainModel@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-02
! summary: Hand a model over to the material
!
! The material deallocates its old model and takes `model`: from now on the
! material owns it and frees it in `Deallocate`. On return `model` is null.
! A kernel uses it for a model that it creates and configures itself, for
! example with `InfinitesimalStrainModelFactory` and the model's
! `ImportFromToml`.
!
! Examples
!
! - [test 1](|classes|SolidMaterial/examples/SetStressStrainModel_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetStressStrainModel(obj, model)
    CLASS(SolidMaterial_), INTENT(INOUT) :: obj
    !! solid material
    CLASS(AbstractSolidMechanicsModel_), POINTER, INTENT(INOUT) :: model
    !! model to hand over; null on return
  END SUBROUTINE obj_SetStressStrainModel
END INTERFACE

!----------------------------------------------------------------------------
!                                            CheckModelInputs@ModelMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-04
! summary: Check that the inputs of the model are properties of the material
!
! The model names a property of the material for each of its inputs. An
! example is `youngsModulusName = "E"` in the toml table of the model. For
! each input of the model the method checks that:
!
! - a required input has a property name;
! - the material has a property with this name;
! - the property gives as many values as the input needs: 1 for a
!   `Scalar`, `numReturns` for a `Vector`, the product of `returnShape`
!   for a `Matrix`.
!
! Each failure is a `[CONFIG ERROR]`, also in Release builds. A given input
! that the model does not use gives a warning. The method keeps the
! function of each input that passes; `GetModelProps` evaluates them. The method does nothing if
! the material has no model or a model outside the infinitesimal strain
! family. `ImportFromToml` and `SetStressStrainModel` call it. The rules of
! a kernel, for example the kinds of properties it accepts, stay in the
! kernel.
!
! Examples
!
! - [test 1](|classes|SolidMaterial/examples/CheckModelInputs_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_CheckModelInputs(obj)
    CLASS(SolidMaterial_), INTENT(INOUT) :: obj
    !! solid material with its model
  END SUBROUTINE obj_CheckModelInputs
END INTERFACE

!----------------------------------------------------------------------------
!                                          GetTotalModelProps@ModelMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-06
! summary: Number of parameters of the model
!
! Returns `GetTotalProps` of the model, the size of `props`. It is 0 if the
! material has no model or a model outside the infinitesimal strain
! family.
!
! Examples
!
! - [test 1](|classes|SolidMaterial/examples/GetTotalModelProps_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetTotalModelProps(obj) RESULT(ans)
    CLASS(SolidMaterial_), INTENT(IN) :: obj
    !! solid material
    INTEGER(I4B) :: ans
    !! number of parameters of the model
  END FUNCTION obj_GetTotalModelProps
END INTERFACE

!----------------------------------------------------------------------------
!                                        HasModelInputArgType@ModelMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-06
! summary: Is an input of the model a function of this kind of argument
!
! True if a property that the model takes as an input is a function with
! this `argType`, for example `TypeFieldOpt%space`. A kernel uses it to
! know whether the parameters vary in space. It also uses it to refuse
! kinds of functions that it does not support. False before `CheckModelInputs` and
! for a material without a model.
!
! Examples
!
! - [test 1](|classes|SolidMaterial/examples/HasModelInputArgType_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_HasModelInputArgType(obj, argType) RESULT(ans)
    CLASS(SolidMaterial_), INTENT(IN) :: obj
    !! solid material
    INTEGER(I4B), INTENT(IN) :: argType
    !! kind of argument, a value of `TypeFieldOpt`
    LOGICAL(LGT) :: ans
    !! true if an input property has this kind of argument
  END FUNCTION obj_HasModelInputArgType
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetModelProps@ModelMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-06
! summary: Parameters of the model at points
!
! For each point `xij(:, ip)` the method evaluates the properties of the
! inputs of the model. It converts them with `PropsFromInput` of the model
! and checks them with `ValidateProps`. The parameters of point `ip` are
! `ans(1:nrow, ip)`, with `nrow = GetTotalModelProps()` and `ncol` the
! number of points.
!
! The method raises no error. `nbad` counts the points whose values the
! model refuses, and `msg` gives the reason at the first of them. The
! caller decides how to report them. Without a model, or before
! `CheckModelInputs`, `nrow` is 0.
!
! A property that is a function of space gets `(x, y, z, t)` at each
! point, with a dummy `t = 0`, as in the BC classes. So its `numArgs`
! may be 3 or 4.
!
! Changes:
!   - 2026-12-19: A function of space gets `(x, y, z, t)`, so
!     `numArgs = 4` works; before it got only `(x, y, z)` (#1750).
!
! Examples
!
! - [test 1](|classes|SolidMaterial/examples/GetModelProps_test_1.F90)
! - [test 2](|classes|SolidMaterial/examples/GetModelProps_test_2.F90)
!   a function of space with `numArgs = 4`

INTERFACE
  MODULE SUBROUTINE obj_GetModelProps(obj, xij, ans, nrow, ncol, nbad, msg)
    CLASS(SolidMaterial_), INTENT(IN) :: obj
    !! solid material with its model
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! coordinates of the points, one column per point
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! parameters, one column per point; at least nrow x ncol
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of parameters
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of points
    INTEGER(I4B), INTENT(OUT) :: nbad
    !! number of points whose values the model refuses
    CHARACTER(:), ALLOCATABLE, INTENT(OUT) :: msg
    !! reason at the first refused point, empty if none
  END SUBROUTINE obj_GetModelProps
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Import@HDFMethods
!----------------------------------------------------------------------------

!> authors: Vikas Sharma, Ph. D.
! date: 27 Aug 2021
! summary: Import the solid material from an HDF5 file
!
! Reads a solid material that [[SolidMaterial_:Export]] wrote under
! `group`: the name, the properties and the stress-strain model. It
! creates the model with `SolidMechanicsModelFactory` from the name in
! `group/stressStrainModel/StringR0/className`. The model stays null if it
! is not in the file.
!
! @note
! Call `DEALLOCATE` on an initiated `obj` first.
! @endnote
!
! Changes:
!   - 2026-12-21: Creates the stress-strain model from its class name,
!     easifem/classes#1293
!
! Examples
!
! - [test 1](|classes|SolidMaterial/examples/Export_test_1.F90)
! - [test 2](|classes|SolidMaterial/examples/Export_test_2.F90)
!
! See also: [[SolidMaterial_:Export]]

INTERFACE
  MODULE SUBROUTINE obj_Import(obj, hdf5, group)
    CLASS(SolidMaterial_), INTENT(INOUT) :: obj
    !! solid material
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! open HDF5 file with read access
    CHARACTER(*), INTENT(IN) :: group
    !! group that holds the material
  END SUBROUTINE obj_Import
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Export@HDFMethods
!----------------------------------------------------------------------------

!> authors: Vikas Sharma, Ph. D.
! date: 27 Aug 2021
! summary: Export the solid material to an HDF5 file
!
! Writes the name and the properties of the material under `group`, see
! [[AbstractMaterialExport]]. If the stress-strain model is associated, it
! writes the name of its class to
! `group/stressStrainModel/StringR0/className` and calls its `Export`
! with `group/stressStrainModel`.
!
! The linear elastic models and the four elastoplastic models have an
! `Export`.
!
! Changes:
!   - 2026-12-21: Writes the class name of the model, easifem/classes#1293
!   - 2026-12-22: The elastoplastic models have an `Export`
!
! Examples
!
! - [test 1](|classes|SolidMaterial/examples/Export_test_1.F90)
! - [test 2](|classes|SolidMaterial/examples/Export_test_2.F90)
!
! See also: [[SolidMaterial_:Import]]

INTERFACE
  MODULE SUBROUTINE obj_Export(obj, hdf5, group)
    CLASS(SolidMaterial_), INTENT(IN) :: obj
    !! solid material
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! open HDF5 file with write access
    CHARACTER(*), INTENT(IN) :: group
    !! group in which the material is written
  END SUBROUTINE obj_Export
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> authors: Vikas Sharma, Ph. D.
! date: 27 Aug 2021
! summary: This routine displays the content of the instance
!
! Examples
!
! - [test 1](|classes|SolidMaterial/examples/Display_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitNo)
    CLASS(SolidMaterial_), INTENT(INOUT) :: obj
    CHARACTER(*), INTENT(IN) :: msg
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                  ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary:  Initiate SolidMaterial_ from the toml table
!
! The value of `stressStrainModel` names a table inside the table of the
! material. Its key `name` selects the model (default: the name of the
! table), and the model reads the table. Without `stressStrainModel` the
! material has no model. After the import `CheckModelInputs` checks that
! the inputs of the model are properties of the material.
!
!```toml
![solid1]
!name = "steel"
!propNames = ["E", "nu"]
!stressStrainModel = "model1"
!
![solid1.model1]
!name = "vonMises"
!youngsModulusName = "E"
!poissonRatioName = "nu"
!```
!
! Examples
!
! - [test 1](|classes|SolidMaterial/examples/ImportFromToml_test_1.F90)
! - [test 4](|classes|SolidMaterial/examples/ImportFromToml_test_4.F90)

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table, region, dom)
    CLASS(SolidMaterial_), INTENT(INOUT) :: obj
    TYPE(toml_table), INTENT(INOUT) :: table
    TYPE(MeshSelection_), OPTIONAL, INTENT(INOUT) :: region
    CLASS(AbstractDomain_), OPTIONAL, INTENT(IN) :: dom
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                   ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary:  Initiate param from the toml table
!
! This routine initiates several SolidMaterialPointer_ objects from the
! sub-tables of `table`.
!
! For each name in `materialNames` it reads the sub-table of that name.
! A name without its sub-table is a user error: a debug build raises an
! error and returns, with `tsize` the number of materials read before
! it. A release build does not check it.
!
! A solid table can also give the 2D settings of its region:
!
! - `thickness`: the thickness of the region, a positive real;
! - `isPlaneStrain`: true for plane strain, false for plane stress.
!
! The routine gives them in the optional arrays `thickness` and
! `isPlaneStrain`. On entry the arrays hold the defaults of the kernel.
! An entry changes only if the table of its solid has the key. The
! material does not store these values: they belong to the region, and
! the kernel keeps them, as it keeps `region`.
!
! A debug build checks them. Each case raises an error and returns,
! with `tsize` the number of materials read before:
!
! - an array has fewer entries than `materialNames`;
! - a thickness is not positive;
! - `dom` is present, it is not 2D, and a table has one of the keys.
!
!```toml
![kernel.wall]
!name = "wall"
!propNames = ["massDensity"]
!isPlaneStrain = false
!thickness = 0.2
!```
!
! Changes:
!   - 2026-12-18: A missing sub-table is an error; `tsize` counts the
!     materials read (#1285).
!   - 2026-12-24: New optional arguments `thickness` and `isPlaneStrain`
!     give the keys of the same names of each solid table (#1978).
!
! Examples
!
! - [test 2](|classes|SolidMaterial/examples/ImportFromToml_test_2.F90)
! - [test 5](|classes|SolidMaterial/examples/ImportFromToml_test_5.F90)
!   a name without its sub-table
! - [test 6](|classes|SolidMaterial/examples/ImportFromToml_test_6.F90)
!   `thickness` and `isPlaneStrain`
! - [test 7](|classes|SolidMaterial/examples/ImportFromToml_test_7.F90)
!   checks of `thickness` and `isPlaneStrain`

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2(obj, table, materialNames, tsize, &
                                        region, dom, thickness, &
                                        isPlaneStrain)
    TYPE(SolidMaterialPointer_), INTENT(INOUT) :: obj(:)
    !! Should be allocated outside
    !! The size should be atleast size of materialNames
    TYPE(toml_table), INTENT(INOUT) :: table
    !! Toml table to returned
    TYPE(String), INTENT(IN) :: materialNames(:)
    !! Material names that will be read from the toml table
    !! It should be provided by the user
    !! In the table we will look for nodes with these names
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of materials read; SIZE(materialNames) when all are found
    TYPE(MeshSelectionPointer_), OPTIONAL, INTENT(INOUT) :: region(:)
    !! It should be allocated outside
    !! The size of regions should be alteast size of materialNames
    CLASS(AbstractDomain_), OPTIONAL, INTENT(IN) :: dom
    !! Domain to which the materials belong
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: thickness(:)
    !! on entry the default thickness of each solid; on exit the key
    !! `thickness` of the table of the solid, if it has one
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isPlaneStrain(:)
    !! on entry the default of each solid; on exit the key
    !! `isPlaneStrain` of the table of the solid, if it has one
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

INTERFACE SolidMaterialImportFromToml
  MODULE PROCEDURE obj_ImportFromToml2
END INTERFACE SolidMaterialImportFromToml

!----------------------------------------------------------------------------
!                                                   ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary:  Initiate kernel from the toml file
!
! The routine reads the table `tomlName` of the toml file, and the
! names of its solids from the key `solidMaterialNames`. Then it calls
! [[obj_ImportFromToml2]] with them.
!
! `thickness` and `isPlaneStrain` are those of [[obj_ImportFromToml2]].
! Give them with at least as many entries as `solidMaterialNames`, and
! fill them with the defaults of the kernel.
!
! Changes:
!   - 2026-12-24: New optional arguments `thickness` and `isPlaneStrain`
!     (#1978).
!
! Examples
!
! - [test 3](|classes|SolidMaterial/examples/ImportFromToml_test_3.F90)
! - [test 6](|classes|SolidMaterial/examples/ImportFromToml_test_6.F90)
!   `thickness` and `isPlaneStrain`

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml3(obj, tomlName, afile, filename, &
                                        printToml, tsize, region, dom, &
                                        thickness, isPlaneStrain)
    TYPE(SolidMaterialPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    CHARACTER(*), INTENT(IN) :: tomlName
    !! tomlName
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! Text file to read the toml file
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! Name of the toml file
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! See docs of `obj_ImportFromToml2`
    TYPE(MeshSelectionPointer_), OPTIONAL, ALLOCATABLE, INTENT(INOUT) :: &
      region(:)
    !! It should be allocated outside
    !! The size of region should be alteast size of materialNames
    CLASS(AbstractDomain_), OPTIONAL, INTENT(IN) :: dom
    !! Domain to which the materials belong
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: thickness(:)
    !! see [[obj_ImportFromToml2]]
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isPlaneStrain(:)
    !! see [[obj_ImportFromToml2]]
  END SUBROUTINE obj_ImportFromToml3
END INTERFACE

INTERFACE SolidMaterialImportFromToml
  MODULE PROCEDURE obj_ImportFromToml3
END INTERFACE SolidMaterialImportFromToml

!----------------------------------------------------------------------------
!                                              ReadSolidMaterialNamesFromToml
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-30
! summary:  Read solidMaterialNames from the toml table
!
!# Introduction
!
! This routine reads the solidMaterialNames (a String) from the toml table
! It will reallocate materialNames and return the size of it in tsize.
!
! Then you can allocate a vector of SolidMaterialPointer_ with tsize
! Then you can call SolidMaterialImportFromToml to read the materials
!
! Your toml table looks something like the following (For details
! see SolidMaterial2.toml):
!
! ```toml
! solidMaterialNames = ['solid1', 'solid2', 'solid3']
! # other data
! ```
!
! To read SolidMaterial2.toml you will do the following tasks:
!
! 1. CALL ReadSolidMaterialNamesFromToml(table, materialNames, tsize)
! 2. ALLOCATE(obj(tsize), region(tsize))
! 3. CALL SolidMaterialImportFromToml(obj,table,materialNames,tsize,&
!                                     region,dom)
!
! Examples
!
! - [test 1](|classes|SolidMaterial/examples/SolidMaterialNamesFromToml_test_1.F90)

INTERFACE
  MODULE SUBROUTINE SolidMaterialNamesFromToml(table, materialNames, &
                                               tsize)
    TYPE(toml_table), INTENT(INOUT) :: table
    TYPE(String), ALLOCATABLE, INTENT(INOUT) :: materialNames(:)
    !! materialNames to be read from the toml table
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Size of the materialNames
  END SUBROUTINE SolidMaterialNamesFromToml
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE SolidMaterial_Class

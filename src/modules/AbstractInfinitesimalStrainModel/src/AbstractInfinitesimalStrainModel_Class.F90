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

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Abstract class of infinitesimal strain constitutive models
!
! [[AbstractInfinitesimalStrainModel_]] is the contract between a finite
! element kernel and a constitutive model of infinitesimal strain solid
! mechanics. The kernel gives the strain, and the model returns the stress
! and the tangent. It extends [[AbstractSolidMechanicsModel_]] with the
! stress update that path-dependent models need.
!
! A model works on 3D Voigt vectors of size 6, in the order
! `[11, 22, 33, 12, 23, 13]`. Strains use the engineering shear. Kernels
! reduce the vectors to 2D and 1D with the Voigt forms of easifem base.
!
! A model holds no state and no number that varies in space. Every method
! that evaluates the model at a point receives the parameters of the point
! in `props`. The model object holds its law and its options. One object
! serves every point of a material.
!
! The values of the parameters belong to the material, not to the model.
! The model names its inputs with `GetInputName`. Its toml table gives, for
! each input, the name of a property of the material, under the key
! `<input>Name`. A kernel evaluates these properties at a point and calls
! `PropsFromInput`, which converts the input values to `props`.
!
! The contract assumes no elastic law. A model gives its elastic tangent
! and its reference moduli, which a kernel needs for damping, viscous
! boundaries and scales. Elastic models extend
! [[AbstractInfinitesimalStrainElasticModel_]], and elastoplastic models
! with the additive decomposition of the strain extend
! [[AbstractAdditiveElastoPlasticModel_]].
!
! The default parameters of the model are for use without a material, for
! example in a test. `SetDefaultProps` and the set methods of a model write
! them. The toml import does not.
!
! The state of a point comes in and goes out as arrays: stress, strain,
! plastic strain and internal variables. The plastic strain has 6
! components in plastic models (`IsPlastic`) and none in the others. In
! plastic models the first internal variable is the equivalent plastic
! strain.
!
! `Update` and the other point methods are PURE. They have no side effects.
! A kernel can call them again on the same state, and in parallel.
!
! Changes:
!   - 2026-11-25: renamed from `AbstractSmallStrainModel_`. The isotropic
!     elastic block, its inputs and its free functions moved to
!     [[LinearElasticModel_]].

MODULE AbstractInfinitesimalStrainModel_Class
USE AbstractSolidMechanicsModel_Class, ONLY: AbstractSolidMechanicsModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
USE tomlf, ONLY: toml_table

IMPLICIT NONE
PRIVATE

PUBLIC :: AbstractInfinitesimalStrainModel_
PUBLIC :: InfinitesimalStrainModelPointer_
PUBLIC :: AbstractInfinitesimalStrainModelDeallocate
PUBLIC :: AbstractInfinitesimalStrainModelDisplay
PUBLIC :: TypeInfinitesimalStrainModelOpt
PUBLIC :: MaterialPointContext_
PUBLIC :: AbstractInfinitesimalStrainModelValidateProps

!----------------------------------------------------------------------------
!                                                InfinitesimalStrainModelOpt_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Options and constants of infinitesimal strain models

TYPE :: InfinitesimalStrainModelOpt_
  INTEGER(I4B) :: elastic = 0
  !! info of an elastic update
  INTEGER(I4B) :: plastic = 1
  !! info of a plastic update on the smooth part of the yield surface
  INTEGER(I4B) :: apex = 2
  !! info of a plastic update at an apex or a corner of the yield surface
  INTEGER(I4B) :: failure = -1
  !! info of a failed update
  INTEGER(I4B) :: ninternalCommon = 1
  !! number of internal variables common to all plastic models
  INTEGER(I4B) :: indxEqPlasticStrain = 1
  !! index of the equivalent plastic strain in the internal variables
  INTEGER(I4B) :: nPlasticStrain = 6
  !! size of the plastic strain of plastic models (engineering Voigt)
  REAL(DFP) :: yieldTolerance = 1.0D-10
  !! relative tolerance of the yield function
END TYPE InfinitesimalStrainModelOpt_

TYPE(InfinitesimalStrainModelOpt_), PARAMETER :: &
  TypeInfinitesimalStrainModelOpt = InfinitesimalStrainModelOpt_()

!----------------------------------------------------------------------------
!                                                       MaterialPointContext_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Context of a material point, an optional argument of Update
!
! A kernel may give `Update` the time, the temperature and the place of
! the point. Most models do not need it.

TYPE :: MaterialPointContext_
  REAL(DFP) :: time = math%zero
  !! time at the end of the step
  REAL(DFP) :: timeIncrement = math%zero
  !! length of the step
  REAL(DFP) :: temperature = math%zero
  !! temperature at the point
  REAL(DFP) :: coord(3) = math%zero
  !! coordinates of the point
  INTEGER(I4B) :: globalElement = 0
  !! global number of the element of the point
  INTEGER(I4B) :: quadPoint = 0
  !! number of the quadrature point in the element
END TYPE MaterialPointContext_

!----------------------------------------------------------------------------
!                                           AbstractInfinitesimalStrainModel_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Abstract class of infinitesimal strain constitutive models

TYPE, ABSTRACT, EXTENDS(AbstractSolidMechanicsModel_) :: &
  AbstractInfinitesimalStrainModel_

  PRIVATE
  REAL(DFP), ALLOCATABLE :: defaultProps(:)
  !! parameters for use without a material, size GetTotalProps

  TYPE(String), ALLOCATABLE :: inputPropName(:)
  !! name of the property of the material for each input, size
  !! GetTotalInputs. An empty name marks an input without a property.

CONTAINS

  ! @ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Deallocate the data

  ! @IOMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the name, the parameters and the number of internal variables

  ! @SetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: ReallocateDefaultProps => &
    obj_ReallocateDefaultProps
  !! Allocate the default parameters with size GetTotalProps
  PROCEDURE, PUBLIC, PASS(obj) :: SetDefaultProps => obj_SetDefaultProps
  !! Set the default parameters
  PROCEDURE, PUBLIC, PASS(obj) :: SetData => obj_SetData
  !! Set the parameter data (the default parameters)
  PROCEDURE, PUBLIC, PASS(obj) :: SetInputPropName => obj_SetInputPropName
  !! Set the name of the property of the material for an input

  ! @GetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: GetDefaultProps => obj_GetDefaultProps
  !! Copy of the default parameters
  PROCEDURE, PUBLIC, PASS(obj) :: GetDefaultProps_ => obj_GetDefaultProps_
  !! Default parameters in a given array, without allocation
  PROCEDURE, PUBLIC, PASS(obj) :: IsTangentSymmetric => &
    obj_IsTangentSymmetric
  !! True if the consistent tangent is symmetric
  PROCEDURE, PUBLIC, PASS(obj) :: IsElasticityConstant => &
    obj_IsElasticityConstant
  !! True if the elastic tangent does not depend on the state
  PROCEDURE, PUBLIC, PASS(obj) :: GetElasticTangentAt => &
    obj_GetElasticTangentAt
  !! Elastic tangent at a given state
  PROCEDURE, PUBLIC, PASS(obj) :: IsStressLikeInternal => &
    obj_IsStressLikeInternal
  !! True if an internal variable has the unit of stress
  PROCEDURE, PUBLIC, PASS(obj) :: IsPlastic => obj_IsPlastic
  !! True if the model has a plastic strain
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetPlasticStrainSize => &
    obj_GetPlasticStrainSize
  !! Size of the plastic strain, 6 or 0
  PROCEDURE, PUBLIC, PASS(obj) :: InitializeInternal => &
    obj_InitializeInternal
  !! Initial internal variables from the initial stress
  PROCEDURE, PUBLIC, PASS(obj) :: ValidateProps => obj_ValidateProps
  !! Check the parameters of a point
  PROCEDURE, PUBLIC, PASS(obj) :: ValidateModel => obj_ValidateModel
  !! Check the model before use
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalInputs => obj_GetTotalInputs
  !! Number of inputs of the model
  PROCEDURE, PUBLIC, PASS(obj) :: GetInputSize => obj_GetInputSize
  !! Number of values of an input
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalInputValues => &
    obj_GetTotalInputValues
  !! Number of values of all inputs
  PROCEDURE, PUBLIC, PASS(obj) :: GetInputName => obj_GetInputName
  !! Name of an input
  PROCEDURE, PUBLIC, PASS(obj) :: IsInputRequired => obj_IsInputRequired
  !! True if the material must give an input
  PROCEDURE, PUBLIC, PASS(obj) :: IsInputUsed => obj_IsInputUsed
  !! True if the model reads a given input
  PROCEDURE, PUBLIC, PASS(obj) :: GetInputPropName => obj_GetInputPropName
  !! Name of the property of the material for an input
  PROCEDURE, PUBLIC, PASS(obj) :: PropsFromInput => obj_PropsFromInput
  !! Convert the values of the inputs at a point to props
  PROCEDURE, PUBLIC, PASS(obj) :: GetYieldFunction => obj_GetYieldFunction
  !! Value of the yield function
  PROCEDURE, PUBLIC, PASS(obj) :: GetDataSize => obj_GetDataSize
  !! Size of the parameter data
  PROCEDURE, PUBLIC, PASS(obj) :: GetData => obj_GetData
  !! Parameter data (the default parameters)
  PROCEDURE, PUBLIC, PASS(obj) :: UpdateData => obj_UpdateData
  !! Same as GetData

  ! @TomlMethods
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  !! Import the model from its toml table
  PROCEDURE, PUBLIC, PASS(obj) :: ImportOptionFromToml => &
    obj_ImportOptionFromToml
  !! Import the options of the model

  ! Deferred methods
  PROCEDURE(obj_GetTotalProps), DEFERRED, PUBLIC, PASS(obj) :: &
    GetTotalProps
  !! Number of parameters, the size of props
  PROCEDURE(obj_GetPropName), DEFERRED, PUBLIC, PASS(obj) :: GetPropName
  !! Name of a parameter
  PROCEDURE(obj_GetTotalInternal), DEFERRED, PUBLIC, PASS(obj) :: &
    GetTotalInternal
  !! Number of internal variables
  PROCEDURE(obj_GetInternalName), DEFERRED, PUBLIC, PASS(obj) :: &
    GetInternalName
  !! Name of an internal variable
  PROCEDURE(obj_Update), DEFERRED, PUBLIC, PASS(obj) :: Update
  !! Stress update and consistent tangent
  PROCEDURE(obj_GetElasticTangent), DEFERRED, PUBLIC, PASS(obj) :: &
    GetElasticTangent
  !! Elastic tangent of the parameters of a point
  PROCEDURE(obj_GetReferenceElasticParam), DEFERRED, PUBLIC, PASS(obj) :: &
    GetReferenceElasticParam
  !! Reference bulk and shear modulus
END TYPE AbstractInfinitesimalStrainModel_

!----------------------------------------------------------------------------
!                                            InfinitesimalStrainModelPointer_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Pointer to an infinitesimal strain model

TYPE :: InfinitesimalStrainModelPointer_
  CLASS(AbstractInfinitesimalStrainModel_), POINTER :: ptr => NULL()
  !! pointer to the model
END TYPE InfinitesimalStrainModelPointer_

!----------------------------------------------------------------------------
!                                               Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Deallocate the data
!
! Deallocates the default parameters and the data of the parent classes.
! Child classes call `AbstractInfinitesimalStrainModelDeallocate` in their own
! `Deallocate`.
!
! Examples
!
! - [test 1](|classes|AbstractInfinitesimalStrainModel/examples/Deallocate_test_1.F90)

INTERFACE AbstractInfinitesimalStrainModelDeallocate
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(AbstractInfinitesimalStrainModel_), INTENT(INOUT) :: obj
    !! model
  END SUBROUTINE obj_Deallocate
END INTERFACE AbstractInfinitesimalStrainModelDeallocate

!----------------------------------------------------------------------------
!                                                           Display@IOMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Display the name, the parameters and the internal variables
!
! First it calls `AbstractSolidMechanicsModelDisplay`, which prints
! `msg`, the initiation flag, the name and the plane flags. Then it prints
! every default parameter with its name, the number of internal variables
! and whether the tangent is symmetric. Child classes call
! `AbstractInfinitesimalStrainModelDisplay` and then print their options.
!
! Changes:
!   - 2026-12-18: `obj` is `INTENT(IN)` (#1245).
!   - 2026-12-18: Prints the initiation and plane flags through
!     `AbstractSolidMechanicsModelDisplay` (#1247).
!
! Examples
!
! - [test 1](|classes|AbstractInfinitesimalStrainModel/examples/Display_test_1.F90)

INTERFACE AbstractInfinitesimalStrainModelDisplay
  MODULE SUBROUTINE obj_Display(obj, msg, unitNo)
    CLASS(AbstractInfinitesimalStrainModel_), INTENT(IN) :: obj
    !! model
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed first
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit number, the screen if absent
  END SUBROUTINE obj_Display
END INTERFACE AbstractInfinitesimalStrainModelDisplay

!----------------------------------------------------------------------------
!                                           ReallocateDefaultProps@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Allocate the default parameters with size GetTotalProps
!
! Keeps the values that are already set, up to the new size. New entries
! are zero. A child class calls it after it sets its options, because the
! number of parameters may depend on them.
!
! Examples
!
! - [test 1](|classes|AbstractInfinitesimalStrainModel/examples/ReallocateDefaultProps_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_ReallocateDefaultProps(obj)
    CLASS(AbstractInfinitesimalStrainModel_), INTENT(INOUT) :: obj
    !! model
  END SUBROUTINE obj_ReallocateDefaultProps
END INTERFACE

!----------------------------------------------------------------------------
!                                                  SetDefaultProps@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Set the default parameters
!
! The size of `props` should be `GetTotalProps()`. The values are not
! checked; see [[obj_ValidateProps]].
!
! Examples
!
! - [test 1](|classes|AbstractInfinitesimalStrainModel/examples/SetDefaultProps_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetDefaultProps(obj, props)
    CLASS(AbstractInfinitesimalStrainModel_), INTENT(INOUT) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: props(:)
    !! parameters, size GetTotalProps
  END SUBROUTINE obj_SetDefaultProps
END INTERFACE

!----------------------------------------------------------------------------
!                                                          SetData@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Set the parameter data
!
! The data of a model are its default parameters. Same as
! [[obj_SetDefaultProps]].
!
! Examples
!
! - [test 1](|classes|AbstractInfinitesimalStrainModel/examples/SetData_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetData(obj, DATA)
    CLASS(AbstractInfinitesimalStrainModel_), INTENT(INOUT) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: DATA(:)
    !! parameters, size GetTotalProps
  END SUBROUTINE obj_SetData
END INTERFACE

!----------------------------------------------------------------------------
!                                                 SetInputPropName@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-24
! summary: Set the name of the property of the material for an input
!
! The toml import calls it for every key `<input>Name` of the table. An
! empty `name` marks the input as not given.
!
! Examples
!
! - [test 1](|classes|AbstractInfinitesimalStrainModel/examples/SetInputPropName_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetInputPropName(obj, indx, name)
    CLASS(AbstractInfinitesimalStrainModel_), INTENT(INOUT) :: obj
    !! model
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the input, 1 to GetTotalInputs
    CHARACTER(*), INTENT(IN) :: name
    !! name of the property of the material
  END SUBROUTINE obj_SetInputPropName
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetDefaultProps@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Copy of the default parameters
!
! Returns an empty array if the default parameters are not set.
!
! Examples
!
! - [test 1](|classes|AbstractInfinitesimalStrainModel/examples/GetDefaultProps_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_GetDefaultProps(obj) RESULT(ans)
    CLASS(AbstractInfinitesimalStrainModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), ALLOCATABLE :: ans(:)
    !! default parameters, size GetTotalProps
  END FUNCTION obj_GetDefaultProps
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetDefaultProps_@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Default parameters in a given array, without allocation
!
! Writes the default parameters to `ans(1:tsize)`. `tsize` is zero if they
! are not set.
!
! Examples
!
! - [test 1](|classes|AbstractInfinitesimalStrainModel/examples/GetDefaultProps__test_1.F90)

INTERFACE
  MODULE PURE SUBROUTINE obj_GetDefaultProps_(obj, ans, tsize)
    CLASS(AbstractInfinitesimalStrainModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! default parameters, size at least GetTotalProps
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written to ans
  END SUBROUTINE obj_GetDefaultProps_
END INTERFACE

!----------------------------------------------------------------------------
!                                               IsTangentSymmetric@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: True if the consistent tangent is symmetric
!
! By default, it returns true. Models with a non-associative flow rule
! override it and use the parameters of the point.
!
! Changes:
!   - 2026-11-24: takes `props`. The values of the parameters belong
!     to the material, so the model cannot answer without them.
!
! Examples
!
! - [test 1](|classes|AbstractInfinitesimalStrainModel/examples/IsTangentSymmetric_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_IsTangentSymmetric(obj, props) RESULT(ans)
    CLASS(AbstractInfinitesimalStrainModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: props(:)
    !! parameters of the point, size GetTotalProps
    LOGICAL(LGT) :: ans
    !! true if the tangent is symmetric
  END FUNCTION obj_IsTangentSymmetric
END INTERFACE

!----------------------------------------------------------------------------
!                                             IsElasticityConstant@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: True if the elastic tangent does not depend on the state
!
! By default, it returns true. Models with pressure dependent elasticity
! return false.
! A kernel then takes the elastic tangent from [[obj_GetElasticTangentAt]].
!
! Examples
!
! - [test 1](|classes|AbstractInfinitesimalStrainModel/examples/IsElasticityConstant_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_IsElasticityConstant(obj) RESULT(ans)
    CLASS(AbstractInfinitesimalStrainModel_), INTENT(IN) :: obj
    !! model
    LOGICAL(LGT) :: ans
    !! true if the elastic tangent is constant
  END FUNCTION obj_IsElasticityConstant
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetElasticTangentAt@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Elastic tangent at a given state
!
! By default, it returns [[obj_GetElasticTangent]]. Models with
! elasticity that depends on the state override it. A kernel uses it for
! an elastic stiffness at the committed state of a step.
!
! Examples
!
! - [test 1](|classes|AbstractInfinitesimalStrainModel/examples/GetElasticTangentAt_test_1.F90)

INTERFACE
  MODULE PURE SUBROUTINE obj_GetElasticTangentAt(obj, props, stress, &
                                                 internal, Ce)
    CLASS(AbstractInfinitesimalStrainModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: props(:)
    !! parameters of the point, size GetTotalProps
    REAL(DFP), INTENT(IN) :: stress(6)
    !! stress of the state
    REAL(DFP), INTENT(IN) :: internal(:)
    !! internal variables of the state
    REAL(DFP), INTENT(INOUT) :: Ce(6, 6)
    !! elastic tangent (3D Voigt, engineering shear strain)
  END SUBROUTINE obj_GetElasticTangentAt
END INTERFACE

!----------------------------------------------------------------------------
!                                             IsStressLikeInternal@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: True if an internal variable has the unit of stress
!
! Returns true if internal variable `indx` has the unit of stress. Examples
! are a back stress and a preconsolidation pressure. A kernel uses it to
! choose the scale of a perturbation in finite differences. It perturbs a
! stress like variable near zero relative to the stress, and the others
! relative to the strain.
!
! The default returns false for every internal variable. It does not look
! at the names. A model with stress like internal variables overrides it.
!
! Examples
!
! - [test 1](|classes|AbstractInfinitesimalStrainModel/examples/IsStressLikeInternal_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_IsStressLikeInternal(obj, indx) RESULT(ans)
    CLASS(AbstractInfinitesimalStrainModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the internal variable
    LOGICAL(LGT) :: ans
    !! true if the internal variable has the unit of stress
  END FUNCTION obj_IsStressLikeInternal
END INTERFACE

!----------------------------------------------------------------------------
!                                                        IsPlastic@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: True if the model has a plastic strain
!
! By default, it returns false. A plastic model returns true. Its
! `Update` then receives and returns a plastic strain of size 6.
!
! Examples
!
! - [test 1](|classes|AbstractInfinitesimalStrainModel/examples/IsPlastic_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_IsPlastic(obj) RESULT(ans)
    CLASS(AbstractInfinitesimalStrainModel_), INTENT(IN) :: obj
    !! model
    LOGICAL(LGT) :: ans
    !! true for a plastic model
  END FUNCTION obj_IsPlastic
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetPlasticStrainSize@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Size of the plastic strain
!
! Returns 6 for a plastic model ([[obj_IsPlastic]]) and 0 otherwise.
!
! Examples
!
! - [test 1](|classes|AbstractInfinitesimalStrainModel/examples/GetPlasticStrainSize_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_GetPlasticStrainSize(obj) RESULT(ans)
    CLASS(AbstractInfinitesimalStrainModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B) :: ans
    !! size of the plastic strain
  END FUNCTION obj_GetPlasticStrainSize
END INTERFACE

!----------------------------------------------------------------------------
!                                               InitializeInternal@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Initial internal variables from the initial stress
!
! A kernel calls it once for every quadrature point, after it sets the
! initial stress. The internal variables are zero on entry. Default: they
! stay zero and `info` is elastic.
!
! A model whose internal variables depend on the initial state sets them
! here, for example a preconsolidation pressure from OCR. A negative
! `info` means that the initial state is not admissible.
!
! Examples
!
! - [test 1](|classes|AbstractInfinitesimalStrainModel/examples/InitializeInternal_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_InitializeInternal(obj, props, stress, internal, &
                                           info)
    CLASS(AbstractInfinitesimalStrainModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: props(:)
    !! parameters of the point, size GetTotalProps
    REAL(DFP), INTENT(IN) :: stress(6)
    !! initial stress, tension positive
    REAL(DFP), INTENT(INOUT) :: internal(:)
    !! internal variables, size at least GetTotalInternal
    INTEGER(I4B), INTENT(OUT) :: info
    !! elastic, or a negative value if the state is not admissible
  END SUBROUTINE obj_InitializeInternal
END INTERFACE

!----------------------------------------------------------------------------
!                                                    ValidateProps@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Check the parameters of a point
!
! Returns `isok` false if a parameter is not admissible, and the reason in
! `msg`. Default: the moduli of [[obj_GetReferenceElasticParam]] must be
! positive. A model overrides it to check its own parameters. Its override
! can call `AbstractInfinitesimalStrainModelValidateProps` for the moduli.
!
! Examples
!
! - [test 1](|classes|AbstractInfinitesimalStrainModel/examples/ValidateProps_test_1.F90)

INTERFACE AbstractInfinitesimalStrainModelValidateProps
  MODULE PURE SUBROUTINE obj_ValidateProps(obj, props, isok, msg)
    CLASS(AbstractInfinitesimalStrainModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: props(:)
    !! parameters of the point, size GetTotalProps
    LOGICAL(LGT), INTENT(OUT) :: isok
    !! false if a parameter is not admissible
    CHARACTER(:), ALLOCATABLE, OPTIONAL, INTENT(OUT) :: msg
    !! reason if isok is false, otherwise empty
  END SUBROUTINE obj_ValidateProps
END INTERFACE AbstractInfinitesimalStrainModelValidateProps

!----------------------------------------------------------------------------
!                                                    ValidateModel@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Check the model before use
!
! Returns `isok` false if the model is not ready, and the reason in `msg`.
! A kernel calls it after the toml import. Default: true. A model with an
! elastic model overrides it. It checks that the elastic model exists and
! that the model supports it.
!
! Examples
!
! - [test 1](|classes|AbstractInfinitesimalStrainModel/examples/ValidateModel_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_ValidateModel(obj, isok, msg)
    CLASS(AbstractInfinitesimalStrainModel_), INTENT(IN) :: obj
    !! model
    LOGICAL(LGT), INTENT(OUT) :: isok
    !! false if the model is not ready
    CHARACTER(:), ALLOCATABLE, OPTIONAL, INTENT(OUT) :: msg
    !! reason if isok is false, otherwise empty
  END SUBROUTINE obj_ValidateModel
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetTotalInputs@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-24
! summary: Number of inputs of the model
!
! An input is a value that the material gives at a point, such as
! `youngsModulus` or `yieldStress`. Default: one input for each parameter,
! with the name of the parameter. A model with other inputs overrides it
! together with [[obj_GetInputName]] and [[obj_PropsFromInput]].
!
! Changes:
!   - 2026-11-25: the default has no elastic constants.
!
! Examples
!
! - [test 1](|classes|AbstractInfinitesimalStrainModel/examples/GetTotalInputs_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_GetTotalInputs(obj) RESULT(ans)
    CLASS(AbstractInfinitesimalStrainModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B) :: ans
    !! number of inputs
  END FUNCTION obj_GetTotalInputs
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetInputSize@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-26
! summary: Number of values of an input
!
! An input is one property of the material, a scalar or a vector or a
! matrix. Its values come one after another in `vals` of
! [[obj_PropsFromInput]]; a matrix comes column by column. Default: 1
! for every input, and 0 if `indx` is out of range.
!
! Examples
!
! - [test 1](|classes|AbstractInfinitesimalStrainModel/examples/GetInputSize_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_GetInputSize(obj, indx) RESULT(ans)
    CLASS(AbstractInfinitesimalStrainModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the input, 1 to GetTotalInputs
    INTEGER(I4B) :: ans
    !! number of values of the input
  END FUNCTION obj_GetInputSize
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetTotalInputValues@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-26
! summary: Number of values of all inputs
!
! The sum of [[obj_GetInputSize]] over the inputs: the size of `vals` in
! [[obj_PropsFromInput]].
!
! Examples
!
! - [test 1](|classes|AbstractInfinitesimalStrainModel/examples/GetTotalInputValues_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_GetTotalInputValues(obj) RESULT(ans)
    CLASS(AbstractInfinitesimalStrainModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B) :: ans
    !! number of values of all inputs
  END FUNCTION obj_GetTotalInputValues
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetInputName@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-24
! summary: Name of an input
!
! By default, it returns the name of the parameter, [[obj_GetPropName]].
! In toml the key of an input is this name followed by `Name`, for
! example `yieldStressName`.
! Returns an empty string if `indx` is out of range.
!
! Changes:
!   - 2026-11-25: the default has no elastic constants.
!
! Examples
!
! - [test 1](|classes|AbstractInfinitesimalStrainModel/examples/GetInputName_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetInputName(obj, indx) RESULT(ans)
    CLASS(AbstractInfinitesimalStrainModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the input, 1 to GetTotalInputs
    CHARACTER(:), ALLOCATABLE :: ans
    !! name of the input
  END FUNCTION obj_GetInputName
END INTERFACE

!----------------------------------------------------------------------------
!                                                  IsInputRequired@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-24
! summary: True if the material must give an input
!
! By default, it returns false. An input that is not required and not
! given gets a default value in [[obj_PropsFromInput]].
!
! Examples
!
! - [test 1](|classes|AbstractInfinitesimalStrainModel/examples/IsInputRequired_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_IsInputRequired(obj, indx) RESULT(ans)
    CLASS(AbstractInfinitesimalStrainModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the input
    LOGICAL(LGT) :: ans
    !! true if the material must give the input
  END FUNCTION obj_IsInputRequired
END INTERFACE

!----------------------------------------------------------------------------
!                                                      IsInputUsed@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: True if a given input is used
!
! By default, it returns true if the material gives the input. A model
! that reads a part of the given inputs overrides it. For example, a
! linear elastic model reads the first two of five elastic constants. A kernel warns
! about inputs that the material gives and the model does not read.
!
! Examples
!
! - [test 1](|classes|AbstractInfinitesimalStrainModel/examples/IsInputUsed_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_IsInputUsed(obj, indx, isGiven) RESULT(ans)
    CLASS(AbstractInfinitesimalStrainModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the input
    LOGICAL(LGT), INTENT(IN) :: isGiven(:)
    !! true for the inputs that the material gives, size GetTotalInputs
    LOGICAL(LGT) :: ans
    !! true if the material gives the input and the model reads it
  END FUNCTION obj_IsInputUsed
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetInputPropName@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-24
! summary: Name of the property of the material for an input
!
! Returns the name set by [[obj_SetInputPropName]] or read from toml.
! Returns an empty string if the input is not given.
!
! Examples
!
! - [test 1](|classes|AbstractInfinitesimalStrainModel/examples/GetInputPropName_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetInputPropName(obj, indx) RESULT(ans)
    CLASS(AbstractInfinitesimalStrainModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the input
    CHARACTER(:), ALLOCATABLE :: ans
    !! name of the property, empty if the input is not given
  END FUNCTION obj_GetInputPropName
END INTERFACE

!----------------------------------------------------------------------------
!                                                   PropsFromInput@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-24
! summary: Convert the values of the inputs at a point to props
!
! A kernel evaluates the properties of the material at a point and calls
! this method to get `props` of the point.
!
! `vals` holds the values of the inputs one after another, each input
! with [[obj_GetInputSize]] values; `isGiven` has one entry per input.
!
! By default, the parameters take the values of the inputs in order.
! An input that is not given gives zeros, and `isok` is true. A model
! with other inputs or other defaults overrides it.
!
! Changes:
!   - 2026-11-25: the default has no elastic block; the generic name
!     `AbstractSmallStrainModelPropsFromInput` no longer exists.
!   - 2026-11-26: inputs can have several values ([[obj_GetInputSize]]).
!
! Examples
!
! - [test 1](|classes|AbstractInfinitesimalStrainModel/examples/PropsFromInput_test_1.F90)
! - [test 2](|classes|AbstractInfinitesimalStrainModel/examples/PropsFromInput_test_2.F90)

INTERFACE
  MODULE PURE SUBROUTINE obj_PropsFromInput(obj, vals, isGiven, props, &
                                            isok, msg)
    CLASS(AbstractInfinitesimalStrainModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: vals(:)
    !! values of the inputs at the point, size GetTotalInputValues
    LOGICAL(LGT), INTENT(IN) :: isGiven(:)
    !! true for the inputs that the material gives, size GetTotalInputs
    REAL(DFP), INTENT(INOUT) :: props(:)
    !! parameters of the point, size at least GetTotalProps
    LOGICAL(LGT), INTENT(OUT) :: isok
    !! false if the inputs do not define the parameters
    CHARACTER(:), ALLOCATABLE, OPTIONAL, INTENT(OUT) :: msg
    !! reason if isok is false
  END SUBROUTINE obj_PropsFromInput
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetYieldFunction@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Value of the yield function
!
! A negative value means an elastic state. Default: -1, for models without
! a yield surface.
!
! Examples
!
! - [test 1](|classes|AbstractInfinitesimalStrainModel/examples/GetYieldFunction_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_GetYieldFunction(obj, props, stress, internal) &
    RESULT(ans)
    CLASS(AbstractInfinitesimalStrainModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: props(:)
    !! parameters of the point, size GetTotalProps
    REAL(DFP), INTENT(IN) :: stress(6)
    !! stress
    REAL(DFP), INTENT(IN) :: internal(:)
    !! internal variables
    REAL(DFP) :: ans
    !! value of the yield function
  END FUNCTION obj_GetYieldFunction
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetDataSize@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Size of the parameter data
!
! The data of a model are its default parameters, so the size is
! `GetTotalProps()`.
!
! Examples
!
! - [test 1](|classes|AbstractInfinitesimalStrainModel/examples/GetDataSize_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetDataSize(obj) RESULT(ans)
    CLASS(AbstractInfinitesimalStrainModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B) :: ans
    !! size of the data
  END FUNCTION obj_GetDataSize
END INTERFACE

!----------------------------------------------------------------------------
!                                                          GetData@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Parameter data
!
! Writes the default parameters to `DATA(1:tsize)`.
!
! Changes:
!   - 2026-12-18: `obj` is `INTENT(IN)` (#1738).
!
! Examples
!
! - [test 1](|classes|AbstractInfinitesimalStrainModel/examples/GetData_test_1.F90)
! - [test 2](|classes|LinearElasticModel/examples/GetData_test_2.F90)
!   a model given as `INTENT(IN)`

INTERFACE
  MODULE SUBROUTINE obj_GetData(obj, DATA, tsize)
    CLASS(AbstractInfinitesimalStrainModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(INOUT) :: DATA(:)
    !! parameter data, size at least GetDataSize
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written to DATA
  END SUBROUTINE obj_GetData
END INTERFACE

!----------------------------------------------------------------------------
!                                                       UpdateData@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Same as GetData
!
! Examples
!
! - [test 1](|classes|AbstractInfinitesimalStrainModel/examples/UpdateData_test_1.F90)
!
! See also: [[obj_GetData]]

INTERFACE
  MODULE SUBROUTINE obj_UpdateData(obj, DATA, tsize)
    CLASS(AbstractInfinitesimalStrainModel_), INTENT(INOUT) :: obj
    !! model
    REAL(DFP), INTENT(INOUT) :: DATA(:)
    !! parameter data, size at least GetDataSize
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written to DATA
  END SUBROUTINE obj_UpdateData
END INTERFACE

!----------------------------------------------------------------------------
!                                                  ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Import the model from its toml table
!
! The table names the model, its options and, for each input, a property
! of the material:
!
! ```toml
! [kernel.model1]
! name = "vonMises"
! youngsModulusName = "E"
! poissonRatioName = "nu"
! yieldStressName = "sigY"
! ```
!
! The steps are:
!
! 1. Read `name` and set it as the name of the model.
! 2. Call [[obj_ImportOptionFromToml]] of the child class.
! 3. For every input of [[obj_GetInputName]], read the key `<input>Name`
!    and keep it, see [[obj_GetInputPropName]]. A missing key means that
!    the input is not given.
!
! The table holds no value of a parameter. The values are properties of
! the material.
!
! Changes:
!   - 2026-11-24: reads names of properties, not values.
!
! Examples
!
! - [test 1](|classes|AbstractInfinitesimalStrainModel/examples/ImportFromToml_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table)
    CLASS(AbstractInfinitesimalStrainModel_), INTENT(INOUT) :: obj
    !! model
    TYPE(toml_table), INTENT(INOUT) :: table
    !! table of the model
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                            ImportOptionFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-24
! summary: Import the options of the model
!
! An option is a setting that is not a value of the material, such as the
! kind of yield surface. Default: nothing to read. A child class with
! options overrides it. It runs before the import reads the inputs,
! because the number of inputs may depend on an option.
!
! Examples
!
! - [test 1](|classes|AbstractInfinitesimalStrainModel/examples/ImportOptionFromToml_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_ImportOptionFromToml(obj, table)
    CLASS(AbstractInfinitesimalStrainModel_), INTENT(INOUT) :: obj
    !! model
    TYPE(toml_table), INTENT(INOUT) :: table
    !! table of the model
  END SUBROUTINE obj_ImportOptionFromToml
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Deferred methods
!----------------------------------------------------------------------------

!----------------------------------------------------------------------------
!                                                               GetTotalProps
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Number of parameters, the size of props
!
! It may depend on the options of the model.

ABSTRACT INTERFACE
  PURE FUNCTION obj_GetTotalProps(obj) RESULT(ans)
    IMPORT :: AbstractInfinitesimalStrainModel_, I4B
    CLASS(AbstractInfinitesimalStrainModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B) :: ans
    !! number of parameters
  END FUNCTION obj_GetTotalProps
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 GetPropName
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Name of a parameter, its key in toml

ABSTRACT INTERFACE
  FUNCTION obj_GetPropName(obj, indx) RESULT(ans)
    IMPORT :: AbstractInfinitesimalStrainModel_, I4B
    CLASS(AbstractInfinitesimalStrainModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the parameter
    CHARACTER(:), ALLOCATABLE :: ans
    !! name of the parameter
  END FUNCTION obj_GetPropName
END INTERFACE

!----------------------------------------------------------------------------
!                                                            GetTotalInternal
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Number of internal variables

ABSTRACT INTERFACE
  PURE FUNCTION obj_GetTotalInternal(obj) RESULT(ans)
    IMPORT :: AbstractInfinitesimalStrainModel_, I4B
    CLASS(AbstractInfinitesimalStrainModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B) :: ans
    !! number of internal variables
  END FUNCTION obj_GetTotalInternal
END INTERFACE

!----------------------------------------------------------------------------
!                                                             GetInternalName
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Name of an internal variable

ABSTRACT INTERFACE
  FUNCTION obj_GetInternalName(obj, indx) RESULT(ans)
    IMPORT :: AbstractInfinitesimalStrainModel_, I4B
    CLASS(AbstractInfinitesimalStrainModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the internal variable
    CHARACTER(:), ALLOCATABLE :: ans
    !! name of the internal variable
  END FUNCTION obj_GetInternalName
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      Update
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Stress update and consistent tangent
!
! Computes the state at the end of a step from the committed state at its
! start. The result does not depend on earlier calls, because the update
! always starts from the committed state.
!
! `plasticStrain0` and `plasticStrain` have size 6 for a plastic model and
! size 0 otherwise, see [[obj_GetPlasticStrainSize]]. `internal0` and
! `internal` have at least `GetTotalInternal()` entries. `Update` computes
! `D` when `D` is present and skips it otherwise.
!
! Examples
!
! - [test 1](|classes|AbstractInfinitesimalStrainModel/examples/Update_test_1.F90)

ABSTRACT INTERFACE
  PURE SUBROUTINE obj_Update(obj, props, strain0, strain, stress0, &
                             plasticStrain0, internal0, stress, &
                             plasticStrain, internal, D, info, ctx)
    IMPORT :: AbstractInfinitesimalStrainModel_, DFP, I4B, &
      MaterialPointContext_
    CLASS(AbstractInfinitesimalStrainModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: props(:)
    !! parameters of the point, size GetTotalProps
    REAL(DFP), INTENT(IN) :: strain0(6)
    !! committed total strain (engineering shear)
    REAL(DFP), INTENT(IN) :: strain(6)
    !! current total strain (engineering shear)
    REAL(DFP), INTENT(IN) :: stress0(6)
    !! committed stress
    REAL(DFP), INTENT(IN) :: plasticStrain0(:)
    !! committed plastic strain, size 6 or 0
    REAL(DFP), INTENT(IN) :: internal0(:)
    !! committed internal variables
    REAL(DFP), INTENT(OUT) :: stress(6)
    !! updated stress
    REAL(DFP), INTENT(INOUT) :: plasticStrain(:)
    !! updated plastic strain, size 6 or 0
    REAL(DFP), INTENT(INOUT) :: internal(:)
    !! updated internal variables
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: D(6, 6)
    !! consistent tangent d stress / d strain
    INTEGER(I4B), INTENT(OUT) :: info
    !! elastic, plastic or apex of TypeInfinitesimalStrainModelOpt,
    !! negative if the update fails
    TYPE(MaterialPointContext_), OPTIONAL, INTENT(IN) :: ctx
    !! context of the point: time, temperature, place
  END SUBROUTINE obj_Update
END INTERFACE


!----------------------------------------------------------------------------
!                                                           GetElasticTangent
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Elastic tangent of the parameters of a point
!
! Returns the 3D elastic tangent of the parameters. For a model whose
! elasticity depends on the state, this is the tangent at the reference
! state.
!
! Changes:
!   - 2026-11-25: deferred; the isotropic default moved to
!     [[LinearElasticModel_]].

ABSTRACT INTERFACE
  PURE SUBROUTINE obj_GetElasticTangent(obj, props, Ce)
    IMPORT :: AbstractInfinitesimalStrainModel_, DFP
    CLASS(AbstractInfinitesimalStrainModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: props(:)
    !! parameters of the point, size GetTotalProps
    REAL(DFP), INTENT(INOUT) :: Ce(6, 6)
    !! elastic tangent (3D Voigt, engineering shear strain)
  END SUBROUTINE obj_GetElasticTangent
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GetReferenceElasticParam
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Reference bulk and shear modulus
!
! Returns constant moduli that represent the material at the point. A
! kernel uses them where it needs a constant stiffness. This covers
! Rayleigh damping, the dashpots of viscous boundaries and the size of
! finite difference steps.
!
! Changes:
!   - 2026-11-25: deferred; the default (the elastic block of `props`)
!     moved to [[LinearElasticModel_]].

ABSTRACT INTERFACE
  PURE SUBROUTINE obj_GetReferenceElasticParam(obj, props, bulkModulus, &
                                               shearModulus)
    IMPORT :: AbstractInfinitesimalStrainModel_, DFP
    CLASS(AbstractInfinitesimalStrainModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: props(:)
    !! parameters of the point, size GetTotalProps
    REAL(DFP), INTENT(OUT) :: bulkModulus
    !! reference bulk modulus
    REAL(DFP), INTENT(OUT) :: shearModulus
    !! reference shear modulus
  END SUBROUTINE obj_GetReferenceElasticParam
END INTERFACE

END MODULE AbstractInfinitesimalStrainModel_Class

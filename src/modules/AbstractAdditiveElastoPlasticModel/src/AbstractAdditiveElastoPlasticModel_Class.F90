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
! date: 2026-11-25
! summary: Abstract class of elastoplastic models with additive strain
!
! [[AbstractAdditiveElastoPlasticModel_]] is the parent of elastoplastic
! models of the infinitesimal strain contract
! [[AbstractInfinitesimalStrainModel_]]. Their strain is the sum of an
! elastic and a plastic part:
!
! $$ \varepsilon = \varepsilon^e + \varepsilon^p $$
!
! Each model writes its own `Update`, the return mapping and the
! consistent tangent. Its elastic and plastic behaviour can depend on each
! other.
!
! A model takes its elasticity from an elastic model
! ([[AbstractInfinitesimalStrainElasticModel_]]), which the toml key
! `elasticity` selects. The parameters of the elastic model form the first
! block of `props`, and the plastic parameters follow:
!
! `props = [elastic block (GetElasticPropsSize) | plastic parameters]`
!
! The inputs follow the same order. The class joins the two blocks for
! the parameters, the inputs and the checks. The elastic methods of the
! contract go to the elastic model. A model gives its plastic parameters
! with `GetTotalPlasticProps`, `GetPlasticPropName` and the other `Plastic`
! methods. Its point methods receive the whole `props` and read their
! plastic parameters after `GetElasticPropsSize()`.
!
! A model can also keep its own elastic law, for example when the law
! depends on its plastic state. It returns false from `UsesElasticModel`
! and gives the elastic methods itself.

MODULE AbstractAdditiveElastoPlasticModel_Class
USE AbstractInfinitesimalStrainElasticModel_Class, ONLY: &
  AbstractInfinitesimalStrainElasticModel_
USE AbstractInfinitesimalStrainModel_Class, ONLY: &
  AbstractInfinitesimalStrainModel_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE tomlf, ONLY: toml_table

IMPLICIT NONE
PRIVATE

PUBLIC :: AbstractAdditiveElastoPlasticModel_
PUBLIC :: AdditiveElastoPlasticModelPointer_
PUBLIC :: AbstractAdditiveElastoPlasticModelPlasticPropsFromInput
PUBLIC :: AbstractAdditiveElastoPlasticModelValidateModel

!----------------------------------------------------------------------------
!                                         AbstractAdditiveElastoPlasticModel_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Abstract class of elastoplastic models with additive strain

TYPE, ABSTRACT, EXTENDS(AbstractInfinitesimalStrainModel_) :: &
  AbstractAdditiveElastoPlasticModel_

  PRIVATE
  CLASS(AbstractInfinitesimalStrainElasticModel_), ALLOCATABLE :: elastic
  !! elastic model, allocated if UsesElasticModel

CONTAINS

  ! @ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Deallocate the data

  ! @SetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: SetElasticModel => obj_SetElasticModel
  !! Set the elastic model

  ! @GetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: UsesElasticModel => obj_UsesElasticModel
  !! True if the model uses an elastic model
  PROCEDURE, PUBLIC, PASS(obj) :: GetElasticPropsSize => &
    obj_GetElasticPropsSize
  !! Size of the elastic block of props
  PROCEDURE, PUBLIC, PASS(obj) :: IsElasticModelSupported => &
    obj_IsElasticModelSupported
  !! True if the model supports an elastic model
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalProps => obj_GetTotalProps
  !! Number of parameters
  PROCEDURE, PUBLIC, PASS(obj) :: GetPropName => obj_GetPropName
  !! Name of a parameter
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalInputs => obj_GetTotalInputs
  !! Number of inputs
  PROCEDURE, PUBLIC, PASS(obj) :: GetInputSize => obj_GetInputSize
  !! Number of values of an input
  PROCEDURE, PUBLIC, PASS(obj) :: GetInputName => obj_GetInputName
  !! Name of an input
  PROCEDURE, PUBLIC, PASS(obj) :: IsInputRequired => obj_IsInputRequired
  !! True if the material must give an input
  PROCEDURE, PUBLIC, PASS(obj) :: IsInputUsed => obj_IsInputUsed
  !! True if the model reads a given input
  PROCEDURE, PUBLIC, PASS(obj) :: PropsFromInput => obj_PropsFromInput
  !! Convert the values of the inputs at a point to props
  PROCEDURE, PUBLIC, PASS(obj) :: ValidateProps => obj_ValidateProps
  !! Check the parameters of a point
  PROCEDURE, PUBLIC, PASS(obj) :: ValidateModel => obj_ValidateModel
  !! Check the model before use
  PROCEDURE, PUBLIC, PASS(obj) :: IsPlastic => obj_IsPlastic
  !! True, the model has a plastic strain
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalPlasticInputs => &
    obj_GetTotalPlasticInputs
  !! Number of plastic inputs
  PROCEDURE, PUBLIC, PASS(obj) :: GetPlasticInputSize => &
    obj_GetPlasticInputSize
  !! Number of values of a plastic input
  PROCEDURE, PUBLIC, PASS(obj) :: GetPlasticInputName => &
    obj_GetPlasticInputName
  !! Name of a plastic input
  PROCEDURE, PUBLIC, PASS(obj) :: IsPlasticInputRequired => &
    obj_IsPlasticInputRequired
  !! True if the material must give a plastic input
  PROCEDURE, PUBLIC, PASS(obj) :: PlasticPropsFromInput => &
    obj_PlasticPropsFromInput
  !! Plastic parameters from their inputs
  PROCEDURE, PUBLIC, PASS(obj) :: ValidatePlasticProps => &
    obj_ValidatePlasticProps
  !! Check the plastic parameters
  PROCEDURE, PUBLIC, PASS(obj) :: IsElasticityConstant => &
    obj_IsElasticityConstant
  !! True if the elastic tangent does not depend on the state
  PROCEDURE, PUBLIC, PASS(obj) :: GetElasticParam => obj_GetElasticParam
  !! Elastic parameters of the default parameters
  PROCEDURE, PUBLIC, PASS(obj) :: GetC => obj_GetC
  !! Elastic tangent of the default parameters
  PROCEDURE, PUBLIC, PASS(obj) :: GetInvC => obj_GetInvC
  !! Elastic compliance of the default parameters
  PROCEDURE, PUBLIC, PASS(obj) :: GetElasticityType => obj_GetElasticityType
  !! Elasticity type of the elastic model

  ! @TangentMethods
  PROCEDURE, PUBLIC, PASS(obj) :: GetElasticTangent => obj_GetElasticTangent
  !! Elastic tangent of the parameters of a point
  PROCEDURE, PUBLIC, PASS(obj) :: GetElasticCompliance => &
    obj_GetElasticCompliance
  !! Elastic compliance of the parameters of a point
  PROCEDURE, PUBLIC, PASS(obj) :: GetElasticTangentAt => &
    obj_GetElasticTangentAt
  !! Elastic tangent at a given state
  PROCEDURE, PUBLIC, PASS(obj) :: GetReferenceElasticParam => &
    obj_GetReferenceElasticParam
  !! Reference bulk and shear modulus

  ! @TomlMethods
  PROCEDURE, PUBLIC, PASS(obj) :: ImportOptionFromToml => &
    obj_ImportOptionFromToml
  !! Import the options of the model
  PROCEDURE, PUBLIC, PASS(obj) :: ImportPlasticOptionFromToml => &
    obj_ImportPlasticOptionFromToml
  !! Import the plastic options

  ! @HDFMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Export => obj_Export
  !! Write the model to an HDF5 file
  PROCEDURE, PUBLIC, PASS(obj) :: IMPORT => obj_Import
  !! Read the model from an HDF5 file
  PROCEDURE, PUBLIC, PASS(obj) :: ExportPlasticOption => &
    obj_ExportPlasticOption
  !! Write the plastic options to an HDF5 file
  PROCEDURE, PUBLIC, PASS(obj) :: ImportPlasticOption => &
    obj_ImportPlasticOption
  !! Read the plastic options from an HDF5 file

  ! Deferred methods
  PROCEDURE(obj_GetTotalPlasticProps), DEFERRED, PUBLIC, PASS(obj) :: &
    GetTotalPlasticProps
  !! Number of plastic parameters
  PROCEDURE(obj_GetPlasticPropName), DEFERRED, PUBLIC, PASS(obj) :: &
    GetPlasticPropName
  !! Name of a plastic parameter
END TYPE AbstractAdditiveElastoPlasticModel_

!----------------------------------------------------------------------------
!                                          AdditiveElastoPlasticModelPointer_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Pointer to an elastoplastic model with additive strain

TYPE :: AdditiveElastoPlasticModelPointer_
  CLASS(AbstractAdditiveElastoPlasticModel_), POINTER :: ptr => NULL()
  !! pointer to the model
END TYPE AdditiveElastoPlasticModelPointer_

!----------------------------------------------------------------------------
!                                               Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Deallocate the data
!
! Deallocates the elastic model and the data of the parent.
!
! Examples
!
! - [test 1](|classes|AbstractAdditiveElastoPlasticModel/examples/Deallocate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(INOUT) :: obj
    !! model
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                  SetElasticModel@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Set the elastic model
!
! Copies `elastic` into the model. The default parameters of `elastic`
! become the elastic block of the default parameters of the model. Set the
! elastic model before the plastic parameters.
!
! Examples
!
! - [test 1](|classes|AbstractAdditiveElastoPlasticModel/examples/SetElasticModel_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetElasticModel(obj, elastic)
    CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(INOUT) :: obj
    !! model
    CLASS(AbstractInfinitesimalStrainElasticModel_), INTENT(IN) :: elastic
    !! elastic model, configured
  END SUBROUTINE obj_SetElasticModel
END INTERFACE

!----------------------------------------------------------------------------
!                                                 UsesElasticModel@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: True if the model uses an elastic model
!
! By default, it returns true. A model with its own elastic law returns
! false. It then has no elastic block, reads no `elasticity` key and
! gives the elastic methods itself.
!
! Examples
!
! - [test 1](|classes|AbstractAdditiveElastoPlasticModel/examples/UsesElasticModel_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_UsesElasticModel(obj) RESULT(ans)
    CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(IN) :: obj
    !! model
    LOGICAL(LGT) :: ans
    !! true if the model uses an elastic model
  END FUNCTION obj_UsesElasticModel
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetElasticPropsSize@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Size of the elastic block of props
!
! The parameters of the elastic model come first in `props`. The
! plastic parameters start after this size. Zero without an
! elastic model.
!
! Examples
!
! - [test 1](|classes|AbstractAdditiveElastoPlasticModel/examples/GetElasticPropsSize_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_GetElasticPropsSize(obj) RESULT(ans)
    CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B) :: ans
    !! number of parameters of the elastic model
  END FUNCTION obj_GetElasticPropsSize
END INTERFACE

!----------------------------------------------------------------------------
!                                          IsElasticModelSupported@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: True if the model supports an elastic model
!
! By default, it supports isotropic elasticity with constant moduli.
! Closed-form return mappings need it. A model with a more general
! return overrides it.
! So the default refuses an orthotropic, transversely isotropic or
! anisotropic [[LinearElasticModel_]].
!
! Examples
!
! - [test 1](|classes|AbstractAdditiveElastoPlasticModel/examples/IsElasticModelSupported_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_IsElasticModelSupported(obj, elastic) RESULT(ans)
    CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(IN) :: obj
    !! model
    CLASS(AbstractInfinitesimalStrainElasticModel_), INTENT(IN) :: elastic
    !! elastic model
    LOGICAL(LGT) :: ans
    !! true if the model supports the elastic model
  END FUNCTION obj_IsElasticModelSupported
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GetTotalProps@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Number of parameters
!
! The size of the elastic block plus [[obj_GetTotalPlasticProps]].
!
! Examples
!
! - [test 1](|classes|AbstractAdditiveElastoPlasticModel/examples/GetTotalProps_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_GetTotalProps(obj) RESULT(ans)
    CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B) :: ans
    !! number of parameters
  END FUNCTION obj_GetTotalProps
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetPropName@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Name of a parameter
!
! The names of the elastic model first, then [[obj_GetPlasticPropName]].
!
! Examples
!
! - [test 1](|classes|AbstractAdditiveElastoPlasticModel/examples/GetPropName_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetPropName(obj, indx) RESULT(ans)
    CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the parameter
    CHARACTER(:), ALLOCATABLE :: ans
    !! name of the parameter
  END FUNCTION obj_GetPropName
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetTotalInputs@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Number of inputs
!
! The inputs of the elastic model plus [[obj_GetTotalPlasticInputs]].
!
! Examples
!
! - [test 1](|classes|AbstractAdditiveElastoPlasticModel/examples/GetTotalInputs_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_GetTotalInputs(obj) RESULT(ans)
    CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(IN) :: obj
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
! The elastic model answers for its inputs, [[obj_GetPlasticInputSize]] for
! the others.
!
! Examples
!
! - [test 1](|classes|AbstractAdditiveElastoPlasticModel/examples/GetInputSize_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_GetInputSize(obj, indx) RESULT(ans)
    CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the input, 1 to GetTotalInputs
    INTEGER(I4B) :: ans
    !! number of values of the input
  END FUNCTION obj_GetInputSize
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetInputName@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Name of an input
!
! The inputs of the elastic model first, then [[obj_GetPlasticInputName]].
!
! Examples
!
! - [test 1](|classes|AbstractAdditiveElastoPlasticModel/examples/GetInputName_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetInputName(obj, indx) RESULT(ans)
    CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the input
    CHARACTER(:), ALLOCATABLE :: ans
    !! name of the input
  END FUNCTION obj_GetInputName
END INTERFACE

!----------------------------------------------------------------------------
!                                                  IsInputRequired@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: True if the material must give an input
!
! The elastic model answers for its inputs, [[obj_IsPlasticInputRequired]]
! for the others.
!
! Examples
!
! - [test 1](|classes|AbstractAdditiveElastoPlasticModel/examples/IsInputRequired_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_IsInputRequired(obj, indx) RESULT(ans)
    CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(IN) :: obj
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
! The elastic model answers for its inputs. The model reads every other
! input that the material gives.
!
! Examples
!
! - [test 1](|classes|AbstractAdditiveElastoPlasticModel/examples/IsInputUsed_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_IsInputUsed(obj, indx, isGiven) RESULT(ans)
    CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(IN) :: obj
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
!                                                   PropsFromInput@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Convert the values of the inputs at a point to props
!
! The elastic model converts its inputs to the elastic block, then
! [[obj_PlasticPropsFromInput]] converts the other inputs. `isok` is false if
! one of them fails; `msg` is the first reason. The numbers of values of
! the inputs ([[obj_GetInputSize]]) split `vals`.
!
! Changes:
!   - 2026-11-26: inputs can have several values.
!
! Examples
!
! - [test 1](|classes|AbstractAdditiveElastoPlasticModel/examples/PropsFromInput_test_1.F90)
! - [test 2](|classes|AbstractAdditiveElastoPlasticModel/examples/PropsFromInput_test_2.F90)

INTERFACE
  MODULE PURE SUBROUTINE obj_PropsFromInput(obj, vals, isGiven, props, &
                                            isok, msg)
    CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(IN) :: obj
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
    !! reason if isok is false, otherwise empty
  END SUBROUTINE obj_PropsFromInput
END INTERFACE

!----------------------------------------------------------------------------
!                                                    ValidateProps@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Check the parameters of a point
!
! The elastic model checks the elastic block (without an elastic model,
! the reference moduli must be positive). Then [[obj_ValidatePlasticProps]]
! checks the plastic parameters.
!
! Examples
!
! - [test 1](|classes|AbstractAdditiveElastoPlasticModel/examples/ValidateProps_test_1.F90)

INTERFACE
  MODULE PURE SUBROUTINE obj_ValidateProps(obj, props, isok, msg)
    CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: props(:)
    !! parameters of the point, size GetTotalProps
    LOGICAL(LGT), INTENT(OUT) :: isok
    !! false if a parameter is not admissible
    CHARACTER(:), ALLOCATABLE, OPTIONAL, INTENT(OUT) :: msg
    !! reason if isok is false, otherwise empty
  END SUBROUTINE obj_ValidateProps
END INTERFACE

!----------------------------------------------------------------------------
!                                                    ValidateModel@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Check the model before use
!
! A model that uses an elastic model needs one, the `ValidateModel` of
! the elastic model must pass, and [[obj_IsElasticModelSupported]] must
! accept it.
!
! An override can call `AbstractAdditiveElastoPlasticModelValidateModel`
! for this check.
!
! Changes:
!   - 2026-11-26: checks the elastic model with its own `ValidateModel`.
!   - 2026-11-27: public as `AbstractAdditiveElastoPlasticModelValidateModel`
!     for overrides.
!
! Examples
!
! - [test 1](|classes|AbstractAdditiveElastoPlasticModel/examples/ValidateModel_test_1.F90)

INTERFACE AbstractAdditiveElastoPlasticModelValidateModel
  MODULE SUBROUTINE obj_ValidateModel(obj, isok, msg)
    CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(IN) :: obj
    !! model
    LOGICAL(LGT), INTENT(OUT) :: isok
    !! false if the model is not ready
    CHARACTER(:), ALLOCATABLE, OPTIONAL, INTENT(OUT) :: msg
    !! reason if isok is false, otherwise empty
  END SUBROUTINE obj_ValidateModel
END INTERFACE AbstractAdditiveElastoPlasticModelValidateModel

!----------------------------------------------------------------------------
!                                                        IsPlastic@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: True, the model has a plastic strain
!
! Examples
!
! - [test 1](|classes|AbstractAdditiveElastoPlasticModel/examples/IsPlastic_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_IsPlastic(obj) RESULT(ans)
    CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(IN) :: obj
    !! model
    LOGICAL(LGT) :: ans
    !! true
  END FUNCTION obj_IsPlastic
END INTERFACE

!----------------------------------------------------------------------------
!                                            GetTotalPlasticInputs@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Number of plastic inputs
!
! Inputs after those of the elastic model. Default:
! [[obj_GetTotalPlasticProps]].
!
! Examples
!
! - [test 1](|classes|AbstractAdditiveElastoPlasticModel/examples/GetTotalPlasticInputs_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_GetTotalPlasticInputs(obj) RESULT(ans)
    CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B) :: ans
    !! number of plastic inputs
  END FUNCTION obj_GetTotalPlasticInputs
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetPlasticInputSize@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-26
! summary: Number of values of a plastic input
!
! By default, it returns 1 for every plastic input. It returns 0 if
! `indx` is out of range.
!
! Examples
!
! - [test 1](|classes|AbstractAdditiveElastoPlasticModel/examples/GetPlasticInputSize_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_GetPlasticInputSize(obj, indx) RESULT(ans)
    CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the plastic input, 1 to GetTotalPlasticInputs
    INTEGER(I4B) :: ans
    !! number of values of the input
  END FUNCTION obj_GetPlasticInputSize
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetPlasticInputName@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Name of a plastic input
!
! By default, it returns the name of [[obj_GetPlasticPropName]].
!
! Examples
!
! - [test 1](|classes|AbstractAdditiveElastoPlasticModel/examples/GetPlasticInputName_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetPlasticInputName(obj, indx) RESULT(ans)
    CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the input, 1 to GetTotalPlasticInputs
    CHARACTER(:), ALLOCATABLE :: ans
    !! name of the input
  END FUNCTION obj_GetPlasticInputName
END INTERFACE

!----------------------------------------------------------------------------
!                                           IsPlasticInputRequired@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: True if the material must give a plastic input
!
! By default, it returns false.
!
! Examples
!
! - [test 1](|classes|AbstractAdditiveElastoPlasticModel/examples/IsPlasticInputRequired_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_IsPlasticInputRequired(obj, indx) RESULT(ans)
    CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the input, 1 to GetTotalPlasticInputs
    LOGICAL(LGT) :: ans
    !! true if the material must give the input
  END FUNCTION obj_IsPlasticInputRequired
END INTERFACE

!----------------------------------------------------------------------------
!                                            PlasticPropsFromInput@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Plastic parameters from their inputs
!
! By default, the plastic parameters take the values of the plastic
! inputs in order, [[obj_GetPlasticInputSize]] values each. An input
! that is not given gives zeros. An override can call
! `AbstractAdditiveElastoPlasticModelPlasticPropsFromInput` for the default.
! `props` here is the plastic block, indexed from 1.
!
! Changes:
!   - 2026-11-26: plastic inputs can have several values.
!
! Examples
!
! - [test 1](|classes|AbstractAdditiveElastoPlasticModel/examples/PlasticPropsFromInput_test_1.F90)
! - [test 2](|classes|AbstractAdditiveElastoPlasticModel/examples/PlasticPropsFromInput_test_2.F90)

INTERFACE AbstractAdditiveElastoPlasticModelPlasticPropsFromInput
  MODULE PURE SUBROUTINE obj_PlasticPropsFromInput(obj, vals, isGiven, &
                                                   props, isok, msg)
    CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: vals(:)
    !! values of the plastic inputs, one input after another
    LOGICAL(LGT), INTENT(IN) :: isGiven(:)
    !! true for the plastic inputs that the material gives, size
    !! GetTotalPlasticInputs
    REAL(DFP), INTENT(INOUT) :: props(:)
    !! plastic parameters of the point, size at least GetTotalPlasticProps
    LOGICAL(LGT), INTENT(OUT) :: isok
    !! false if the inputs do not define the parameters
    CHARACTER(:), ALLOCATABLE, OPTIONAL, INTENT(OUT) :: msg
    !! reason if isok is false, otherwise empty
  END SUBROUTINE obj_PlasticPropsFromInput
END INTERFACE AbstractAdditiveElastoPlasticModelPlasticPropsFromInput

!----------------------------------------------------------------------------
!                                             ValidatePlasticProps@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Check the plastic parameters
!
! By default, it returns true. `props` here is the plastic block,
! indexed from 1.
!
! Examples
!
! - [test 1](|classes|AbstractAdditiveElastoPlasticModel/examples/ValidatePlasticProps_test_1.F90)

INTERFACE
  MODULE PURE SUBROUTINE obj_ValidatePlasticProps(obj, props, isok, msg)
    CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: props(:)
    !! plastic parameters of the point, size GetTotalPlasticProps
    LOGICAL(LGT), INTENT(OUT) :: isok
    !! false if a parameter is not admissible
    CHARACTER(:), ALLOCATABLE, OPTIONAL, INTENT(OUT) :: msg
    !! reason if isok is false, otherwise empty
  END SUBROUTINE obj_ValidatePlasticProps
END INTERFACE

!----------------------------------------------------------------------------
!                                             IsElasticityConstant@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: True if the elastic tangent does not depend on the state
!
! The elastic model answers. True without an elastic model.
!
! Examples
!
! - [test 1](|classes|AbstractAdditiveElastoPlasticModel/examples/IsElasticityConstant_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_IsElasticityConstant(obj) RESULT(ans)
    CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(IN) :: obj
    !! model
    LOGICAL(LGT) :: ans
    !! true if the elastic tangent is constant
  END FUNCTION obj_IsElasticityConstant
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetElasticParam@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Elastic parameters of the default parameters
!
! Implements the interface of [[AbstractSolidMechanicsModel_]]. A copy of
! the elastic model gives the values. The copy gets the elastic block of
! the default parameters and the plane flags of this model.
!
! Examples
!
! - [test 1](|classes|AbstractAdditiveElastoPlasticModel/examples/GetElasticParam_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_GetElasticParam( &
    obj, poissonRatio, shearModulus, lambda, youngsModulus, stiffnessPower, &
    C, invC, nrowC, ncolC, nrowInvC, ncolInvC)
    CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: poissonRatio
    !! Poisson's ratio
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: shearModulus
    !! shear modulus
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: lambda
    !! Lame parameter lambda
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: youngsModulus
    !! Young's modulus
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: stiffnessPower
    !! stiffness power
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: C(:, :)
    !! elastic tangent, at least 6x6
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: invC(:, :)
    !! elastic compliance, at least 6x6
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: nrowC
    !! number of rows written to `C`
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: ncolC
    !! number of columns written to `C`
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: nrowInvC
    !! number of rows written to `invC`
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: ncolInvC
    !! number of columns written to `invC`
  END SUBROUTINE obj_GetElasticParam
END INTERFACE

!----------------------------------------------------------------------------
!                                                             GetC@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Elastic tangent of the default parameters
!
! See [[obj_GetElasticParam]]; 3x3 in plane strain and plane stress.
!
! Examples
!
! - [test 1](|classes|AbstractAdditiveElastoPlasticModel/examples/GetC_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_GetC(obj, C, nrow, ncol)
    CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(INOUT) :: C(:, :)
    !! elastic tangent, at least 6x6 (3x3 in 2D)
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written to `C`
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written to `C`
  END SUBROUTINE obj_GetC
END INTERFACE

!----------------------------------------------------------------------------
!                                                          GetInvC@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Elastic compliance of the default parameters
!
! See [[obj_GetElasticParam]]; 3x3 in plane strain and plane stress.
!
! Examples
!
! - [test 1](|classes|AbstractAdditiveElastoPlasticModel/examples/GetInvC_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_GetInvC(obj, invC, nrow, ncol)
    CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(INOUT) :: invC(:, :)
    !! elastic compliance, at least 6x6 (3x3 in 2D)
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written to `invC`
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written to `invC`
  END SUBROUTINE obj_GetInvC
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetElasticityType@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Elasticity type of the elastic model
!
! Zero without an elastic model.
!
! Examples
!
! - [test 1](|classes|AbstractAdditiveElastoPlasticModel/examples/GetElasticityType_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetElasticityType(obj) RESULT(ans)
    CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B) :: ans
    !! elasticity type, see TypeElasticityOpt
  END FUNCTION obj_GetElasticityType
END INTERFACE

!----------------------------------------------------------------------------
!                                            GetElasticTangent@TangentMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Elastic tangent of the parameters of a point
!
! The elastic model gives it from the elastic block. Zero without an
! elastic model; such a model overrides it.
!
! Examples
!
! - [test 1](|classes|AbstractAdditiveElastoPlasticModel/examples/GetElasticTangent_test_1.F90)

INTERFACE
  MODULE PURE SUBROUTINE obj_GetElasticTangent(obj, props, Ce)
    CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: props(:)
    !! parameters of the point, size GetTotalProps
    REAL(DFP), INTENT(INOUT) :: Ce(6, 6)
    !! elastic tangent (3D Voigt, engineering shear strain)
  END SUBROUTINE obj_GetElasticTangent
END INTERFACE

!----------------------------------------------------------------------------
!                                         GetElasticCompliance@TangentMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Elastic compliance of the parameters of a point
!
! The elastic model gives it from the elastic block. Zero without an
! elastic model.
!
! Examples
!
! - [test 1](|classes|AbstractAdditiveElastoPlasticModel/examples/GetElasticCompliance_test_1.F90)

INTERFACE
  MODULE PURE SUBROUTINE obj_GetElasticCompliance(obj, props, invCe)
    CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: props(:)
    !! parameters of the point, size GetTotalProps
    REAL(DFP), INTENT(INOUT) :: invCe(6, 6)
    !! elastic compliance (3D Voigt, engineering shear strain)
  END SUBROUTINE obj_GetElasticCompliance
END INTERFACE

!----------------------------------------------------------------------------
!                                          GetElasticTangentAt@TangentMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Elastic tangent at a given state
!
! The elastic model gives it from the elastic block and the stress.
!
! Examples
!
! - [test 1](|classes|AbstractAdditiveElastoPlasticModel/examples/GetElasticTangentAt_test_1.F90)

INTERFACE
  MODULE PURE SUBROUTINE obj_GetElasticTangentAt(obj, props, stress, &
                                                 internal, Ce)
    CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(IN) :: obj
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
!                                     GetReferenceElasticParam@TangentMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Reference bulk and shear modulus
!
! The elastic model gives them from the elastic block. Zero without an
! elastic model.
!
! Examples
!
! - [test 1](|classes|AbstractAdditiveElastoPlasticModel/examples/GetReferenceElasticParam_test_1.F90)

INTERFACE
  MODULE PURE SUBROUTINE obj_GetReferenceElasticParam(obj, props, &
                                                      bulkModulus, &
                                                      shearModulus)
    CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: props(:)
    !! parameters of the point, size GetTotalProps
    REAL(DFP), INTENT(OUT) :: bulkModulus
    !! reference bulk modulus
    REAL(DFP), INTENT(OUT) :: shearModulus
    !! reference shear modulus
  END SUBROUTINE obj_GetReferenceElasticParam
END INTERFACE

!----------------------------------------------------------------------------
!                                            ImportOptionFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Import the options of the model
!
! If the model uses an elastic model, it is a [[LinearElasticModel_]].
! Its `ImportOptionFromToml` reads the options `elasticity` and
! `symmetryAxis` of the table before [[obj_SetElasticModel]], because
! they set the size of the elastic block. `elasticity` is `isotropic`
! (default), `orthotropic`, `transverselyIsotropic` or `anisotropic`. An
! unknown name gives an elastic model of unknown type, which
! [[obj_ValidateModel]] reports. Then [[obj_ImportPlasticOptionFromToml]]
! reads the plastic options.
!
! Changes:
!   - 2026-11-26: the four elasticity types of [[LinearElasticModel_]];
!     the options of the elastic model come before `SetElasticModel`.
!
! Examples
!
! - [test 1](|classes|AbstractAdditiveElastoPlasticModel/examples/ImportOptionFromToml_test_1.F90)
! - [test 2](|classes|AbstractAdditiveElastoPlasticModel/examples/ImportOptionFromToml_test_2.F90)

INTERFACE
  MODULE SUBROUTINE obj_ImportOptionFromToml(obj, table)
    CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(INOUT) :: obj
    !! model
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table of the model
  END SUBROUTINE obj_ImportOptionFromToml
END INTERFACE

!----------------------------------------------------------------------------
!                                     ImportPlasticOptionFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Import the plastic options
!
! By default, the model has no options.
!
! Examples
!
! - [test 1](|classes|AbstractAdditiveElastoPlasticModel/examples/ImportPlasticOptionFromToml_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_ImportPlasticOptionFromToml(obj, table)
    CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(INOUT) :: obj
    !! model
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table of the model
  END SUBROUTINE obj_ImportPlasticOptionFromToml
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Export@HDFMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Write the model to an HDF5 file
!
! Writes these datasets under `group`:
!
! - `StringR0/name`: the name of the model, if it has one,
! - `StringR0/<input>Name`: the name of the property of the material for
!   each input that has one, for example `StringR0/yieldStressName`,
! - `BoolR0/isInitiated`, `BoolR0/isPlaneStress`, `BoolR0/isPlaneStrain`,
! - `RealR1/defaultProps`: the default parameters, if they are set,
! - `elastic`: the elastic model, written by its own `Export`, if the
!   model has one.
!
! Then it calls [[obj_ExportPlasticOption]] for the plastic options.
!
! The elastic model must be a [[LinearElasticModel_]], because
! [[obj_Import]] reads it as one. Debug builds check this.
!
! The four models `AdditiveVonMisesModel_`, `AdditiveDruckerPragerModel_`,
! `AdditiveMohrCoulombModel_` and `AdditiveCamClayModel_` inherit this
! method.
!
! Examples
!
! - [test 1](|classes|AbstractAdditiveElastoPlasticModel/examples/Export_test_1.F90)
!
! See also: [[AbstractAdditiveElastoPlasticModel_:Import]]

INTERFACE
  MODULE SUBROUTINE obj_Export(obj, hdf5, group)
    CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(IN) :: obj
    !! model
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! open HDF5 file with write access
    CHARACTER(*), INTENT(IN) :: group
    !! path of the group in the file
  END SUBROUTINE obj_Export
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Import@HDFMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Read the model from an HDF5 file
!
! Reads the datasets that [[obj_Export]] wrote under `group`. It
! deallocates `obj` first, so the old data are replaced.
!
! The order matters, because the options set the number of parameters
! and inputs:
!
! 1. the name,
! 2. the elastic model, as a [[LinearElasticModel_]], if `group/elastic`
!    exists; [[obj_SetElasticModel]] sets it,
! 3. the plastic options, with [[obj_ImportPlasticOption]],
! 4. the names of the properties of the inputs,
! 5. the default parameters and the flags.
!
! Examples
!
! - [test 1](|classes|AbstractAdditiveElastoPlasticModel/examples/Export_test_1.F90)
!
! See also: [[AbstractAdditiveElastoPlasticModel_:Export]]

INTERFACE
  MODULE SUBROUTINE obj_Import(obj, hdf5, group)
    CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(INOUT) :: obj
    !! model
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! open HDF5 file with read access
    CHARACTER(*), INTENT(IN) :: group
    !! path of the group in the file
  END SUBROUTINE obj_Import
END INTERFACE

!----------------------------------------------------------------------------
!                                              ExportPlasticOption@HDFMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Write the plastic options to an HDF5 file
!
! [[obj_Export]] calls this method. By default, the model has no options
! and the method writes nothing. A model with options overrides it, and
! [[obj_ImportPlasticOption]] too.
!
! Examples
!
! - [test 1](|classes|AbstractAdditiveElastoPlasticModel/examples/Export_test_1.F90)
!
! See also: [[obj_ImportPlasticOption]]

INTERFACE
  MODULE SUBROUTINE obj_ExportPlasticOption(obj, hdf5, group)
    CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(IN) :: obj
    !! model
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! open HDF5 file with write access
    CHARACTER(*), INTENT(IN) :: group
    !! path of the group of the model in the file
  END SUBROUTINE obj_ExportPlasticOption
END INTERFACE

!----------------------------------------------------------------------------
!                                              ImportPlasticOption@HDFMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Read the plastic options from an HDF5 file
!
! [[obj_Import]] calls this method after the elastic model and before
! the inputs. By default, the model has no options and the method reads
! nothing.
!
! Examples
!
! - [test 1](|classes|AbstractAdditiveElastoPlasticModel/examples/Export_test_1.F90)
!
! See also: [[obj_ExportPlasticOption]]

INTERFACE
  MODULE SUBROUTINE obj_ImportPlasticOption(obj, hdf5, group)
    CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(INOUT) :: obj
    !! model
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! open HDF5 file with read access
    CHARACTER(*), INTENT(IN) :: group
    !! path of the group of the model in the file
  END SUBROUTINE obj_ImportPlasticOption
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Deferred methods
!----------------------------------------------------------------------------

!----------------------------------------------------------------------------
!                                                        GetTotalPlasticProps
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Number of plastic parameters
!
! The parameters after the elastic block. It may depend on the options.

ABSTRACT INTERFACE
  PURE FUNCTION obj_GetTotalPlasticProps(obj) RESULT(ans)
    IMPORT :: AbstractAdditiveElastoPlasticModel_, I4B
    CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B) :: ans
    !! number of plastic parameters
  END FUNCTION obj_GetTotalPlasticProps
END INTERFACE

!----------------------------------------------------------------------------
!                                                          GetPlasticPropName
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Name of a plastic parameter

ABSTRACT INTERFACE
  FUNCTION obj_GetPlasticPropName(obj, indx) RESULT(ans)
    IMPORT :: AbstractAdditiveElastoPlasticModel_, I4B
    CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the parameter, 1 to GetTotalPlasticProps
    CHARACTER(:), ALLOCATABLE :: ans
    !! name of the parameter
  END FUNCTION obj_GetPlasticPropName
END INTERFACE

END MODULE AbstractAdditiveElastoPlasticModel_Class

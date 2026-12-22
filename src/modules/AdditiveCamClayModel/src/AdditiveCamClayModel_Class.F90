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
! date: 2026-11-08
! summary: Modified and original Cam clay models (small strain)
!
! [[AdditiveCamClayModel_]] is a critical state model for normally and
! lightly overconsolidated clays, in effective stress. The strain is the
! sum of an elastic and a plastic part. Stresses are tension positive
! outside the model. Inside it:
!
! - `p = -tr(sigma) / 3` (compression positive), `s = dev(sigma)`,
!   `q = sqrt(3/2) ||s||`;
! - `eps_v = -tr(eps)` (compression positive), `eps_s = sqrt(2/3) ||e||`.
!
! Yield functions, with the preconsolidation pressure `p_c`:
!
! - modified Cam clay (MCC): `f = q^2 / M^2 + p (p - p_c)`;
! - original Cam clay (OCC): `f = q + M p ln(p / p_c)`, with a corner at
!   `(p, q) = (p_c, 0)` and an exact corner return.
!
! The flow follows the yield function. The hardening is
! `p_c = p_cn exp(d eps_v^p / (lambda* - kappa*))` with
! `lambda* = lambda / (1 + e0)` and `kappa* = kappa / (1 + e0)`. `lambda`
! and `kappa` are the slopes of `e - ln p`, and `e0` is the initial void
! ratio.
!
! Elastic laws (option `elasticity`), part of the model:
!
! - `constantPoisson` (default): `K = p / kappa*`, with the exact
!   integration `p = p_n exp(d eps_v^e / kappa*)`. The shear modulus
!   comes from the secant bulk modulus of the step and a constant
!   Poisson ratio.
! - `constantShear`: the same `K` and a constant shear modulus `G`.
! - `hyperelastic`: Houlsby (1985), Borja and Tamagnini (1998),
!   `psi = p_r kappa* exp(eps_v^e / kappa*) + 3/2 mu eps_s^e^2` with
!   `mu = mu0 + alpha p_r exp(eps_v^e / kappa*)`. The law is conservative
!   with a symmetric tangent; `eps^e = 0` at `p = p_r` (`referencePressure`).
!
! The return is radial in the deviatoric plane. A local Newton method
! solves three scalar equations for the elastic volumetric measure,
! `d gamma` and `ln p_c`. The consistent tangent comes from the implicit
! differentiation of the local equations.
!
! Parameters (`props`, 11; the model has no elastic block):
!
! - 1: `compressionIndex`, 2: `swellingIndex`, 3: `criticalStateRatio`
!   (M; the input `frictionAngle` gives M at import), 4: `voidRatio`;
! - 5: `poissonRatio`, 6: `shearModulus`, 7: `couplingCoefficient`,
!   8: `referencePressure`;
! - 9: `OCR`, 10: `preconsolidationPressure`, 11: `minimumPressure`.
!
! Parameters that the options do not use keep their default values. The
! reference elastic moduli (`GetReferenceElasticParam`) are the moduli at
! `referencePressure`.
!
! Internal variables (10). The plastic strain (engineering Voigt, tension
! positive) is a separate argument of `Update`.
!
! - 1: equivalent (deviatoric) plastic strain, the sum of `d eps_s^p`;
! - 2: preconsolidation pressure `p_c` (stress like);
! - 3: plastic volumetric strain `eps_v^p` (compression positive);
! - 4: void ratio `e = (1 + e0) exp(-eps_v) - 1`;
! - 5:10: elastic strain (engineering Voigt). It is the total elastic
!   strain for `hyperelastic` (zero at `p = p_r`). Otherwise it is the
!   elastic strain from the initial state.
!
! Initial state (`InitializeInternal`): `p_0 > minimumPressure` must hold.
! `p_c0 = preconsolidationPressure` if you give its input, otherwise
! `p_c0 = OCR p_c(NC)`, the preconsolidation pressure of the yield surface
! through the initial stress.
!
! In toml, the table of the model names a property of the material for
! each input:
!
! ```toml
! name = "modifiedCamClay"          # or "originalCamClay"
! compressionIndexName = "lambda"
! swellingIndexName = "kappa"
! criticalStateRatioName = "M"      # or frictionAngleName (degree)
! voidRatioName = "e0"
! elasticity = "constantPoisson"    # constantShear, hyperelastic
! poissonRatioName = "nu"           # constantPoisson
! shearModulusName = "G"            # constantShear: G, hyperelastic: mu0
! couplingCoefficientName = "alpha" # hyperelastic
! referencePressureName = "pRef"
! OCRName = "OCR"                   # or preconsolidationPressureName
! minimumPressureName = "pMin"
! ```
!
! Changes:
!   - 2026-11-27: moved to classes from the elastoplasticity kernel,
!     without the Sekiguchi-Ohta and subloading options.

MODULE AdditiveCamClayModel_Class
USE AbstractAdditiveElastoPlasticModel_Class, ONLY: &
  AbstractAdditiveElastoPlasticModel_
USE AbstractInfinitesimalStrainModel_Class, ONLY: MaterialPointContext_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE tomlf, ONLY: toml_table

IMPLICIT NONE
PRIVATE

PUBLIC :: AdditiveCamClayModel_

INTEGER(I4B), PARAMETER :: CAMCLAY_TOTAL_INTERNAL = 10
!! number of internal variables
INTEGER(I4B), PARAMETER :: CAMCLAY_TOTAL_PROPS = 11
!! number of plastic parameters
INTEGER(I4B), PARAMETER :: CAMCLAY_TOTAL_INPUTS = 12
!! number of plastic inputs, the parameters and `frictionAngle`
INTEGER(I4B), PARAMETER :: CC_LAMBDA = 1
!! index of the compression index
INTEGER(I4B), PARAMETER :: CC_KAPPA = 2
!! index of the swelling index
INTEGER(I4B), PARAMETER :: CC_M = 3
!! index of the critical state ratio
INTEGER(I4B), PARAMETER :: CC_E0 = 4
!! index of the initial void ratio
INTEGER(I4B), PARAMETER :: CC_NU = 5
!! index of the Poisson ratio
INTEGER(I4B), PARAMETER :: CC_G0 = 6
!! index of the shear modulus
INTEGER(I4B), PARAMETER :: CC_ALPHA = 7
!! index of the coupling coefficient
INTEGER(I4B), PARAMETER :: CC_PREF = 8
!! index of the reference pressure
INTEGER(I4B), PARAMETER :: CC_OCR = 9
!! index of the overconsolidation ratio
INTEGER(I4B), PARAMETER :: CC_PC0 = 10
!! index of the initial preconsolidation pressure
INTEGER(I4B), PARAMETER :: CC_PMIN = 11
!! index of the minimum initial pressure
INTEGER(I4B), PARAMETER :: CC_INPUT_PHI = 12
!! index of the input `frictionAngle`
INTEGER(I4B), PARAMETER :: CC_YIELD_UNKNOWN = -1
!! code of an unknown model name
INTEGER(I4B), PARAMETER :: CC_YIELD_MODIFIED = 1
!! modified Cam clay
INTEGER(I4B), PARAMETER :: CC_YIELD_ORIGINAL = 2
!! original Cam clay
INTEGER(I4B), PARAMETER :: CC_ELASTIC_UNKNOWN = -1
!! code of an unknown elastic law
INTEGER(I4B), PARAMETER :: CC_ELASTIC_POISSON = 1
!! `constantPoisson`
INTEGER(I4B), PARAMETER :: CC_ELASTIC_SHEAR = 2
!! `constantShear`
INTEGER(I4B), PARAMETER :: CC_ELASTIC_HYPER = 3
!! hyperelastic
INTEGER(I4B), PARAMETER :: CC_INDX_PC = 2
!! internal variable: preconsolidation pressure
INTEGER(I4B), PARAMETER :: CC_INDX_EPSVP = 3
!! internal variable: plastic volumetric strain
INTEGER(I4B), PARAMETER :: CC_INDX_VOID = 4
!! internal variable: void ratio
INTEGER(I4B), PARAMETER :: CC_INDX_ELASTIC = 5
!! internal variable: first component of the elastic strain

!----------------------------------------------------------------------------
!                                                       AdditiveCamClayModel_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-08
! summary: Modified and original Cam clay models (small strain)

TYPE, EXTENDS(AbstractAdditiveElastoPlasticModel_) :: AdditiveCamClayModel_
  PRIVATE
  INTEGER(I4B) :: yieldType = CC_YIELD_MODIFIED
  !! `CC_YIELD_` code of the yield function
  INTEGER(I4B) :: elasticityType = CC_ELASTIC_POISSON
  !! `CC_ELASTIC_` code of the elastic law
  LOGICAL(LGT) :: pc0Given = .FALSE.
  !! true if the initial preconsolidation pressure is an input
CONTAINS
  ! @SetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: SetParam => obj_SetParam
  !! Set the default parameters
  PROCEDURE, PUBLIC, PASS(obj) :: ImportPlasticOptionFromToml => &
    obj_ImportPlasticOptionFromToml
  !! Import the yield function, the elastic law and the initial state
  PROCEDURE, PUBLIC, PASS(obj) :: ExportPlasticOption => &
    obj_ExportPlasticOption
  !! Write the yield function, the elastic law and the initial state
  PROCEDURE, PUBLIC, PASS(obj) :: ImportPlasticOption => &
    obj_ImportPlasticOption
  !! Read the yield function, the elastic law and the initial state

  ! @GetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: ValidateModel => obj_ValidateModel
  !! Check the options of the model
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalPlasticInputs => &
    obj_GetTotalPlasticInputs
  !! Number of inputs: the 11 parameters and `frictionAngle`
  PROCEDURE, PUBLIC, PASS(obj) :: GetPlasticInputName => &
    obj_GetPlasticInputName
  !! Name of an input
  PROCEDURE, PUBLIC, PASS(obj) :: IsPlasticInputRequired => &
    obj_IsPlasticInputRequired
  !! True for the inputs that the material must give
  PROCEDURE, PUBLIC, PASS(obj) :: PlasticPropsFromInput => &
    obj_PlasticPropsFromInput
  !! Parameters from the inputs, M from `frictionAngle`
  PROCEDURE, PUBLIC, PASS(obj) :: ValidatePlasticProps => &
    obj_ValidatePlasticProps
  !! Check the parameters of a point
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalPlasticProps => &
    obj_GetTotalPlasticProps
  !! Number of parameters, 11
  PROCEDURE, PUBLIC, PASS(obj) :: GetPlasticPropName => &
    obj_GetPlasticPropName
  !! Name of a parameter
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalInternal => obj_GetTotalInternal
  !! Number of internal variables, 10
  PROCEDURE, PUBLIC, PASS(obj) :: GetInternalName => obj_GetInternalName
  !! Name of an internal variable
  PROCEDURE, PUBLIC, PASS(obj) :: IsStressLikeInternal => &
    obj_IsStressLikeInternal
  !! True for the preconsolidation pressure
  PROCEDURE, PUBLIC, PASS(obj) :: IsTangentSymmetric => &
    obj_IsTangentSymmetric
  !! False, the consistent tangent is unsymmetric
  PROCEDURE, PUBLIC, PASS(obj) :: IsElasticityConstant => &
    obj_IsElasticityConstant
  !! False, the elastic moduli depend on the pressure
  PROCEDURE, PUBLIC, PASS(obj) :: UsesElasticModel => obj_UsesElasticModel
  !! False, the elastic laws are part of the model
  PROCEDURE, PUBLIC, PASS(obj) :: GetElasticParam => obj_GetElasticParam
  !! Elastic parameters of the reference moduli
  PROCEDURE, PUBLIC, PASS(obj) :: GetC => obj_GetC
  !! Elastic tangent of the reference moduli
  PROCEDURE, PUBLIC, PASS(obj) :: GetInvC => obj_GetInvC
  !! Elastic compliance of the reference moduli
  PROCEDURE, PUBLIC, PASS(obj) :: GetElasticityType => &
    obj_GetElasticityType
  !! Isotropic
  PROCEDURE, PUBLIC, PASS(obj) :: GetYieldFunction => obj_GetYieldFunction
  !! Normalized value of the yield function
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the content

  ! @UpdateMethods
  PROCEDURE, PUBLIC, PASS(obj) :: GetReferenceElasticParam => &
    obj_GetReferenceElasticParam
  !! Bulk and shear modulus at `referencePressure`
  PROCEDURE, PUBLIC, PASS(obj) :: GetElasticTangent => &
    obj_GetElasticTangent
  !! Isotropic tangent of the reference moduli
  PROCEDURE, PUBLIC, PASS(obj) :: GetElasticTangentAt => &
    obj_GetElasticTangentAt
  !! Elastic tangent at a stress and internal state
  PROCEDURE, PUBLIC, PASS(obj) :: InitializeInternal => &
    obj_InitializeInternal
  !! Internal variables of an initial stress
  PROCEDURE, PUBLIC, PASS(obj) :: Update => obj_Update
  !! Return mapping and consistent tangent
END TYPE AdditiveCamClayModel_

!----------------------------------------------------------------------------
!                                                         SetParam@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-08
! summary: Set the default parameters
!
! `yieldType` is `modified` or `original` (also the model names
! `modifiedCamClay`, `originalCamClay`), and `elasticity` is
! `constantPoisson` (default), `constantShear` or `hyperelastic`; both in
! any case. The optional parameters default to `poissonRatio = 0.3`,
! `OCR = 1` and zero. A Debug build checks the names and the parameters
! with [[obj_ValidatePlasticProps]].
!
! Changes:
!   - 2026-11-27: the yield function and the elastic law are names.
!
! Examples
!
! - [test 1](|classes|AdditiveCamClayModel/examples/SetParam_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetParam(obj, yieldType, compressionIndex, &
                                 swellingIndex, M, voidRatio, &
                                 referencePressure, elasticity, &
                                 poissonRatio, shearModulus, &
                                 couplingCoefficient, OCR, &
                                 preconsolidationPressure, minimumPressure)
    CLASS(AdditiveCamClayModel_), INTENT(INOUT) :: obj
    !! model
    CHARACTER(*), INTENT(IN) :: yieldType
    !! modified or original
    REAL(DFP), INTENT(IN) :: compressionIndex
    !! slope lambda of e - ln p of the normal compression line
    REAL(DFP), INTENT(IN) :: swellingIndex
    !! slope kappa of e - ln p of the unloading line
    REAL(DFP), INTENT(IN) :: M
    !! critical state ratio
    REAL(DFP), INTENT(IN) :: voidRatio
    !! initial void ratio e0
    REAL(DFP), INTENT(IN) :: referencePressure
    !! pressure of the reference moduli (and `p_r` of hyperelastic)
    CHARACTER(*), OPTIONAL, INTENT(IN) :: elasticity
    !! elastic law, default `constantPoisson`
    REAL(DFP), OPTIONAL, INTENT(IN) :: poissonRatio
    !! Poisson ratio of `constantPoisson`, default 0.3
    REAL(DFP), OPTIONAL, INTENT(IN) :: shearModulus
    !! G of `constantShear`, mu0 of hyperelastic, default 0
    REAL(DFP), OPTIONAL, INTENT(IN) :: couplingCoefficient
    !! alpha of hyperelastic, default 0
    REAL(DFP), OPTIONAL, INTENT(IN) :: OCR
    !! overconsolidation ratio, default 1
    REAL(DFP), OPTIONAL, INTENT(IN) :: preconsolidationPressure
    !! initial preconsolidation pressure; replaces OCR if present
    REAL(DFP), OPTIONAL, INTENT(IN) :: minimumPressure
    !! minimum admissible initial pressure, default 0
  END SUBROUTINE obj_SetParam
END INTERFACE

!----------------------------------------------------------------------------
!                                      ImportPlasticOptionFromToml@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-24
! summary: Import the yield function, the elastic law and the initial state
!
! Reads `name` and `elasticity`. The name is `modifiedCamClay` (MCC),
! `originalCamClay` (OCC) or `camClay`. The key
! `preconsolidationPressureName` decides whether the initial
! preconsolidation pressure or OCR sets the initial state. An
! unknown name or law gives an unknown code that [[obj_ValidateModel]]
! reports.
!
! Examples
!
! - [test 1](|classes|AdditiveCamClayModel/examples/ImportPlasticOptionFromToml_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_ImportPlasticOptionFromToml(obj, table)
    CLASS(AdditiveCamClayModel_), INTENT(INOUT) :: obj
    !! model
    TYPE(toml_table), INTENT(INOUT) :: table
    !! table of the model
  END SUBROUTINE obj_ImportPlasticOptionFromToml
END INTERFACE

!----------------------------------------------------------------------------
!                                              ExportPlasticOption@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Write the plastic options to an HDF5 file
!
! Writes the codes `yieldType` and `elasticityType` to
! `group/IntR0`, and `pc0Given` to `group/BoolR0/pc0Given`.
! [[AbstractAdditiveElastoPlasticModel_:Export]] calls this method.
!
! Examples
!
! - [test 1](|classes|AbstractAdditiveElastoPlasticModel/examples/Export_test_1.F90)
!
! See also: [[AdditiveCamClayModel_:ImportPlasticOption]]

INTERFACE
  MODULE SUBROUTINE obj_ExportPlasticOption(obj, hdf5, group)
    CLASS(AdditiveCamClayModel_), INTENT(IN) :: obj
    !! model
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! open HDF5 file with write access
    CHARACTER(*), INTENT(IN) :: group
    !! path of the group of the model in the file
  END SUBROUTINE obj_ExportPlasticOption
END INTERFACE

!----------------------------------------------------------------------------
!                                              ImportPlasticOption@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Read the plastic options from an HDF5 file
!
! Reads `group/IntR0/yieldType`, `group/IntR0/elasticityType` and
! `group/BoolR0/pc0Given`. They must exist.
! [[AbstractAdditiveElastoPlasticModel_:Import]] calls this method.
!
! Examples
!
! - [test 1](|classes|AbstractAdditiveElastoPlasticModel/examples/Export_test_1.F90)
!
! See also: [[AdditiveCamClayModel_:ExportPlasticOption]]

INTERFACE
  MODULE SUBROUTINE obj_ImportPlasticOption(obj, hdf5, group)
    CLASS(AdditiveCamClayModel_), INTENT(INOUT) :: obj
    !! model
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! open HDF5 file with read access
    CHARACTER(*), INTENT(IN) :: group
    !! path of the group of the model in the file
  END SUBROUTINE obj_ImportPlasticOption
END INTERFACE

!----------------------------------------------------------------------------
!                                                    ValidateModel@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-27
! summary: Check the options of the model
!
! The check of [[AbstractAdditiveElastoPlasticModel_]] comes first. Then
! the model name and the elastic law must be valid.
!
! Examples
!
! - [test 1](|classes|AdditiveCamClayModel/examples/ValidateModel_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_ValidateModel(obj, isok, msg)
    CLASS(AdditiveCamClayModel_), INTENT(IN) :: obj
    !! model
    LOGICAL(LGT), INTENT(OUT) :: isok
    !! false if you cannot use the model
    CHARACTER(:), ALLOCATABLE, OPTIONAL, INTENT(OUT) :: msg
    !! reason if isok is false, otherwise empty
  END SUBROUTINE obj_ValidateModel
END INTERFACE

!----------------------------------------------------------------------------
!                                            GetTotalPlasticInputs@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-24
! summary: Number of inputs: the 11 parameters and frictionAngle
!
! Examples
!
! - [test 1](|classes|AdditiveCamClayModel/examples/GetTotalPlasticInputs_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_GetTotalPlasticInputs(obj) RESULT(ans)
    CLASS(AdditiveCamClayModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B) :: ans
    !! number of plastic inputs
  END FUNCTION obj_GetTotalPlasticInputs
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetPlasticInputName@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-24
! summary: Name of an input
!
! Inputs 1 to 11 have the names of the parameters; input 12 is
! `frictionAngle`, an alternative to `criticalStateRatio`.
!
! Examples
!
! - [test 1](|classes|AdditiveCamClayModel/examples/GetPlasticInputName_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetPlasticInputName(obj, indx) RESULT(ans)
    CLASS(AdditiveCamClayModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the plastic input
    CHARACTER(:), ALLOCATABLE :: ans
    !! name of the input
  END FUNCTION obj_GetPlasticInputName
END INTERFACE

!----------------------------------------------------------------------------
!                                           IsPlasticInputRequired@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-24
! summary: True for the inputs that the material must give
!
! `compressionIndex`, `swellingIndex`, `voidRatio` and
! `referencePressure`; `poissonRatio` with `constantPoisson` and
! `shearModulus` with the other laws.
!
! Examples
!
! - [test 1](|classes|AdditiveCamClayModel/examples/IsPlasticInputRequired_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_IsPlasticInputRequired(obj, indx) RESULT(ans)
    CLASS(AdditiveCamClayModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the plastic input
    LOGICAL(LGT) :: ans
    !! true if the material must give the input
  END FUNCTION obj_IsPlasticInputRequired
END INTERFACE

!----------------------------------------------------------------------------
!                                            PlasticPropsFromInput@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-24
! summary: Parameters from the inputs, M from frictionAngle
!
! Defaults: `poissonRatio` 0.3, `OCR` 1 (also when the preconsolidation
! pressure is an input), the others zero. `frictionAngle` (degree,
! triaxial compression) gives `M = 6 sin(phi) / (3 - sin(phi))`. `isok`
! is false unless one of `criticalStateRatio` and
! `frictionAngle` is present, and not both.
!
! Examples
!
! - [test 1](|classes|AdditiveCamClayModel/examples/PlasticPropsFromInput_test_1.F90)

INTERFACE
  MODULE PURE SUBROUTINE obj_PlasticPropsFromInput(obj, vals, isGiven, &
                                                   props, isok, msg)
    CLASS(AdditiveCamClayModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: vals(:)
    !! values of the plastic inputs at the point
    LOGICAL(LGT), INTENT(IN) :: isGiven(:)
    !! true for the plastic inputs that the material gives
    REAL(DFP), INTENT(INOUT) :: props(:)
    !! plastic parameters of the point
    LOGICAL(LGT), INTENT(OUT) :: isok
    !! false if the inputs do not define the parameters
    CHARACTER(:), ALLOCATABLE, OPTIONAL, INTENT(OUT) :: msg
    !! reason if isok is false, otherwise empty
  END SUBROUTINE obj_PlasticPropsFromInput
END INTERFACE

!----------------------------------------------------------------------------
!                                             ValidatePlasticProps@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-24
! summary: Check the parameters of a point
!
! `0 < swellingIndex < compressionIndex`; `criticalStateRatio`,
! `voidRatio` and `referencePressure` positive; `OCR >= 1`;
! `poissonRatio` in (-1, 0.5) with `constantPoisson`; a positive shear
! modulus at `referencePressure` with the other laws.
!
! Changes:
!   - 2026-11-27: checks the reference shear modulus, which SetParam
!     checked before.
!
! Examples
!
! - [test 1](|classes|AdditiveCamClayModel/examples/ValidatePlasticProps_test_1.F90)

INTERFACE
  MODULE PURE SUBROUTINE obj_ValidatePlasticProps(obj, props, isok, msg)
    CLASS(AdditiveCamClayModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: props(:)
    !! plastic parameters of the point
    LOGICAL(LGT), INTENT(OUT) :: isok
    !! false if a parameter is not admissible
    CHARACTER(:), ALLOCATABLE, OPTIONAL, INTENT(OUT) :: msg
    !! reason if isok is false, otherwise empty
  END SUBROUTINE obj_ValidatePlasticProps
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetTotalPlasticProps@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-08
! summary: Number of parameters, 11
!
! Examples
!
! - [test 1](|classes|AdditiveCamClayModel/examples/GetTotalPlasticProps_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_GetTotalPlasticProps(obj) RESULT(ans)
    CLASS(AdditiveCamClayModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B) :: ans
    !! number of plastic parameters
  END FUNCTION obj_GetTotalPlasticProps
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetPlasticPropName@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-08
! summary: Name of a parameter
!
! An index out of range gives an empty string.
!
! Examples
!
! - [test 1](|classes|AdditiveCamClayModel/examples/GetPlasticPropName_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetPlasticPropName(obj, indx) RESULT(ans)
    CLASS(AdditiveCamClayModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the plastic parameter
    CHARACTER(:), ALLOCATABLE :: ans
    !! name of the parameter
  END FUNCTION obj_GetPlasticPropName
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetTotalInternal@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-08
! summary: Number of internal variables, 10
!
! Examples
!
! - [test 1](|classes|AdditiveCamClayModel/examples/GetTotalInternal_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_GetTotalInternal(obj) RESULT(ans)
    CLASS(AdditiveCamClayModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B) :: ans
    !! number of internal variables
  END FUNCTION obj_GetTotalInternal
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetInternalName@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-08
! summary: Name of an internal variable
!
! `equivalentPlasticStrain`, `preconsolidationPressure`,
! `plasticVolumetricStrain`, `voidRatio`, `elasticStrain11` to `13`; an
! empty string out of range.
!
! Examples
!
! - [test 1](|classes|AdditiveCamClayModel/examples/GetInternalName_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetInternalName(obj, indx) RESULT(ans)
    CLASS(AdditiveCamClayModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the internal variable
    CHARACTER(:), ALLOCATABLE :: ans
    !! name of the internal variable
  END FUNCTION obj_GetInternalName
END INTERFACE

!----------------------------------------------------------------------------
!                                             IsStressLikeInternal@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: True for the preconsolidation pressure
!
! The other internal variables are strains or the void ratio.
!
! Examples
!
! - [test 1](|classes|AdditiveCamClayModel/examples/IsStressLikeInternal_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_IsStressLikeInternal(obj, indx) RESULT(ans)
    CLASS(AdditiveCamClayModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the internal variable
    LOGICAL(LGT) :: ans
    !! true for a stress-like internal variable
  END FUNCTION obj_IsStressLikeInternal
END INTERFACE

!----------------------------------------------------------------------------
!                                               IsTangentSymmetric@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-08
! summary: False, the consistent tangent is unsymmetric
!
! The flow direction depends on `p_c` and the hypoelastic moduli on the
! pressure.
!
! Examples
!
! - [test 1](|classes|AdditiveCamClayModel/examples/IsTangentSymmetric_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_IsTangentSymmetric(obj, props) RESULT(ans)
    CLASS(AdditiveCamClayModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: props(:)
    !! parameters of the point
    LOGICAL(LGT) :: ans
    !! false
  END FUNCTION obj_IsTangentSymmetric
END INTERFACE

!----------------------------------------------------------------------------
!                                             IsElasticityConstant@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-08
! summary: False, the elastic moduli depend on the pressure
!
! Examples
!
! - [test 1](|classes|AdditiveCamClayModel/examples/IsElasticityConstant_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_IsElasticityConstant(obj) RESULT(ans)
    CLASS(AdditiveCamClayModel_), INTENT(IN) :: obj
    !! model
    LOGICAL(LGT) :: ans
    !! false
  END FUNCTION obj_IsElasticityConstant
END INTERFACE

!----------------------------------------------------------------------------
!                                                 UsesElasticModel@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: False, the elastic laws are part of the model
!
! The local Newton method of `Update` codes the laws, so the
! model has no elastic block and no elastic model.
!
! Examples
!
! - [test 1](|classes|AdditiveCamClayModel/examples/UsesElasticModel_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_UsesElasticModel(obj) RESULT(ans)
    CLASS(AdditiveCamClayModel_), INTENT(IN) :: obj
    !! model
    LOGICAL(LGT) :: ans
    !! false
  END FUNCTION obj_UsesElasticModel
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetElasticParam@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Elastic parameters of the reference moduli
!
! The values come from a linear elastic model. It uses the reference
! moduli of the default parameters and the plane flags of this model.
! [[obj_GetC]], [[obj_GetInvC]] and [[obj_GetElasticityType]] work the
! same way.
!
! Examples
!
! - [test 1](|classes|AdditiveCamClayModel/examples/GetElasticParam_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_GetElasticParam( &
    obj, poissonRatio, shearModulus, lambda, youngsModulus, stiffnessPower, &
    C, invC, nrowC, ncolC, nrowInvC, ncolInvC)
    CLASS(AdditiveCamClayModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: poissonRatio
    !! Poisson ratio
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: shearModulus
    !! shear modulus
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: lambda
    !! Lame constant lambda
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: youngsModulus
    !! Young modulus
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: stiffnessPower
    !! stiffness power, not used
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: C(:, :)
    !! elastic tangent
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: invC(:, :)
    !! elastic compliance
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: nrowC
    !! number of rows of C
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: ncolC
    !! number of columns of C
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: nrowInvC
    !! number of rows of `invC`
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: ncolInvC
    !! number of columns of `invC`
  END SUBROUTINE obj_GetElasticParam
END INTERFACE

!----------------------------------------------------------------------------
!                                                             GetC@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Elastic tangent of the reference moduli
!
! Examples
!
! - [test 1](|classes|AdditiveCamClayModel/examples/GetC_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_GetC(obj, C, nrow, ncol)
    CLASS(AdditiveCamClayModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(INOUT) :: C(:, :)
    !! elastic tangent
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns
  END SUBROUTINE obj_GetC
END INTERFACE

!----------------------------------------------------------------------------
!                                                          GetInvC@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Elastic compliance of the reference moduli
!
! Examples
!
! - [test 1](|classes|AdditiveCamClayModel/examples/GetInvC_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_GetInvC(obj, invC, nrow, ncol)
    CLASS(AdditiveCamClayModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(INOUT) :: invC(:, :)
    !! elastic compliance
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns
  END SUBROUTINE obj_GetInvC
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetElasticityType@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Isotropic
!
! The type of the linear elastic model of the reference moduli.
!
! Examples
!
! - [test 1](|classes|AdditiveCamClayModel/examples/GetElasticityType_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetElasticityType(obj) RESULT(ans)
    CLASS(AdditiveCamClayModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B) :: ans
    !! elasticity type of `TypeElasticityOpt`
  END FUNCTION obj_GetElasticityType
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetYieldFunction@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-08
! summary: Normalized value of the yield function
!
! MCC `f / p_c^2`, OCC `f / p_c`; 1 if `p_c <= 0` or, for OCC, `p <= 0`.
!
! Examples
!
! - [test 1](|classes|AdditiveCamClayModel/examples/GetYieldFunction_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_GetYieldFunction(obj, props, stress, internal) &
    RESULT(ans)
    CLASS(AdditiveCamClayModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: props(:)
    !! parameters of the point
    REAL(DFP), INTENT(IN) :: stress(6)
    !! stress
    REAL(DFP), INTENT(IN) :: internal(:)
    !! internal variables
    REAL(DFP) :: ans
    !! normalized value of the yield function
  END FUNCTION obj_GetYieldFunction
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Display@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-08
! summary: Display the content
!
! Changes:
!   - 2026-12-18: `obj` is `INTENT(IN)` (#1245).
!
! Examples
!
! - [test 1](|classes|AdditiveCamClayModel/examples/Display_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitNo)
    CLASS(AdditiveCamClayModel_), INTENT(IN) :: obj
    !! model
    CHARACTER(*), INTENT(IN) :: msg
    !! message
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit number
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                      GetReferenceElasticParam@UpdateMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-20
! summary: Bulk and shear modulus at referencePressure
!
! `K = p_r / kappa*`, and `G` of the elastic law at `p_r`. Damping,
! viscous boundaries and scales use them.
!
! Examples
!
! - [test 1](|classes|AdditiveCamClayModel/examples/GetReferenceElasticParam_test_1.F90)

INTERFACE
  MODULE PURE SUBROUTINE obj_GetReferenceElasticParam(obj, props, &
                                                      bulkModulus, &
                                                      shearModulus)
    CLASS(AdditiveCamClayModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: props(:)
    !! parameters of the point
    REAL(DFP), INTENT(OUT) :: bulkModulus
    !! bulk modulus at `referencePressure`
    REAL(DFP), INTENT(OUT) :: shearModulus
    !! shear modulus at `referencePressure`
  END SUBROUTINE obj_GetReferenceElasticParam
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetElasticTangent@UpdateMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Isotropic tangent of the reference moduli
!
! Examples
!
! - [test 1](|classes|AdditiveCamClayModel/examples/GetElasticTangent_test_1.F90)

INTERFACE
  MODULE PURE SUBROUTINE obj_GetElasticTangent(obj, props, Ce)
    CLASS(AdditiveCamClayModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: props(:)
    !! parameters of the point
    REAL(DFP), INTENT(INOUT) :: Ce(6, 6)
    !! elastic tangent
  END SUBROUTINE obj_GetElasticTangent
END INTERFACE

!----------------------------------------------------------------------------
!                                           GetElasticTangentAt@UpdateMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-08
! summary: Elastic tangent at a stress and internal state
!
! Hypoelastic laws: `K = p / kappa*` at the pressure of the stress
! (`p_r` if it is not positive), `G` of the law. Hyperelastic: the
! tangent at the elastic strain of the internal variables.
!
! Examples
!
! - [test 1](|classes|AdditiveCamClayModel/examples/GetElasticTangentAt_test_1.F90)

INTERFACE
  MODULE PURE SUBROUTINE obj_GetElasticTangentAt(obj, props, stress, &
                                                 internal, Ce)
    CLASS(AdditiveCamClayModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: props(:)
    !! parameters of the point
    REAL(DFP), INTENT(IN) :: stress(6)
    !! stress of the state
    REAL(DFP), INTENT(IN) :: internal(:)
    !! internal variables of the state
    REAL(DFP), INTENT(INOUT) :: Ce(6, 6)
    !! elastic tangent
  END SUBROUTINE obj_GetElasticTangentAt
END INTERFACE

!----------------------------------------------------------------------------
!                                            InitializeInternal@UpdateMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-08
! summary: Internal variables of an initial stress
!
! `p_c0` from OCR or from the preconsolidation pressure you give (see the
! module) and the void ratio `e0`. For hyperelastic, it also gives the
! elastic strain of the stress. `info` is failure if
! `p_0 <= minimumPressure` or if the stress is outside the given yield
! surface.
!
! Examples
!
! - [test 1](|classes|AdditiveCamClayModel/examples/InitializeInternal_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_InitializeInternal(obj, props, stress, internal, &
                                           info)
    CLASS(AdditiveCamClayModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: props(:)
    !! parameters of the point
    REAL(DFP), INTENT(IN) :: stress(6)
    !! initial stress
    REAL(DFP), INTENT(INOUT) :: internal(:)
    !! internal variables
    INTEGER(I4B), INTENT(OUT) :: info
    !! elastic, or failure
  END SUBROUTINE obj_InitializeInternal
END INTERFACE

!----------------------------------------------------------------------------
!                                                        Update@UpdateMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-08
! summary: Return mapping and consistent tangent
!
! See the module and the submodule. `info` is one of elastic, plastic,
! apex (the corner of OCC) or failure (non-positive pressure or `p_c`).
! It is -2 if the local Newton method does not converge.
!
! Examples
!
! - [test 1](|classes|AdditiveCamClayModel/examples/Update_test_1.F90)
! - [test 2](|classes|AdditiveCamClayModel/examples/Update_test_2.F90)
! - [test 3](|classes|AdditiveCamClayModel/examples/Update_test_3.F90)

INTERFACE
  MODULE PURE SUBROUTINE obj_Update(obj, props, strain0, strain, stress0, &
                                    plasticStrain0, internal0, stress, &
                                    plasticStrain, internal, D, info, ctx)
    CLASS(AdditiveCamClayModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: props(:)
    !! parameters of the point
    REAL(DFP), INTENT(IN) :: strain0(6)
    !! committed total strain (engineering shear)
    REAL(DFP), INTENT(IN) :: strain(6)
    !! current total strain (engineering shear)
    REAL(DFP), INTENT(IN) :: stress0(6)
    !! committed stress
    REAL(DFP), INTENT(IN) :: plasticStrain0(:)
    !! committed plastic strain, size 6
    REAL(DFP), INTENT(IN) :: internal0(:)
    !! committed internal variables, size 10
    REAL(DFP), INTENT(OUT) :: stress(6)
    !! updated stress
    REAL(DFP), INTENT(INOUT) :: plasticStrain(:)
    !! updated plastic strain, size 6
    REAL(DFP), INTENT(INOUT) :: internal(:)
    !! updated internal variables, size 10
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: D(6, 6)
    !! consistent tangent
    INTEGER(I4B), INTENT(OUT) :: info
    !! elastic, plastic, apex, failure or -2
    TYPE(MaterialPointContext_), OPTIONAL, INTENT(IN) :: ctx
    !! context of the point, not used
  END SUBROUTINE obj_Update
END INTERFACE

END MODULE AdditiveCamClayModel_Class

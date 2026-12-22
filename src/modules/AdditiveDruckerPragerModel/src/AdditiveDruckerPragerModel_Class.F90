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
! date: 2026-11-02
! summary: Drucker-Prager plasticity with linear cohesion hardening
!
! [[AdditiveDruckerPragerModel_]] is small strain Drucker-Prager
! plasticity, associative or non-associative, with linear isotropic
! hardening of the cohesion. The strain is the sum of an elastic and a
! plastic part. The return mapping goes to the smooth cone or to the
! apex, and the tangent is the consistent tangent. See de Souza Neto,
! Peric and Owen, Computational Methods for Plasticity (2008), Section
! 8.3. Tension is positive, and `p = tr(sigma) / 3`.
!
! $$ \Phi = \sqrt{J_2(s)} + \eta p - \xi c(\bar{\varepsilon}^p), \quad
!    \Psi = \sqrt{J_2(s)} + \bar{\eta} p $$
!
! $$ c = c_0 + H \bar{\varepsilon}^p, \quad
!    \dot{\bar{\varepsilon}}^p = \xi \dot{\gamma} $$
!
! Return to the cone, from `sigma_tr = sigma_n + Ce (eps - eps_n)`:
!
! - `A = 1 / (G + K eta etaBar + xi^2 H)`, `dgamma = Phi_tr A`;
! - valid if `sqrt(J2_tr) - G dgamma >= 0`;
! - `s = (1 - G dgamma / sqrt(J2_tr)) s_tr`, `p = p_tr - K etaBar dgamma`;
! - `epsBar = epsBar_n + xi dgamma`.
!
! Return to the apex, with `alpha = xi / etaBar` and `beta = xi / eta`:
!
! - `depsv = (p_tr - beta c_n) / (K + alpha beta H)`;
! - `s = 0`, `p = p_tr - K depsv`, `epsBar = epsBar_n + alpha depsv`.
!
! The plastic strain is `eps_p = eps_p_n + deps - invCe (sigma - sigma_n)`.
! Consistent tangent of the cone, with `N = s_tr / ||s_tr||`:
!
! $$ D = 2G (1 - G \Delta\gamma / \sqrt{J_2^{tr}}) P_{dev}
!  + 2G (G \Delta\gamma / \sqrt{J_2^{tr}} - G A) N \otimes N
!  - \sqrt{2} G A K (\eta N \otimes I + \bar{\eta} I \otimes N)
!  + K (1 - K \eta \bar{\eta} A) I \otimes I $$
!
! Consistent tangent of the apex:
!
! $$ D = K (1 - K / (K + \alpha \beta H)) I \otimes I $$
!
! The tangent is not symmetric if `eta /= etaBar` (non-associative flow).
!
! The option `mohrCoulombMatch` decides how the cone parameters come from
! the friction angle `phi` and the dilatancy angle `psi`:
!
! - `outerCone` (default): `eta = 6 sin(phi) / (sqrt(3) (3 - sin(phi)))`
!   and `xi = 6 cos(phi) / (sqrt(3) (3 - sin(phi)))`;
! - `innerCone`: the same with `3 + sin(phi)`;
! - `planeStrain`: `eta = 3 tan(phi) / sqrt(9 + 12 tan(phi)^2)` and
!   `xi = 3 / sqrt(9 + 12 tan(phi)^2)`;
! - `none`: `eta`, `etaBar` and `xi` are parameters themselves.
!
! `etaBar` follows the formula of `eta` with `psi`. `props` starts with
! the block of the elastic model (`elasticity`, isotropic by default). The
! plastic parameters follow:
!
! - 1: `cohesion`, 2: `cohesionHardeningModulus`;
! - with a match: 3: `frictionAngle`, 4: `dilatancyAngle` (degree);
! - with `none`: 3: `eta`, 4: `etaBar`, 5: `xi`.
!
! The returns need isotropic elasticity with constant moduli. The model has
! one internal variable, the equivalent plastic strain. The plastic strain
! is a separate argument of `Update`.
!
! In toml, the table of the model names a property of the material for
! each input:
!
! ```toml
! name = "druckerPrager"
! youngsModulusName = "youngsModulus"
! poissonRatioName = "poissonRatio"
! cohesionName = "cohesion"
! frictionAngleName = "frictionAngle"  # degree
! dilatancyAngleName = "dilatancyAngle"  # degree, default frictionAngle
! cohesionHardeningModulusName = "cohesionHardeningModulus"  # default 0
! mohrCoulombMatch = "outerCone"  # outerCone, innerCone, planeStrain, none
! # etaName, etaBarName, xiName with mohrCoulombMatch = "none"
! ```
!
! Changes:
!   - 2026-11-27: moved to classes from the elastoplasticity kernel. The
!     options type `DruckerPragerOpt_` and the function
!     `DruckerPragerParam` became private. [[obj_ValidateModel]] reports
!     an unknown `mohrCoulombMatch`.

MODULE AdditiveDruckerPragerModel_Class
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

PUBLIC :: AdditiveDruckerPragerModel_

INTEGER(I4B), PARAMETER :: DP_TOTAL_INTERNAL = 1
!! number of internal variables
INTEGER(I4B), PARAMETER :: DP_C = 1
!! index of the cohesion in the plastic parameters
INTEGER(I4B), PARAMETER :: DP_H = 2
!! index of the cohesion hardening modulus in the plastic parameters
INTEGER(I4B), PARAMETER :: DP_PHI = 3
!! index of the friction angle in the plastic parameters (a match)
INTEGER(I4B), PARAMETER :: DP_PSI = 4
!! index of the dilatancy angle in the plastic parameters (a match)
INTEGER(I4B), PARAMETER :: DP_ETA = 3
!! index of `eta` in the plastic parameters (`none`)
INTEGER(I4B), PARAMETER :: DP_ETABAR = 4
!! index of `etaBar` in the plastic parameters (`none`)
INTEGER(I4B), PARAMETER :: DP_XI = 5
!! index of `xi` in the plastic parameters (`none`)

INTEGER(I4B), PARAMETER :: DP_MATCH_UNKNOWN = -1
!! code of an unknown value of `mohrCoulombMatch`
INTEGER(I4B), PARAMETER :: DP_MATCH_NONE = 0
!! `eta`, `etaBar` and `xi` are parameters
INTEGER(I4B), PARAMETER :: DP_MATCH_OUTER = 1
!! outer cone of Mohr-Coulomb
INTEGER(I4B), PARAMETER :: DP_MATCH_INNER = 2
!! inner cone of Mohr-Coulomb
INTEGER(I4B), PARAMETER :: DP_MATCH_PLANESTRAIN = 3
!! plane strain match of Mohr-Coulomb

!----------------------------------------------------------------------------
!                                                 AdditiveDruckerPragerModel_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-02
! summary: Drucker-Prager plasticity with linear cohesion hardening

TYPE, EXTENDS(AbstractAdditiveElastoPlasticModel_) :: &
  AdditiveDruckerPragerModel_
  PRIVATE
  INTEGER(I4B) :: matchType = DP_MATCH_NONE
  !! `mohrCoulombMatch`, a `DP_MATCH_` code
CONTAINS
  ! @SetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: SetParam => obj_SetParam
  !! Set `eta`, `etaBar` and `xi` directly (`mohrCoulombMatch` = none)
  PROCEDURE, PUBLIC, PASS(obj) :: SetAngleParam => obj_SetAngleParam
  !! Set the angles of a Mohr-Coulomb match
  PROCEDURE, PUBLIC, PASS(obj) :: ImportPlasticOptionFromToml => &
    obj_ImportPlasticOptionFromToml
  !! Import the option `mohrCoulombMatch`
  PROCEDURE, PUBLIC, PASS(obj) :: ExportPlasticOption => &
    obj_ExportPlasticOption
  !! Write the option `mohrCoulombMatch`
  PROCEDURE, PUBLIC, PASS(obj) :: ImportPlasticOption => &
    obj_ImportPlasticOption
  !! Read the option `mohrCoulombMatch`

  ! @GetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: IsPlasticInputRequired => &
    obj_IsPlasticInputRequired
  !! Cohesion, and the friction angle or eta and xi
  PROCEDURE, PUBLIC, PASS(obj) :: PlasticPropsFromInput => &
    obj_PlasticPropsFromInput
  !! Plastic parameters from the inputs, associative flow by default
  PROCEDURE, PUBLIC, PASS(obj) :: ValidateModel => obj_ValidateModel
  !! Check the elastic model and `mohrCoulombMatch`
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalPlasticProps => &
    obj_GetTotalPlasticProps
  !! Number of plastic parameters, 4 or 5
  PROCEDURE, PUBLIC, PASS(obj) :: GetPlasticPropName => obj_GetPlasticPropName
  !! Name of a plastic parameter
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalInternal => obj_GetTotalInternal
  !! Number of internal variables, 1
  PROCEDURE, PUBLIC, PASS(obj) :: GetInternalName => obj_GetInternalName
  !! Name of an internal variable
  PROCEDURE, PUBLIC, PASS(obj) :: ValidatePlasticProps => &
    obj_ValidatePlasticProps
  !! Admissible cone parameters and no softening
  PROCEDURE, PUBLIC, PASS(obj) :: IsTangentSymmetric => &
    obj_IsTangentSymmetric
  !! True for associative flow
  PROCEDURE, PUBLIC, PASS(obj) :: GetYieldFunction => obj_GetYieldFunction
  !! Value of the yield function

  ! @UpdateMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Update => obj_Update
  !! Return to the cone or the apex, and the consistent tangent
END TYPE AdditiveDruckerPragerModel_

!----------------------------------------------------------------------------
!                                                         SetParam@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-02
! summary: Set eta, etaBar and xi directly (`mohrCoulombMatch` = none)
!
! Sets `mohrCoulombMatch` to none and writes the default plastic parameters
! after the elastic block. Set the elastic model first. A Debug build
! checks the parameters with [[obj_ValidatePlasticProps]].
!
! Examples
!
! - [test 1](|classes|AdditiveDruckerPragerModel/examples/SetParam_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetParam(obj, cohesion, eta, etaBar, xi, hardening)
    CLASS(AdditiveDruckerPragerModel_), INTENT(INOUT) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: cohesion
    !! initial cohesion
    REAL(DFP), INTENT(IN) :: eta
    !! slope of the yield cone
    REAL(DFP), INTENT(IN) :: etaBar
    !! slope of the plastic potential
    REAL(DFP), INTENT(IN) :: xi
    !! factor of the cohesion
    REAL(DFP), OPTIONAL, INTENT(IN) :: hardening
    !! cohesion hardening modulus, default 0
  END SUBROUTINE obj_SetParam
END INTERFACE

!----------------------------------------------------------------------------
!                                                    SetAngleParam@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-20
! summary: Set the angles of a Mohr-Coulomb match
!
! `matchType` is `outerCone`, `innerCone` or `planeStrain`, in any case.
! The angles are in degree; the dilatancy angle is the friction angle if
! it is not given (associative flow). A Debug build checks `matchType`
! and the parameters.
!
! Examples
!
! - [test 1](|classes|AdditiveDruckerPragerModel/examples/SetAngleParam_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetAngleParam(obj, cohesion, frictionAngle, &
                                      dilatancyAngle, matchType, hardening)
    CLASS(AdditiveDruckerPragerModel_), INTENT(INOUT) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: cohesion
    !! initial cohesion
    REAL(DFP), INTENT(IN) :: frictionAngle
    !! friction angle in degree
    REAL(DFP), OPTIONAL, INTENT(IN) :: dilatancyAngle
    !! dilatancy angle in degree, default `frictionAngle`
    CHARACTER(*), INTENT(IN) :: matchType
    !! Mohr-Coulomb match
    REAL(DFP), OPTIONAL, INTENT(IN) :: hardening
    !! cohesion hardening modulus, default 0
  END SUBROUTINE obj_SetAngleParam
END INTERFACE

!----------------------------------------------------------------------------
!                                      ImportPlasticOptionFromToml@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-24
! summary: Import the option `mohrCoulombMatch`
!
! Reads `mohrCoulombMatch`: `outerCone` (default), `innerCone`,
! `planeStrain` or `none`, in any case. It decides the inputs: the angles,
! or `eta`, `etaBar` and `xi` with `none`. An unknown value gives an
! unknown match, which [[obj_ValidateModel]] reports.
!
! Examples
!
! - [test 1](|classes|AdditiveDruckerPragerModel/examples/ImportPlasticOptionFromToml_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_ImportPlasticOptionFromToml(obj, table)
    CLASS(AdditiveDruckerPragerModel_), INTENT(INOUT) :: obj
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
! summary: Write the option `mohrCoulombMatch` to an HDF5 file
!
! Writes `matchType` (the `DP_MATCH_` code of `mohrCoulombMatch`)
! to `group/IntR0/matchType`.
! [[AbstractAdditiveElastoPlasticModel_:Export]] calls this method.
!
! Examples
!
! - [test 1](|classes|AbstractAdditiveElastoPlasticModel/examples/Export_test_1.F90)
!
! See also: [[AdditiveDruckerPragerModel_:ImportPlasticOption]]

INTERFACE
  MODULE SUBROUTINE obj_ExportPlasticOption(obj, hdf5, group)
    CLASS(AdditiveDruckerPragerModel_), INTENT(IN) :: obj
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
! summary: Read the option `mohrCoulombMatch` from an HDF5 file
!
! Reads `group/IntR0/matchType`. It must exist.
! [[AbstractAdditiveElastoPlasticModel_:Import]] calls this method.
!
! Examples
!
! - [test 1](|classes|AbstractAdditiveElastoPlasticModel/examples/Export_test_1.F90)
!
! See also: [[AdditiveDruckerPragerModel_:ExportPlasticOption]]

INTERFACE
  MODULE SUBROUTINE obj_ImportPlasticOption(obj, hdf5, group)
    CLASS(AdditiveDruckerPragerModel_), INTENT(INOUT) :: obj
    !! model
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! open HDF5 file with read access
    CHARACTER(*), INTENT(IN) :: group
    !! path of the group of the model in the file
  END SUBROUTINE obj_ImportPlasticOption
END INTERFACE

!----------------------------------------------------------------------------
!                                           IsPlasticInputRequired@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-24
! summary: Cohesion, and the friction angle or eta and xi
!
! The material must give the cohesion and, with a match, the friction
! angle; with `none`, `eta` and `xi`. The others have defaults.
!
! Examples
!
! - [test 1](|classes|AdditiveDruckerPragerModel/examples/IsPlasticInputRequired_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_IsPlasticInputRequired(obj, indx) RESULT(ans)
    CLASS(AdditiveDruckerPragerModel_), INTENT(IN) :: obj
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
! summary: Plastic parameters from the inputs, associative flow by default
!
! The default of [[AbstractAdditiveElastoPlasticModel_]]; the dilatancy
! angle is the friction angle, and `etaBar` is `eta`, if it is not given.
!
! Examples
!
! - [test 1](|classes|AdditiveDruckerPragerModel/examples/PlasticPropsFromInput_test_1.F90)

INTERFACE
  MODULE PURE SUBROUTINE obj_PlasticPropsFromInput(obj, vals, isGiven, &
                                                   props, isok, msg)
    CLASS(AdditiveDruckerPragerModel_), INTENT(IN) :: obj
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
!                                                    ValidateModel@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-27
! summary: Check the elastic model and `mohrCoulombMatch`
!
! The check of [[AbstractAdditiveElastoPlasticModel_]] first: the model
! needs an elastic model that it supports. Then the model must know the
! value of `mohrCoulombMatch`.
!
! Examples
!
! - [test 1](|classes|AdditiveDruckerPragerModel/examples/ValidateModel_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_ValidateModel(obj, isok, msg)
    CLASS(AdditiveDruckerPragerModel_), INTENT(IN) :: obj
    !! model
    LOGICAL(LGT), INTENT(OUT) :: isok
    !! false if the model is not ready
    CHARACTER(:), ALLOCATABLE, OPTIONAL, INTENT(OUT) :: msg
    !! reason if isok is false, otherwise empty
  END SUBROUTINE obj_ValidateModel
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetTotalPlasticProps@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-02
! summary: Number of plastic parameters, 4 or 5
!
! 4 with a match: cohesion, hardening and two angles. 5 with `none`:
! cohesion, hardening, `eta`, `etaBar` and `xi`.
!
! Examples
!
! - [test 1](|classes|AdditiveDruckerPragerModel/examples/GetTotalPlasticProps_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_GetTotalPlasticProps(obj) RESULT(ans)
    CLASS(AdditiveDruckerPragerModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B) :: ans
    !! number of plastic parameters
  END FUNCTION obj_GetTotalPlasticProps
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetPlasticPropName@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-02
! summary: Name of a plastic parameter
!
! `cohesion`, `cohesionHardeningModulus`, then `frictionAngle` and
! `dilatancyAngle`, or `eta`, `etaBar` and `xi` with `none`. An index out
! of range gives an empty string.
!
! Examples
!
! - [test 1](|classes|AdditiveDruckerPragerModel/examples/GetPlasticPropName_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetPlasticPropName(obj, indx) RESULT(ans)
    CLASS(AdditiveDruckerPragerModel_), INTENT(IN) :: obj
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
! date: 2026-11-02
! summary: Number of internal variables, 1
!
! Examples
!
! - [test 1](|classes|AdditiveDruckerPragerModel/examples/GetTotalInternal_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_GetTotalInternal(obj) RESULT(ans)
    CLASS(AdditiveDruckerPragerModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B) :: ans
    !! number of internal variables
  END FUNCTION obj_GetTotalInternal
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetInternalName@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-02
! summary: Name of an internal variable
!
! `equivalentPlasticStrain` (1), an empty string otherwise.
!
! Examples
!
! - [test 1](|classes|AdditiveDruckerPragerModel/examples/GetInternalName_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetInternalName(obj, indx) RESULT(ans)
    CLASS(AdditiveDruckerPragerModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the internal variable
    CHARACTER(:), ALLOCATABLE :: ans
    !! name of the internal variable
  END FUNCTION obj_GetInternalName
END INTERFACE

!----------------------------------------------------------------------------
!                                             ValidatePlasticProps@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-24
! summary: Admissible cone parameters and no softening
!
! `xi` positive; the cohesion, `eta` and `etaBar` not negative; the
! hardening modulus not negative. `props` is the plastic block, indexed
! from 1.
!
! Examples
!
! - [test 1](|classes|AdditiveDruckerPragerModel/examples/ValidatePlasticProps_test_1.F90)

INTERFACE
  MODULE PURE SUBROUTINE obj_ValidatePlasticProps(obj, props, isok, msg)
    CLASS(AdditiveDruckerPragerModel_), INTENT(IN) :: obj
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
!                                               IsTangentSymmetric@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-02
! summary: True for associative flow
!
! The consistent tangent is symmetric if `eta = etaBar`.
!
! Examples
!
! - [test 1](|classes|AdditiveDruckerPragerModel/examples/IsTangentSymmetric_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_IsTangentSymmetric(obj, props) RESULT(ans)
    CLASS(AdditiveDruckerPragerModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: props(:)
    !! parameters of the point, size GetTotalProps
    LOGICAL(LGT) :: ans
    !! true if the tangent is symmetric
  END FUNCTION obj_IsTangentSymmetric
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetYieldFunction@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-02
! summary: Value of the yield function
!
! `Phi = sqrt(J2(s)) + eta p - xi (c_0 + H epsBar)`.
!
! Examples
!
! - [test 1](|classes|AdditiveDruckerPragerModel/examples/GetYieldFunction_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_GetYieldFunction(obj, props, stress, internal) &
    RESULT(ans)
    CLASS(AdditiveDruckerPragerModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: props(:)
    !! parameters of the point, size GetTotalProps
    REAL(DFP), INTENT(IN) :: stress(6)
    !! stress
    REAL(DFP), INTENT(IN) :: internal(:)
    !! internal variables, size 1
    REAL(DFP) :: ans
    !! value of the yield function
  END FUNCTION obj_GetYieldFunction
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetConeParam@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-27
! summary: Cone parameters of the plastic parameters
!
! `eta`, `etaBar` and `xi`: given directly with `none`, otherwise from the
! friction and dilatancy angles and the match. Private to the module; the
! get and update methods share it.

INTERFACE
  MODULE PURE SUBROUTINE GetConeParam(matchType, props, eta, etaBar, xi)
    INTEGER(I4B), INTENT(IN) :: matchType
    !! `DP_MATCH_` code of the model
    REAL(DFP), INTENT(IN) :: props(:)
    !! plastic parameters of the point, indexed from 1
    REAL(DFP), INTENT(OUT) :: eta
    !! slope of the yield function
    REAL(DFP), INTENT(OUT) :: etaBar
    !! slope of the plastic potential
    REAL(DFP), INTENT(OUT) :: xi
    !! cohesion factor
  END SUBROUTINE GetConeParam
END INTERFACE

!----------------------------------------------------------------------------
!                                                        Update@UpdateMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-02
! summary: Return to the cone or the apex, and the consistent tangent
!
! See the module description. `info` is elastic, plastic (cone), apex, or
! failure if the apex return is not defined (zero `eta` or `etaBar`).
!
! Examples
!
! - [test 1](|classes|AdditiveDruckerPragerModel/examples/Update_test_1.F90)
! - [test 2](|classes|AdditiveDruckerPragerModel/examples/Update_test_2.F90)

INTERFACE
  MODULE PURE SUBROUTINE obj_Update(obj, props, strain0, strain, stress0, &
                                    plasticStrain0, internal0, stress, &
                                    plasticStrain, internal, D, info, ctx)
    CLASS(AdditiveDruckerPragerModel_), INTENT(IN) :: obj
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
    !! committed plastic strain, size 6
    REAL(DFP), INTENT(IN) :: internal0(:)
    !! committed internal variables, size 1
    REAL(DFP), INTENT(OUT) :: stress(6)
    !! updated stress
    REAL(DFP), INTENT(INOUT) :: plasticStrain(:)
    !! updated plastic strain, size 6
    REAL(DFP), INTENT(INOUT) :: internal(:)
    !! updated internal variables, size 1
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: D(6, 6)
    !! consistent tangent
    INTEGER(I4B), INTENT(OUT) :: info
    !! elastic, plastic, apex or failure
    TYPE(MaterialPointContext_), OPTIONAL, INTENT(IN) :: ctx
    !! context of the point, not used
  END SUBROUTINE obj_Update
END INTERFACE

END MODULE AdditiveDruckerPragerModel_Class

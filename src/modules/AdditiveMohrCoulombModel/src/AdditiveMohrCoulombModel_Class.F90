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
! summary: Mohr-Coulomb plasticity with linear cohesion hardening
!
! [[AdditiveMohrCoulombModel_]] is the small strain Mohr-Coulomb model,
! associative or non-associative, with linear isotropic hardening of the
! cohesion. The strain is the sum of an elastic and a plastic part. The
! return mapping works in principal stresses. It goes to the main plane,
! to the right or left edge (two planes), or to the apex. See de Souza
! Neto, Peric and Owen, Computational Methods for Plasticity (2008),
! Section 8.2. Tension is positive, and `sigma_1 >= sigma_2 >= sigma_3`.
!
! $$ \Phi = (\sigma_1 - \sigma_3) + (\sigma_1 + \sigma_3) \sin\phi
!    - 2 c(\bar{\varepsilon}^p) \cos\phi $$
!
! $$ \Psi = (\sigma_1 - \sigma_3) + (\sigma_1 + \sigma_3) \sin\psi $$
!
! `c = c_0 + H epsBar`, with `d epsBar = 2 cos(phi) d gamma` (sum over the
! active planes). At the apex `d epsBar = cos(phi) / sin(psi) d eps_v^p`.
! The apex return needs `psi > 0` and `phi > 0`.
!
! Consistent tangent: the principal stresses are isotropic functions of
! the trial stress, and `D = dsigma / dsigma_tr : Ce` with
!
! $$ d\sigma = \sum_{ij} \frac{\partial g_i}{\partial \sigma_j^{tr}}
!    E_i (E_j : d\sigma^{tr}) + \sum_{i<j} 2 \frac{g_i - g_j}
!    {s_i^{tr} - s_j^{tr}} M_{ij} (M_{ij} : d\sigma^{tr}) $$
!
! where `E_i = n_i x n_i` and `M_ij = sym(n_i x n_j)`. Repeated trial
! eigenvalues use the limit of the ratio.
!
! `props` starts with the block of the elastic model (`elasticity`,
! isotropic by default). The plastic parameters follow, with the angles in
! degree:
!
! - 1: `cohesion`, 2: `cohesionHardeningModulus`;
! - 3: `frictionAngle`, 4: `dilatancyAngle`.
!
! The return needs isotropic elasticity with constant moduli. The model
! has one internal variable, the equivalent plastic strain. The plastic
! strain is a separate argument of `Update`.
!
! In toml, the table of the model names a property of the material for
! each input:
!
! ```toml
! name = "mohrCoulomb"
! youngsModulusName = "youngsModulus"
! poissonRatioName = "poissonRatio"
! cohesionName = "cohesion"
! frictionAngleName = "frictionAngle"  # degree
! dilatancyAngleName = "dilatancyAngle"  # degree, default frictionAngle
! cohesionHardeningModulusName = "cohesionHardeningModulus"  # default 0
! ```
!
! Changes:
!   - 2026-11-27: moved to classes from the elastoplasticity kernel.

MODULE AdditiveMohrCoulombModel_Class
USE AbstractAdditiveElastoPlasticModel_Class, ONLY: &
  AbstractAdditiveElastoPlasticModel_
USE AbstractInfinitesimalStrainModel_Class, ONLY: MaterialPointContext_
USE BaseType, ONLY: math => TypeMathOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT

IMPLICIT NONE
PRIVATE

PUBLIC :: AdditiveMohrCoulombModel_

INTEGER(I4B), PARAMETER :: MC_TOTAL_INTERNAL = 1
!! number of internal variables
INTEGER(I4B), PARAMETER :: MC_TOTAL_PROPS = 4
!! number of plastic parameters (after the elastic block)
INTEGER(I4B), PARAMETER :: MC_C = 1
!! index of the cohesion in the plastic parameters
INTEGER(I4B), PARAMETER :: MC_H = 2
!! index of the cohesion hardening modulus in the plastic parameters
INTEGER(I4B), PARAMETER :: MC_PHI = 3
!! index of the friction angle (degree) in the plastic parameters
INTEGER(I4B), PARAMETER :: MC_PSI = 4
!! index of the dilatancy angle (degree) in the plastic parameters
REAL(DFP), PARAMETER :: deg2rad = math%pi / 180.0_DFP
!! radians per degree

!----------------------------------------------------------------------------
!                                                   AdditiveMohrCoulombModel_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-08
! summary: Mohr-Coulomb plasticity with linear cohesion hardening

TYPE, EXTENDS(AbstractAdditiveElastoPlasticModel_) :: &
  AdditiveMohrCoulombModel_
CONTAINS
  ! @SetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: SetParam => obj_SetParam
  !! Set the default plastic parameters

  ! @GetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: IsPlasticInputRequired => &
    obj_IsPlasticInputRequired
  !! Cohesion and friction angle
  PROCEDURE, PUBLIC, PASS(obj) :: PlasticPropsFromInput => &
    obj_PlasticPropsFromInput
  !! Plastic parameters from the inputs, associative flow by default
  PROCEDURE, PUBLIC, PASS(obj) :: ValidatePlasticProps => &
    obj_ValidatePlasticProps
  !! Admissible angles and cohesion
  PROCEDURE, PUBLIC, PASS(obj) :: IsTangentSymmetric => &
    obj_IsTangentSymmetric
  !! True for associative flow
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalPlasticProps => &
    obj_GetTotalPlasticProps
  !! Number of plastic parameters, 4
  PROCEDURE, PUBLIC, PASS(obj) :: GetPlasticPropName => obj_GetPlasticPropName
  !! Name of a plastic parameter
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalInternal => obj_GetTotalInternal
  !! Number of internal variables, 1
  PROCEDURE, PUBLIC, PASS(obj) :: GetInternalName => obj_GetInternalName
  !! Name of an internal variable
  PROCEDURE, PUBLIC, PASS(obj) :: GetYieldFunction => obj_GetYieldFunction
  !! Value of the yield function

  ! @UpdateMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Update => obj_Update
  !! Return in principal stresses and the consistent tangent
END TYPE AdditiveMohrCoulombModel_

!----------------------------------------------------------------------------
!                                                         SetParam@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-08
! summary: Set the default plastic parameters
!
! Writes the default plastic parameters after the elastic block; set the
! elastic model first. The angles are in degree, and the dilatancy angle
! is the friction angle if it is not given (associative flow). A Debug
! build checks the parameters with [[obj_ValidatePlasticProps]].
!
! Examples
!
! - [test 1](|classes|AdditiveMohrCoulombModel/examples/SetParam_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetParam(obj, cohesion, frictionAngle, &
                                 dilatancyAngle, hardening)
    CLASS(AdditiveMohrCoulombModel_), INTENT(INOUT) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: cohesion
    !! initial cohesion
    REAL(DFP), INTENT(IN) :: frictionAngle
    !! friction angle in degree
    REAL(DFP), OPTIONAL, INTENT(IN) :: dilatancyAngle
    !! dilatancy angle in degree, default `frictionAngle`
    REAL(DFP), OPTIONAL, INTENT(IN) :: hardening
    !! cohesion hardening modulus, default 0
  END SUBROUTINE obj_SetParam
END INTERFACE

!----------------------------------------------------------------------------
!                                           IsPlasticInputRequired@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-24
! summary: Cohesion and friction angle
!
! The material must give the cohesion and the friction angle; the others
! have defaults.
!
! Examples
!
! - [test 1](|classes|AdditiveMohrCoulombModel/examples/IsPlasticInputRequired_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_IsPlasticInputRequired(obj, indx) RESULT(ans)
    CLASS(AdditiveMohrCoulombModel_), INTENT(IN) :: obj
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
! angle is the friction angle if it is not given.
!
! Examples
!
! - [test 1](|classes|AdditiveMohrCoulombModel/examples/PlasticPropsFromInput_test_1.F90)

INTERFACE
  MODULE PURE SUBROUTINE obj_PlasticPropsFromInput(obj, vals, isGiven, &
                                                   props, isok, msg)
    CLASS(AdditiveMohrCoulombModel_), INTENT(IN) :: obj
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
! summary: Admissible angles and cohesion
!
! `0 <= dilatancyAngle <= frictionAngle < 90` and `cohesion >= 0`.
! `props` is the plastic block, indexed from 1.
!
! Examples
!
! - [test 1](|classes|AdditiveMohrCoulombModel/examples/ValidatePlasticProps_test_1.F90)

INTERFACE
  MODULE PURE SUBROUTINE obj_ValidatePlasticProps(obj, props, isok, msg)
    CLASS(AdditiveMohrCoulombModel_), INTENT(IN) :: obj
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
! date: 2026-11-08
! summary: True for associative flow
!
! The consistent tangent is symmetric if the dilatancy angle equals the
! friction angle.
!
! Examples
!
! - [test 1](|classes|AdditiveMohrCoulombModel/examples/IsTangentSymmetric_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_IsTangentSymmetric(obj, props) RESULT(ans)
    CLASS(AdditiveMohrCoulombModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: props(:)
    !! parameters of the point, size GetTotalProps
    LOGICAL(LGT) :: ans
    !! true if the tangent is symmetric
  END FUNCTION obj_IsTangentSymmetric
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetTotalPlasticProps@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-08
! summary: Number of plastic parameters, 4
!
! Examples
!
! - [test 1](|classes|AdditiveMohrCoulombModel/examples/GetTotalPlasticProps_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_GetTotalPlasticProps(obj) RESULT(ans)
    CLASS(AdditiveMohrCoulombModel_), INTENT(IN) :: obj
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
! summary: Name of a plastic parameter
!
! `cohesion`, `cohesionHardeningModulus`, `frictionAngle` and
! `dilatancyAngle`; an index out of range gives an empty string.
!
! Examples
!
! - [test 1](|classes|AdditiveMohrCoulombModel/examples/GetPlasticPropName_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetPlasticPropName(obj, indx) RESULT(ans)
    CLASS(AdditiveMohrCoulombModel_), INTENT(IN) :: obj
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
! summary: Number of internal variables, 1
!
! Examples
!
! - [test 1](|classes|AdditiveMohrCoulombModel/examples/GetTotalInternal_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_GetTotalInternal(obj) RESULT(ans)
    CLASS(AdditiveMohrCoulombModel_), INTENT(IN) :: obj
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
! `equivalentPlasticStrain` (1), an empty string otherwise.
!
! Examples
!
! - [test 1](|classes|AdditiveMohrCoulombModel/examples/GetInternalName_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetInternalName(obj, indx) RESULT(ans)
    CLASS(AdditiveMohrCoulombModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the internal variable
    CHARACTER(:), ALLOCATABLE :: ans
    !! name of the internal variable
  END FUNCTION obj_GetInternalName
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetYieldFunction@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-08
! summary: Value of the yield function
!
! `Phi = (s_1 - s_3) + (s_1 + s_3) sin(phi) - 2 c cos(phi)` with the
! principal stresses `s_1 >= s_2 >= s_3`.
!
! Examples
!
! - [test 1](|classes|AdditiveMohrCoulombModel/examples/GetYieldFunction_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_GetYieldFunction(obj, props, stress, internal) &
    RESULT(ans)
    CLASS(AdditiveMohrCoulombModel_), INTENT(IN) :: obj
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
!                                                        Update@UpdateMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-08
! summary: Return in principal stresses and the consistent tangent
!
! See the module description. `info` is elastic, plastic (main plane or
! edge), apex, or failure if the apex return is not defined (zero
! friction or dilatancy angle).
!
! Examples
!
! - [test 1](|classes|AdditiveMohrCoulombModel/examples/Update_test_1.F90)
! - [test 2](|classes|AdditiveMohrCoulombModel/examples/Update_test_2.F90)

INTERFACE
  MODULE PURE SUBROUTINE obj_Update(obj, props, strain0, strain, stress0, &
                                    plasticStrain0, internal0, stress, &
                                    plasticStrain, internal, D, info, ctx)
    CLASS(AdditiveMohrCoulombModel_), INTENT(IN) :: obj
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

END MODULE AdditiveMohrCoulombModel_Class

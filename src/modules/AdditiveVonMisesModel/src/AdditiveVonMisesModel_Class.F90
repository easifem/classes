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
! summary: von Mises (J2) plasticity with linear mixed hardening
!
! [[AdditiveVonMisesModel_]] is small strain von Mises plasticity with
! linear isotropic hardening and linear (Prager) kinematic hardening. The
! strain is the sum of an elastic and a plastic part. The return mapping
! is the radial return, and the tangent is the consistent (algorithmic)
! tangent. See Simo and Hughes, Computational Inelasticity (1998), Box 3.1
! and 3.2.
!
! $$ f = \| \xi \| - \sqrt{2/3} (\sigma_y + H_{iso} \bar{\alpha}),
! \quad \xi = \mathrm{dev}(\sigma) - \beta $$
!
! Return mapping, from the trial stress
! `sigma_tr = sigma_n + Ce (eps - eps_n)`:
!
! - `xi_tr = dev(sigma_tr) - beta_n`, `f_tr = ||xi_tr|| - sqrt(2/3) R_n`
! - `dgamma = f_tr / (2G + 2/3 (H_iso + H_kin))`, `N = xi_tr / ||xi_tr||`
! - `sigma = sigma_tr - 2G dgamma N`
! - `alpha = alpha_n + sqrt(2/3) dgamma`
! - `eps_p = eps_p_n + dgamma N` (engineering shear: `2 dgamma N`)
! - `beta = beta_n + 2/3 H_kin dgamma N`
!
! Consistent tangent:
!
! $$ D = K I \otimes I + 2 G \theta P_{dev}
!   - 2 G \bar{\theta} N \otimes N $$
!
! with `theta = 1 - 2G dgamma / ||xi_tr||` and
! `thetaBar = 1 / (1 + (H_iso + H_kin) / (3G)) - (1 - theta)`.
!
! The parameters `props` start with the block of the elastic model. The
! toml key `elasticity` selects the elastic model. The default is
! isotropic. Its block is [`bulkModulus`, `shearModulus`], from the first
! two given elastic constants. The plastic parameters follow the block
! (`GetElasticPropsSize` gives the offset):
!
! - 1: `yieldStress`
! - 2: `hardeningModulus` (isotropic)
! - 3: `kinematicHardeningModulus`
!
! The radial return needs isotropic elasticity with constant moduli
! (`IsElasticModelSupported` of [[AbstractAdditiveElastoPlasticModel_]]).
!
! The model has 7 internal variables. The plastic strain is a separate
! argument of `Update`.
!
! - 1: equivalent plastic strain alpha
! - 2:7: back stress beta (stress like Voigt)
!
! In toml, the table of the model names a property of the material for
! each input:
!
! ```toml
! name = "vonMises"   # or "J2"
! youngsModulusName = "youngsModulus"
! poissonRatioName = "poissonRatio"
! yieldStressName = "yieldStress"
! hardeningModulusName = "hardeningModulus"  # isotropic, default 0
! kinematicHardeningModulusName = "kinematicHardeningModulus"  # default 0
! ```
!
! Changes:
!   - 2026-11-26: moved to classes from the elastoplasticity kernel.

MODULE AdditiveVonMisesModel_Class
USE AbstractAdditiveElastoPlasticModel_Class, ONLY: &
  AbstractAdditiveElastoPlasticModel_
USE AbstractInfinitesimalStrainModel_Class, ONLY: MaterialPointContext_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT

IMPLICIT NONE
PRIVATE

PUBLIC :: AdditiveVonMisesModel_

INTEGER(I4B), PARAMETER :: VONMISES_TOTAL_INTERNAL = 7
!! number of internal variables
INTEGER(I4B), PARAMETER :: VONMISES_TOTAL_PROPS = 3
!! number of plastic parameters (after the elastic block)
INTEGER(I4B), PARAMETER :: VM_SY = 1
!! index of the yield stress in the plastic parameters
INTEGER(I4B), PARAMETER :: VM_HISO = 2
!! index of the isotropic hardening modulus in the plastic parameters
INTEGER(I4B), PARAMETER :: VM_HKIN = 3
!! index of the kinematic hardening modulus in the plastic parameters
REAL(DFP), PARAMETER :: sqrt23 = 0.816496580927726032732428024901964_DFP
!! sqrt(2/3)

!----------------------------------------------------------------------------
!                                                      AdditiveVonMisesModel_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-02
! summary: von Mises (J2) plasticity with linear mixed hardening

TYPE, EXTENDS(AbstractAdditiveElastoPlasticModel_) :: AdditiveVonMisesModel_
CONTAINS
  ! @SetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: SetParam => obj_SetParam
  !! Set the default plastic parameters

  ! @GetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: IsPlasticInputRequired => &
    obj_IsPlasticInputRequired
  !! True for the yield stress, which the material must give
  PROCEDURE, PUBLIC, PASS(obj) :: ValidatePlasticProps => &
    obj_ValidatePlasticProps
  !! Positive yield stress and no softening
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalPlasticProps => &
    obj_GetTotalPlasticProps
  !! Number of plastic parameters, 3
  PROCEDURE, PUBLIC, PASS(obj) :: GetPlasticPropName => obj_GetPlasticPropName
  !! Name of a plastic parameter
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalInternal => obj_GetTotalInternal
  !! Number of internal variables, 7
  PROCEDURE, PUBLIC, PASS(obj) :: GetInternalName => obj_GetInternalName
  !! Name of an internal variable
  PROCEDURE, PUBLIC, PASS(obj) :: IsStressLikeInternal => &
    obj_IsStressLikeInternal
  !! True for the components of the back stress
  PROCEDURE, PUBLIC, PASS(obj) :: GetYieldFunction => obj_GetYieldFunction
  !! Value of the yield function

  ! @UpdateMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Update => obj_Update
  !! Radial return and consistent tangent
END TYPE AdditiveVonMisesModel_

!----------------------------------------------------------------------------
!                                                         SetParam@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-02
! summary: Set the default plastic parameters (after the elastic block)
!
! Set the elastic model first, because the plastic parameters follow its
! block. The hardening moduli are zero if they are not given. A Debug
! build checks the parameters with [[obj_ValidatePlasticProps]].
!
! Examples
!
! - [test 1](|classes|AdditiveVonMisesModel/examples/SetParam_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetParam(obj, yieldStress, isoHardening, &
                                 kinHardening)
    CLASS(AdditiveVonMisesModel_), INTENT(INOUT) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: yieldStress
    !! initial yield stress
    REAL(DFP), OPTIONAL, INTENT(IN) :: isoHardening
    !! isotropic hardening modulus, default 0
    REAL(DFP), OPTIONAL, INTENT(IN) :: kinHardening
    !! kinematic hardening modulus, default 0
  END SUBROUTINE obj_SetParam
END INTERFACE

!----------------------------------------------------------------------------
!                                           IsPlasticInputRequired@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-24
! summary: True for the plastic inputs that the material must give
!
! The material must give the yield stress; the hardening moduli default
! to zero.
!
! Examples
!
! - [test 1](|classes|AdditiveVonMisesModel/examples/IsPlasticInputRequired_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_IsPlasticInputRequired(obj, indx) RESULT(ans)
    CLASS(AdditiveVonMisesModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the plastic input, 1 to 3
    LOGICAL(LGT) :: ans
    !! true for the yield stress
  END FUNCTION obj_IsPlasticInputRequired
END INTERFACE

!----------------------------------------------------------------------------
!                                             ValidatePlasticProps@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-24
! summary: Check the plastic parameters of a point
!
! The yield stress should be positive, and the sum of the hardening
! moduli should not be negative (no softening). The elastic model checks
! its plastic block. `props` is the plastic block, indexed from 1.
!
! Examples
!
! - [test 1](|classes|AdditiveVonMisesModel/examples/ValidatePlasticProps_test_1.F90)

INTERFACE
  MODULE PURE SUBROUTINE obj_ValidatePlasticProps(obj, props, isok, msg)
    CLASS(AdditiveVonMisesModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: props(:)
    !! plastic parameters of the point
    LOGICAL(LGT), INTENT(OUT) :: isok
    !! true if the parameters are valid
    CHARACTER(:), ALLOCATABLE, OPTIONAL, INTENT(OUT) :: msg
    !! reason if not valid, empty otherwise
  END SUBROUTINE obj_ValidatePlasticProps
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetTotalPlasticProps@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-02
! summary: Number of plastic parameters, 3
!
! Examples
!
! - [test 1](|classes|AdditiveVonMisesModel/examples/GetTotalPlasticProps_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_GetTotalPlasticProps(obj) RESULT(ans)
    CLASS(AdditiveVonMisesModel_), INTENT(IN) :: obj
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
! The names are `yieldStress`, `hardeningModulus` and
! `kinematicHardeningModulus`. Other indices give an empty name.
!
! Examples
!
! - [test 1](|classes|AdditiveVonMisesModel/examples/GetPlasticPropName_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetPlasticPropName(obj, indx) RESULT(ans)
    CLASS(AdditiveVonMisesModel_), INTENT(IN) :: obj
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
! summary: Number of internal variables, 7
!
! Examples
!
! - [test 1](|classes|AdditiveVonMisesModel/examples/GetTotalInternal_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_GetTotalInternal(obj) RESULT(ans)
    CLASS(AdditiveVonMisesModel_), INTENT(IN) :: obj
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
! The names are `equivalentPlasticStrain` and `backStress11` to
! `backStress13` (Voigt order 11, 22, 33, 12, 23, 13). Other indices give
! an empty name.
!
! Examples
!
! - [test 1](|classes|AdditiveVonMisesModel/examples/GetInternalName_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetInternalName(obj, indx) RESULT(ans)
    CLASS(AdditiveVonMisesModel_), INTENT(IN) :: obj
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
! summary: True for the six components of the back stress (indx 2 to 7)
!
! Examples
!
! - [test 1](|classes|AdditiveVonMisesModel/examples/IsStressLikeInternal_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_IsStressLikeInternal(obj, indx) RESULT(ans)
    CLASS(AdditiveVonMisesModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the internal variable
    LOGICAL(LGT) :: ans
    !! true if the internal variable has the unit of stress
  END FUNCTION obj_IsStressLikeInternal
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetYieldFunction@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-02
! summary: Value of the yield function
!
! `f = ||dev(stress) - beta|| - sqrt(2/3) (sigma_y + H_iso alpha)`.
!
! Examples
!
! - [test 1](|classes|AdditiveVonMisesModel/examples/GetYieldFunction_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_GetYieldFunction(obj, props, stress, internal) &
    RESULT(ans)
    CLASS(AdditiveVonMisesModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: props(:)
    !! parameters of the point, [elastic block | plastic parameters]
    REAL(DFP), INTENT(IN) :: stress(6)
    !! stress
    REAL(DFP), INTENT(IN) :: internal(:)
    !! internal variables, size 7
    REAL(DFP) :: ans
    !! value of the yield function
  END FUNCTION obj_GetYieldFunction
END INTERFACE

!----------------------------------------------------------------------------
!                                                        Update@UpdateMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-02
! summary: Radial return and consistent tangent
!
! The elastic model gives the bulk and shear modulus and the elastic
! tangent; the trial stress is `stress0 + Ce (strain - strain0)`. If the
! trial state is elastic, `D` is the elastic tangent and `info` is
! elastic. Otherwise the radial return updates the stress, the plastic
! strain, the equivalent plastic strain and the back stress. Then `D` is
! the consistent tangent and `info` is plastic.
!
! Examples
!
! - [test 1](|classes|AdditiveVonMisesModel/examples/Update_test_1.F90)
! - [test 2](|classes|AdditiveVonMisesModel/examples/Update_test_2.F90)
! - [test 3](|classes|AdditiveVonMisesModel/examples/Update_test_3.F90)
! - [test 4](|classes|AdditiveVonMisesModel/examples/Update_test_4.F90)

INTERFACE
  MODULE PURE SUBROUTINE obj_Update(obj, props, strain0, strain, stress0, &
                                    plasticStrain0, internal0, stress, &
                                    plasticStrain, internal, D, info, ctx)
    CLASS(AdditiveVonMisesModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: props(:)
    !! parameters of the point, [elastic block | plastic parameters]
    REAL(DFP), INTENT(IN) :: strain0(6)
    !! strain at the start of the step
    REAL(DFP), INTENT(IN) :: strain(6)
    !! strain at the end of the step
    REAL(DFP), INTENT(IN) :: stress0(6)
    !! stress at the start of the step
    REAL(DFP), INTENT(IN) :: plasticStrain0(:)
    !! plastic strain at the start of the step, size 6
    REAL(DFP), INTENT(IN) :: internal0(:)
    !! internal variables at the start of the step, size 7
    REAL(DFP), INTENT(OUT) :: stress(6)
    !! stress at the end of the step
    REAL(DFP), INTENT(INOUT) :: plasticStrain(:)
    !! plastic strain at the end of the step, size 6
    REAL(DFP), INTENT(INOUT) :: internal(:)
    !! internal variables at the end of the step, size 7
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: D(6, 6)
    !! consistent tangent
    INTEGER(I4B), INTENT(OUT) :: info
    !! elastic or plastic (TypeInfinitesimalStrainModelOpt)
    TYPE(MaterialPointContext_), OPTIONAL, INTENT(IN) :: ctx
    !! context of the point, not used
  END SUBROUTINE obj_Update
END INTERFACE

END MODULE AdditiveVonMisesModel_Class

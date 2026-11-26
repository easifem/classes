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
! summary: Linear elastic model of infinitesimal strain
!
! [[LinearElasticModel_]] is the linear elastic model of the
! infinitesimal strain contract. Its stress is
!
! $$ \sigma = \sigma_0 + C (\varepsilon - \varepsilon_0) $$
!
! with the constant elastic tangent `C`. It serves as an elastic model of
! a material and as the elastic part of an elastoplastic model
! ([[AbstractAdditiveElastoPlasticModel_]]).
!
! Elasticity is isotropic. `props` is `[bulkModulus, shearModulus]`. The
! inputs are `youngsModulus`, `poissonRatio`, `bulkModulus`,
! `shearModulus` and `lambda`, and the first two that the material gives
! define `props`.
!
! Changes:
!   - 2026-11-25: reworked from the linear elastic model of Vikas Sharma
!     (2021-08-27). It is now a model of the infinitesimal strain
!     contract, and its parameters are `props`. It stores no `E`, `nu`,
!     `C` or `invC`. It has no constructor, `GetParam`, `SetParam`, HDF5
!     methods or toml keys of values, and it does not export the routines
!     of [[LinearElasticModelUtility]].

MODULE LinearElasticModel_Class
USE AbstractInfinitesimalStrainElasticModel_Class, ONLY: &
  AbstractInfinitesimalStrainElasticModel_
USE AbstractInfinitesimalStrainModel_Class, ONLY: MaterialPointContext_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT

IMPLICIT NONE
PRIVATE

PUBLIC :: LinearElasticModel_
PUBLIC :: LinearElasticModelPointer_
PUBLIC :: BulkShearFromInput
PUBLIC :: IsotropicElasticTangent
PUBLIC :: IsotropicElasticCompliance

!----------------------------------------------------------------------------
!                                                         LinearElasticModel_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Linear elastic model of infinitesimal strain

TYPE, EXTENDS(AbstractInfinitesimalStrainElasticModel_) :: LinearElasticModel_

CONTAINS

  ! @SetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: SetElasticParam => obj_SetElasticParam
  !! Set the parameters from Young's modulus and Poisson's ratio
  PROCEDURE, PUBLIC, PASS(obj) :: SetBulkShearModulus => &
    obj_SetBulkShearModulus
  !! Set the parameters from the bulk and shear modulus

  ! @GetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalProps => obj_GetTotalProps
  !! Number of parameters, two
  PROCEDURE, PUBLIC, PASS(obj) :: GetPropName => obj_GetPropName
  !! Name of a parameter
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalInputs => obj_GetTotalInputs
  !! Number of inputs, five
  PROCEDURE, PUBLIC, PASS(obj) :: GetInputName => obj_GetInputName
  !! Name of an input
  PROCEDURE, PUBLIC, PASS(obj) :: IsInputUsed => obj_IsInputUsed
  !! True for the first two given inputs
  PROCEDURE, PUBLIC, PASS(obj) :: PropsFromInput => obj_PropsFromInput
  !! Bulk and shear modulus from the first two given inputs
  PROCEDURE, PUBLIC, PASS(obj) :: GetReferenceElasticParam => &
    obj_GetReferenceElasticParam
  !! Bulk and shear modulus of the parameters
  PROCEDURE, PUBLIC, PASS(obj) :: GetElasticTangent => &
    obj_GetElasticTangent
  !! Isotropic elastic tangent of the parameters
  PROCEDURE, PUBLIC, PASS(obj) :: GetElasticCompliance => &
    obj_GetElasticCompliance
  !! Isotropic elastic compliance of the parameters
  PROCEDURE, PUBLIC, PASS(obj) :: Update => obj_Update
  !! Stress update and tangent
  PROCEDURE, PUBLIC, PASS(obj) :: GetElasticParam => obj_GetElasticParam
  !! Elastic parameters of the default parameters
  PROCEDURE, PUBLIC, PASS(obj) :: GetC => obj_GetC
  !! Elastic tangent of the default parameters
  PROCEDURE, PUBLIC, PASS(obj) :: GetInvC => obj_GetInvC
  !! Elastic compliance of the default parameters
  PROCEDURE, PUBLIC, PASS(obj) :: GetElasticityType => &
    obj_GetElasticityType
  !! Elasticity type, isotropic
END TYPE LinearElasticModel_

!----------------------------------------------------------------------------
!                                                  LinearElasticModelPointer_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Pointer to a linear elastic model

TYPE :: LinearElasticModelPointer_
  CLASS(LinearElasticModel_), POINTER :: ptr => NULL()
  !! pointer to the model
END TYPE LinearElasticModelPointer_

!----------------------------------------------------------------------------
!                                                  SetElasticParam@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Set the parameters from Young's modulus and Poisson's ratio
!
! Converts the two constants to the bulk and shear modulus and calls
! [[obj_SetBulkShearModulus]]:
!
! $$ K = \frac{E}{3 (1 - 2 \nu)}, \quad G = \frac{E}{2 (1 + \nu)} $$
!
! Changes:
!   - 2026-11-25: moved from `AbstractSmallStrainModel_`.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/SetElasticParam_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetElasticParam(obj, youngsModulus, poissonRatio)
    CLASS(LinearElasticModel_), INTENT(INOUT) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: youngsModulus
    !! Young's modulus, positive
    REAL(DFP), INTENT(IN) :: poissonRatio
    !! Poisson's ratio, in (-1, 0.5)
  END SUBROUTINE obj_SetElasticParam
END INTERFACE

!----------------------------------------------------------------------------
!                                              SetBulkShearModulus@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Set the parameters from the bulk and shear modulus
!
! Writes `[bulkModulus, shearModulus]` to the default parameters and marks
! the model as initiated.
!
! Changes:
!   - 2026-11-25: moved from `AbstractSmallStrainModel_`.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/SetBulkShearModulus_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetBulkShearModulus(obj, bulkModulus, shearModulus)
    CLASS(LinearElasticModel_), INTENT(INOUT) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: bulkModulus
    !! bulk modulus
    REAL(DFP), INTENT(IN) :: shearModulus
    !! shear modulus
  END SUBROUTINE obj_SetBulkShearModulus
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GetTotalProps@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Number of parameters, two
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/GetTotalProps_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_GetTotalProps(obj) RESULT(ans)
    CLASS(LinearElasticModel_), INTENT(IN) :: obj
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
! Returns `bulkModulus` (1), `shearModulus` (2), and an empty string
! otherwise.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/GetPropName_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetPropName(obj, indx) RESULT(ans)
    CLASS(LinearElasticModel_), INTENT(IN) :: obj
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
! summary: Number of inputs, five
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/GetTotalInputs_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_GetTotalInputs(obj) RESULT(ans)
    CLASS(LinearElasticModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B) :: ans
    !! number of inputs
  END FUNCTION obj_GetTotalInputs
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetInputName@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Name of an input
!
! Returns `youngsModulus` (1), `poissonRatio` (2), `bulkModulus` (3),
! `shearModulus` (4) or `lambda` (5), and an empty string otherwise. It is
! the order of [[BulkShearFromInput]].
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/GetInputName_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetInputName(obj, indx) RESULT(ans)
    CLASS(LinearElasticModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the input
    CHARACTER(:), ALLOCATABLE :: ans
    !! name of the input
  END FUNCTION obj_GetInputName
END INTERFACE

!----------------------------------------------------------------------------
!                                                      IsInputUsed@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: True for the first two given inputs
!
! [[BulkShearFromInput]] reads the first two given elastic constants and
! no other. A third given constant has no effect.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/IsInputUsed_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_IsInputUsed(obj, indx, isGiven) RESULT(ans)
    CLASS(LinearElasticModel_), INTENT(IN) :: obj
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
! summary: Bulk and shear modulus from the first two given inputs
!
! Calls [[BulkShearFromInput]]. `isok` is false if the material gives
! fewer than two constants, or if a modulus is not positive.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/PropsFromInput_test_1.F90)

INTERFACE
  MODULE PURE SUBROUTINE obj_PropsFromInput(obj, vals, isGiven, props, &
                                            isok, msg)
    CLASS(LinearElasticModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: vals(:)
    !! values of the inputs at the point, size GetTotalInputs
    LOGICAL(LGT), INTENT(IN) :: isGiven(:)
    !! true for the inputs that the material gives
    REAL(DFP), INTENT(INOUT) :: props(:)
    !! parameters of the point, size at least GetTotalProps
    LOGICAL(LGT), INTENT(OUT) :: isok
    !! false if the inputs do not define the parameters
    CHARACTER(:), ALLOCATABLE, OPTIONAL, INTENT(OUT) :: msg
    !! reason if isok is false, otherwise empty
  END SUBROUTINE obj_PropsFromInput
END INTERFACE

!----------------------------------------------------------------------------
!                                         GetReferenceElasticParam@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Bulk and shear modulus of the parameters
!
! Returns `props(1)` and `props(2)`.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/GetReferenceElasticParam_test_1.F90)

INTERFACE
  MODULE PURE SUBROUTINE obj_GetReferenceElasticParam(obj, props, &
                                                      bulkModulus, &
                                                      shearModulus)
    CLASS(LinearElasticModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: props(:)
    !! parameters of the point, size GetTotalProps
    REAL(DFP), INTENT(OUT) :: bulkModulus
    !! bulk modulus
    REAL(DFP), INTENT(OUT) :: shearModulus
    !! shear modulus
  END SUBROUTINE obj_GetReferenceElasticParam
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetElasticTangent@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Isotropic elastic tangent of the parameters
!
! Returns [[IsotropicElasticTangent]] of `props(1)` and `props(2)`.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/GetElasticTangent_test_1.F90)

INTERFACE
  MODULE PURE SUBROUTINE obj_GetElasticTangent(obj, props, Ce)
    CLASS(LinearElasticModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: props(:)
    !! parameters of the point, size GetTotalProps
    REAL(DFP), INTENT(INOUT) :: Ce(6, 6)
    !! elastic tangent (3D Voigt, engineering shear strain)
  END SUBROUTINE obj_GetElasticTangent
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetElasticCompliance@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Isotropic elastic compliance of the parameters
!
! Returns [[IsotropicElasticCompliance]] of `props(1)` and `props(2)`.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/GetElasticCompliance_test_1.F90)

INTERFACE
  MODULE PURE SUBROUTINE obj_GetElasticCompliance(obj, props, invCe)
    CLASS(LinearElasticModel_), INTENT(IN) :: obj
    !! model
    REAL(DFP), INTENT(IN) :: props(:)
    !! parameters of the point, size GetTotalProps
    REAL(DFP), INTENT(INOUT) :: invCe(6, 6)
    !! elastic compliance (3D Voigt, engineering shear strain)
  END SUBROUTINE obj_GetElasticCompliance
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Update@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-25
! summary: Stress update and tangent
!
! `stress = stress0 + C (strain - strain0)` and `D = C`, with the tangent
! of [[obj_GetElasticTangent]]. The plastic strain and the internal
! variables are not changed. `info` is always elastic.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/Update_test_1.F90)

INTERFACE
  MODULE PURE SUBROUTINE obj_Update(obj, props, strain0, strain, stress0, &
                                    plasticStrain0, internal0, stress, &
                                    plasticStrain, internal, D, info, ctx)
    CLASS(LinearElasticModel_), INTENT(IN) :: obj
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
    !! committed plastic strain, size 0
    REAL(DFP), INTENT(IN) :: internal0(:)
    !! committed internal variables, not used
    REAL(DFP), INTENT(OUT) :: stress(6)
    !! updated stress
    REAL(DFP), INTENT(INOUT) :: plasticStrain(:)
    !! updated plastic strain, not changed
    REAL(DFP), INTENT(INOUT) :: internal(:)
    !! updated internal variables, not changed
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: D(6, 6)
    !! tangent, the elastic tangent
    INTEGER(I4B), INTENT(OUT) :: info
    !! elastic
    TYPE(MaterialPointContext_), OPTIONAL, INTENT(IN) :: ctx
    !! context of the point, not used
  END SUBROUTINE obj_Update
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetElasticParam@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Elastic parameters of the default parameters
!
! Implements the interface of [[AbstractSolidMechanicsModel_]], which has
! no `props`. The values come from the default parameters. `C` and `invC`
! are 3x3 matrices in plane strain and plane stress, otherwise 6x6. See
! [[obj_GetC]] and [[obj_GetInvC]].
!
! Changes:
!   - 2026-11-25: moved from `AbstractSmallStrainModel_`.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/GetElasticParam_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_GetElasticParam( &
    obj, poissonRatio, shearModulus, lambda, youngsModulus, stiffnessPower, &
    C, invC, nrowC, ncolC, nrowInvC, ncolInvC)
    CLASS(LinearElasticModel_), INTENT(IN) :: obj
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
    !! stiffness power, always zero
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
! date: 2026-11-23
! summary: Elastic tangent of the default parameters
!
! In plane strain it is the 3x3 part `[11, 22, 12]` of the 3D tangent. In
! plane stress it is the 3x3 tangent with zero normal stress out of the
! plane. Otherwise it is the 6x6 tangent.
!
! @note
! Do not set plane strain and plane stress together.
! @endnote
!
! Changes:
!   - 2026-11-25: moved from `AbstractSmallStrainModel_`.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/GetC_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_GetC(obj, C, nrow, ncol)
    CLASS(LinearElasticModel_), INTENT(IN) :: obj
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
! date: 2026-11-23
! summary: Elastic compliance of the default parameters
!
! Returns the inverse of the tangent of [[obj_GetC]], with the same sizes.
!
! Changes:
!   - 2026-11-25: moved from `AbstractSmallStrainModel_`.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/GetInvC_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_GetInvC(obj, invC, nrow, ncol)
    CLASS(LinearElasticModel_), INTENT(IN) :: obj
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
! date: 2026-11-23
! summary: Elasticity type, isotropic
!
! Returns `TypeElasticityOpt%isotropic`.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/GetElasticityType_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetElasticityType(obj) RESULT(ans)
    CLASS(LinearElasticModel_), INTENT(IN) :: obj
    !! model
    INTEGER(I4B) :: ans
    !! elasticity type
  END FUNCTION obj_GetElasticityType
END INTERFACE

!----------------------------------------------------------------------------
!                                           BulkShearFromInput@ElasticMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Bulk and shear modulus from two elastic constants
!
! Entry `i` of `vals` and `isGiven` belongs to the input
! `GetInputName(i)` of [[LinearElasticModel_]]: `youngsModulus` (1),
! `poissonRatio` (2), `bulkModulus` (3), `shearModulus` (4) and `lambda`
! (5). The first two given constants count, in this order. It does not
! read the others. The pair E and nu gives
!
! $$ K = \frac{E}{3 (1 - 2 \nu)}, \quad G = \frac{E}{2 (1 + \nu)} $$
!
! `isok` is false if `isGiven` marks fewer than two of the five
! constants, or if a modulus is not positive.
!
! Changes:
!   - 2026-11-24: accepts more than two given constants; the first two
!     count. The constants come as the arrays `vals` and `isGiven`.
!   - 2026-11-25: moved from `AbstractSmallStrainModel_Class`.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/BulkShearFromInput_test_1.F90)

INTERFACE
  MODULE PURE SUBROUTINE BulkShearFromInput(vals, isGiven, bulkModulus, &
                                            shearModulus, isok)
    REAL(DFP), INTENT(IN) :: vals(:)
    !! values of the constants, size at least 5
    LOGICAL(LGT), INTENT(IN) :: isGiven(:)
    !! true for the constants that the user gives, size at least 5
    REAL(DFP), INTENT(OUT) :: bulkModulus
    !! bulk modulus
    REAL(DFP), INTENT(OUT) :: shearModulus
    !! shear modulus
    LOGICAL(LGT), INTENT(OUT) :: isok
    !! true if the first two given constants give positive moduli
  END SUBROUTINE BulkShearFromInput
END INTERFACE

!----------------------------------------------------------------------------
!                                      IsotropicElasticTangent@ElasticMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Isotropic elastic tangent in 3D Voigt form
!
! Formula:
!
! $$ C = K \, I \otimes I + 2 G \, P_{dev} $$
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/IsotropicElasticTangent_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION IsotropicElasticTangent(bulkModulus, shearModulus) &
    RESULT(ans)
    REAL(DFP), INTENT(IN) :: bulkModulus
    !! bulk modulus
    REAL(DFP), INTENT(IN) :: shearModulus
    !! shear modulus
    REAL(DFP) :: ans(6, 6)
    !! elastic tangent (engineering shear strain)
  END FUNCTION IsotropicElasticTangent
END INTERFACE

!----------------------------------------------------------------------------
!                                   IsotropicElasticCompliance@ElasticMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-23
! summary: Isotropic elastic compliance in 3D Voigt form
!
! Returns the inverse of [[IsotropicElasticTangent]], with engineering
! shear strains.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/IsotropicElasticCompliance_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION IsotropicElasticCompliance(bulkModulus, &
                                                  shearModulus) RESULT(ans)
    REAL(DFP), INTENT(IN) :: bulkModulus
    !! bulk modulus
    REAL(DFP), INTENT(IN) :: shearModulus
    !! shear modulus
    REAL(DFP) :: ans(6, 6)
    !! elastic compliance
  END FUNCTION IsotropicElasticCompliance
END INTERFACE

END MODULE LinearElasticModel_Class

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
! date: 2026-12-13
! summary: Helper routines for the isotropic linear elastic model
!
! This module converts between elastic constants of an isotropic
! material, such as Young's modulus and Poisson's ratio.
! It also builds the elasticity matrix `C` for 1D, 2D and 3D problems.

MODULE LinearElasticModelUtility
USE GlobalData, ONLY: DFP, LGT, I4B
USE ExceptionHandler_Class, ONLY: err => e
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: math => TypeMathOpt
IMPLICIT NONE
PRIVATE

PUBLIC :: GetYoungsModulus
PUBLIC :: GetYoungsModulusFEVar
PUBLIC :: GetShearModulus
PUBLIC :: GetShearModulusFEVar
PUBLIC :: GetPoissonRatio
PUBLIC :: GetElasticParam
PUBLIC :: GetLameParam
PUBLIC :: GetLameParamFEVar_
PUBLIC :: Get_PlaneStrain_C_InvC
PUBLIC :: Get_PlaneStress_C_InvC
PUBLIC :: Get_3D_C_InvC
PUBLIC :: GetPlaneStrainC
PUBLIC :: GetPlaneStressC
PUBLIC :: GetC
PUBLIC :: Get3DC

!----------------------------------------------------------------------------
!                                                  Get_3D_C_InvC@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-12-01
! summary: Returns the 3D elasticity matrix `C` and its inverse `invC`
!
! Computes `C` and `invC` of an isotropic linear elastic material from
! Young's modulus and Poisson's ratio.
! The matrices use Voigt notation with six strain components.
! The routine first sets all entries of `C` and `invC` to zero.
! It then fills the upper left 6 x 6 block.
!
! Formula:
!   $$ C_{11} = C_{22} = C_{33} = \frac{E (1 - \nu)}{(1 + \nu)(1 - 2\nu)} $$
!   $$ C_{12} = C_{13} = C_{23} = \frac{E \nu}{(1 + \nu)(1 - 2\nu)} $$
!   $$ C_{44} = C_{55} = C_{66} = \frac{E}{2 (1 + \nu)} $$
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/Get_3D_C_InvC_test_1.F90)
!
! See also: [[Get3DC]]

INTERFACE
  MODULE SUBROUTINE Get_3D_C_InvC(C, invC, youngsModulus, nu)
    REAL(DFP), INTENT(INOUT) :: C(:, :)
    !! elasticity matrix, at least 6 x 6; all entries are overwritten
    REAL(DFP), INTENT(INOUT) :: invC(:, :)
    !! inverse of `C`, at least 6 x 6; all entries are overwritten
    REAL(DFP), INTENT(IN) :: youngsModulus
    !! Young's modulus
    REAL(DFP), INTENT(IN) :: nu
    !! Poisson's ratio
  END SUBROUTINE Get_3D_C_InvC
END INTERFACE

!----------------------------------------------------------------------------
!                                                     Get_PlaneStrain_C_InvC
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-12-01
! summary: Returns the plane strain matrix `C` and its inverse `invC`
!
! Computes `C` and `invC` for a plane strain state from Young's modulus
! and Poisson's ratio.
! The matrices use Voigt notation with three strain components.
! The routine first sets all entries of `C` and `invC` to zero.
! It then fills the upper left 3 x 3 block.
!
! Formula:
!   $$ C_{11} = C_{22} = \frac{E (1 - \nu)}{(1 + \nu)(1 - 2\nu)} $$
!   $$ C_{12} = \frac{E \nu}{(1 + \nu)(1 - 2\nu)} $$
!   $$ C_{33} = \frac{E}{2 (1 + \nu)} $$
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/Get_PlaneStrain_C_InvC_test_1.F90)
!
! See also: [[GetPlaneStrainC]]

INTERFACE
  MODULE SUBROUTINE Get_PlaneStrain_C_InvC(C, invC, youngsModulus, nu)
    REAL(DFP), INTENT(INOUT) :: C(:, :)
    !! elasticity matrix, at least 3 x 3; all entries are overwritten
    REAL(DFP), INTENT(INOUT) :: invC(:, :)
    !! inverse of `C`, at least 3 x 3; all entries are overwritten
    REAL(DFP), INTENT(IN) :: youngsModulus
    !! Young's modulus
    REAL(DFP), INTENT(IN) :: nu
    !! Poisson's ratio
  END SUBROUTINE Get_PlaneStrain_C_InvC
END INTERFACE

!----------------------------------------------------------------------------
!                                                      Get_PlaneStress_C_InvC
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the plane stress matrix `C` and its inverse `invC`
!
! Computes `C` and `invC` for a plane stress state from Young's modulus
! and Poisson's ratio.
! The matrices use Voigt notation with three strain components.
! The routine first sets all entries of `C` and `invC` to zero.
! It then fills the upper left 3 x 3 block.
!
! Formula:
!   $$ C_{11} = C_{22} = \frac{E}{1 - \nu^2} $$
!   $$ C_{12} = \frac{E \nu}{1 - \nu^2} $$
!   $$ C_{33} = \frac{E}{2 (1 + \nu)} $$
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/Get_PlaneStress_C_InvC_test_1.F90)
!
! See also: [[GetPlaneStressC]]

INTERFACE
  MODULE SUBROUTINE Get_PlaneStress_C_InvC(C, invC, youngsModulus, nu)
    REAL(DFP), INTENT(INOUT) :: C(:, :)
    !! elasticity matrix, at least 3 x 3; all entries are overwritten
    REAL(DFP), INTENT(INOUT) :: invC(:, :)
    !! inverse of `C`, at least 3 x 3; all entries are overwritten
    REAL(DFP), INTENT(IN) :: youngsModulus
    !! Young's modulus
    REAL(DFP), INTENT(IN) :: nu
    !! Poisson's ratio
  END SUBROUTINE Get_PlaneStress_C_InvC
END INTERFACE

!----------------------------------------------------------------------------
!                                                                        GetC
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-11-07
! summary: Returns the elasticity matrix `C` for 1D, 2D or 3D problems
!
! Fills `C` for an isotropic linear elastic material.
! The material is given by any valid pair of elastic constants.
! See [[GetYoungsModulus]] for the valid pairs.
! The routine acts according to `nsd`.
!
! - `nsd = 1`: sets `C(1, 1)` to Young's modulus.
! - `nsd = 2`: fills `C(1:3, 1:3)` for plane strain or plane stress.
! - `nsd = 3`: fills `C(1:6, 1:6)` for the 3D case.
!
! For any other `nsd`, the routine leaves `C` unchanged.
!
! @note
! `G` has no effect. Give the shear modulus as `mu`.
! @endnote
!
! @note
! For `nsd = 1`, the routine changes only `C(1, 1)`.
! For `nsd = 2` and `nsd = 3`, it sets the whole block to zero first.
! @endnote
!
! Examples
!
! - [test 2](|classes|LinearElasticModel/examples/GetC_test_2.F90)
!
! See also: [[Get3DC]], [[GetPlaneStrainC]], [[GetPlaneStressC]]

INTERFACE
  MODULE SUBROUTINE GetC(C, E, G, lambda, mu, nu, K, &
                         nsd, isPlaneStrain)
    REAL(DFP), INTENT(INOUT) :: C(:, :)
    !! elasticity matrix; at least 1 x 1, 3 x 3 or 6 x 6 for `nsd` 1, 2, 3
    REAL(DFP), OPTIONAL, INTENT(IN) :: E
    !! Young's modulus
    REAL(DFP), OPTIONAL, INTENT(IN) :: G
    !! shear modulus; not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! first Lame parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: mu
    !! shear modulus (second Lame parameter)
    REAL(DFP), OPTIONAL, INTENT(IN) :: nu
    !! Poisson's ratio
    REAL(DFP), OPTIONAL, INTENT(IN) :: K
    !! bulk modulus
    INTEGER(I4B), INTENT(IN) :: nsd
    !! number of space dimensions, 1, 2 or 3
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isPlaneStrain
    !! used only when `nsd = 2`; `.TRUE.` for plane strain,
    !! `.FALSE.` for plane stress; default `.TRUE.`
  END SUBROUTINE GetC
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      Get3DC
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-11-07
! summary: Returns the 3D elasticity matrix `C` from two elastic constants
!
! Fills `C` for an isotropic linear elastic material.
! The routine first converts the given constants to Young's modulus and
! Poisson's ratio.
! It then sets all entries of `C` to zero and fills the upper left
! 6 x 6 block in Voigt notation.
!
! @note
! `G` has no effect. Give the shear modulus as `mu`.
! @endnote
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/Get3DC_test_1.F90)
!
! See also: [[Get_3D_C_InvC]], [[GetC]]

INTERFACE
  MODULE SUBROUTINE Get3DC(C, E, G, lambda, mu, nu, K)
    REAL(DFP), INTENT(INOUT) :: C(:, :)
    !! elasticity matrix, at least 6 x 6; all entries are overwritten
    REAL(DFP), OPTIONAL, INTENT(IN) :: E
    !! Young's modulus
    REAL(DFP), OPTIONAL, INTENT(IN) :: G
    !! shear modulus; not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! first Lame parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: mu
    !! shear modulus (second Lame parameter)
    REAL(DFP), OPTIONAL, INTENT(IN) :: nu
    !! Poisson's ratio
    REAL(DFP), OPTIONAL, INTENT(IN) :: K
    !! bulk modulus
  END SUBROUTINE Get3DC
END INTERFACE

!----------------------------------------------------------------------------
!                                                             GetPlaneStrainC
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-11-07
! summary: Returns the plane strain matrix `C` from two elastic constants
!
! Fills `C` for an isotropic material in a plane strain state.
! The routine first converts the given constants to Young's modulus and
! Poisson's ratio.
! It then sets all entries of `C` to zero and fills the upper left
! 3 x 3 block in Voigt notation.
!
! @note
! `G` has no effect. Give the shear modulus as `mu`.
! @endnote
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/GetPlaneStrainC_test_1.F90)
!
! See also: [[Get_PlaneStrain_C_InvC]], [[GetC]]

INTERFACE
  MODULE SUBROUTINE GetPlaneStrainC(C, E, G, lambda, mu, nu, K)
    REAL(DFP), INTENT(INOUT) :: C(:, :)
    !! elasticity matrix, at least 3 x 3; all entries are overwritten
    REAL(DFP), OPTIONAL, INTENT(IN) :: E
    !! Young's modulus
    REAL(DFP), OPTIONAL, INTENT(IN) :: G
    !! shear modulus; not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! first Lame parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: mu
    !! shear modulus (second Lame parameter)
    REAL(DFP), OPTIONAL, INTENT(IN) :: nu
    !! Poisson's ratio
    REAL(DFP), OPTIONAL, INTENT(IN) :: K
    !! bulk modulus
  END SUBROUTINE GetPlaneStrainC
END INTERFACE

!----------------------------------------------------------------------------
!                                                             GetPlaneStressC
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the plane stress matrix `C` from two elastic constants
!
! Fills `C` for an isotropic material in a plane stress state.
! The routine first converts the given constants to Young's modulus and
! Poisson's ratio.
! It then sets all entries of `C` to zero and fills the upper left
! 3 x 3 block in Voigt notation.
!
! @note
! `G` has no effect. Give the shear modulus as `mu`.
! @endnote
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/GetPlaneStressC_test_1.F90)
!
! See also: [[Get_PlaneStress_C_InvC]], [[GetC]]

INTERFACE
  MODULE SUBROUTINE GetPlaneStressC(C, E, G, lambda, mu, nu, K)
    REAL(DFP), INTENT(INOUT) :: C(:, :)
    !! elasticity matrix, at least 3 x 3; all entries are overwritten
    REAL(DFP), OPTIONAL, INTENT(IN) :: E
    !! Young's modulus
    REAL(DFP), OPTIONAL, INTENT(IN) :: G
    !! shear modulus; not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! first Lame parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: mu
    !! shear modulus (second Lame parameter)
    REAL(DFP), OPTIONAL, INTENT(IN) :: nu
    !! Poisson's ratio
    REAL(DFP), OPTIONAL, INTENT(IN) :: K
    !! bulk modulus
  END SUBROUTINE GetPlaneStressC
END INTERFACE

!----------------------------------------------------------------------------
!                                                            GetYoungsModulus
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns Young's modulus from the given elastic constants
!
! If `E` is present, the function returns it.
! Otherwise it computes Young's modulus from two other constants.
! The valid pairs are:
!
! - `K` with `lambda`, `G`, `mu` or `nu`;
! - `lambda` with `G`, `mu` or `nu`;
! - `G` with `nu`;
! - `mu` with `nu`.
!
! @note
! Pass exactly the constants of one valid pair.
! For any other combination, the result is undefined.
! A debug build stops with an error.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - Young's modulus
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/GetYoungsModulus_test_1.F90)
!
! See also: [[GetYoungsModulusFEVar]], [[GetShearModulus]]

INTERFACE
  MODULE FUNCTION GetYoungsModulus(E, G, lambda, mu, nu, K) RESULT(ans)
    REAL(DFP), OPTIONAL, INTENT(IN) :: E
    !! Young's modulus
    REAL(DFP), OPTIONAL, INTENT(IN) :: G
    !! shear modulus
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! first Lame parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: mu
    !! shear modulus (second Lame parameter)
    REAL(DFP), OPTIONAL, INTENT(IN) :: nu
    !! Poisson's ratio
    REAL(DFP), OPTIONAL, INTENT(IN) :: K
    !! bulk modulus
    REAL(DFP) :: ans
    !! Young's modulus
  END FUNCTION GetYoungsModulus
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetYoungsModulusFEVar
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns Young's modulus as an `FEVariable_` from FE variables
!
! This is the `FEVariable_` version of [[GetYoungsModulus]].
! If `E` is present, the function returns it.
! Otherwise it computes Young's modulus from two other constants.
! The valid pairs are the same as in [[GetYoungsModulus]].
!
! @note
! Pass exactly the constants of one valid pair.
! For any other combination, `ans` is not set.
! A debug build stops with an error.
! @endnote
!
! Returns:
!   ans : `FEVariable_` - Young's modulus
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/GetYoungsModulusFEVar_test_1.F90)
!
! See also: [[GetYoungsModulus]]

INTERFACE
  MODULE FUNCTION GetYoungsModulusFEVar(E, G, lambda, mu, nu, K) RESULT(ans)
    TYPE(FEVariable_), OPTIONAL, INTENT(IN) :: E
    !! Young's modulus
    TYPE(FEVariable_), OPTIONAL, INTENT(IN) :: G
    !! shear modulus
    TYPE(FEVariable_), OPTIONAL, INTENT(IN) :: lambda
    !! first Lame parameter
    TYPE(FEVariable_), OPTIONAL, INTENT(IN) :: mu
    !! shear modulus (second Lame parameter)
    TYPE(FEVariable_), OPTIONAL, INTENT(IN) :: nu
    !! Poisson's ratio
    TYPE(FEVariable_), OPTIONAL, INTENT(IN) :: K
    !! bulk modulus
    TYPE(FEVariable_) :: ans
    !! Young's modulus
  END FUNCTION GetYoungsModulusFEVar
END INTERFACE

!----------------------------------------------------------------------------
!                                                           GetShearModulus
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the shear modulus from the given elastic constants
!
! If `G` is present, the function returns it.
! Otherwise, if `mu` is present, it returns `mu`.
! Otherwise it computes the shear modulus from two other constants.
! The valid pairs are:
!
! - `K` with `E`, `lambda` or `nu`;
! - `E` with `lambda` or `nu`;
! - `lambda` with `nu`.
!
! @note
! Pass exactly the constants of one valid pair.
! For any other combination, the result is undefined.
! A debug build stops with an error.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - shear modulus
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/GetShearModulus_test_1.F90)
!
! See also: [[GetYoungsModulus]]

INTERFACE
  MODULE FUNCTION GetShearModulus(E, G, lambda, mu, nu, K) RESULT(ans)
    REAL(DFP), OPTIONAL, INTENT(IN) :: E
    !! Young's modulus
    REAL(DFP), OPTIONAL, INTENT(IN) :: G
    !! shear modulus
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! first Lame parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: mu
    !! shear modulus (second Lame parameter)
    REAL(DFP), OPTIONAL, INTENT(IN) :: nu
    !! Poisson's ratio
    REAL(DFP), OPTIONAL, INTENT(IN) :: K
    !! bulk modulus
    REAL(DFP) :: ans
    !! shear modulus
  END FUNCTION GetShearModulus
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetShearModulusFEVar
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the shear modulus as an `FEVariable_` from FE variables
!
! This is the `FEVariable_` version of [[GetShearModulus]].
! If `G` is present, the function returns it.
! Otherwise, if `mu` is present, it returns `mu`.
! Otherwise it computes the shear modulus from two other constants.
! The valid pairs are the same as in [[GetShearModulus]].
!
! @note
! Pass only the constants of one valid pair.
! For any other combination, `ans` is not set.
! A debug build stops with an error.
! @endnote
!
! Returns:
!   ans : `FEVariable_` - shear modulus
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/GetShearModulusFEVar_test_1.F90)
!
! See also: [[GetShearModulus]], [[GetYoungsModulusFEVar]]

INTERFACE
  MODULE FUNCTION GetShearModulusFEVar(E, G, lambda, mu, nu, K) RESULT(ans)
    TYPE(FEVariable_), OPTIONAL, INTENT(IN) :: E
    !! Young's modulus
    TYPE(FEVariable_), OPTIONAL, INTENT(IN) :: G
    !! shear modulus
    TYPE(FEVariable_), OPTIONAL, INTENT(IN) :: lambda
    !! first Lame parameter
    TYPE(FEVariable_), OPTIONAL, INTENT(IN) :: mu
    !! shear modulus (second Lame parameter)
    TYPE(FEVariable_), OPTIONAL, INTENT(IN) :: nu
    !! Poisson's ratio
    TYPE(FEVariable_), OPTIONAL, INTENT(IN) :: K
    !! bulk modulus
    TYPE(FEVariable_) :: ans
    !! shear modulus
  END FUNCTION GetShearModulusFEVar
END INTERFACE

!----------------------------------------------------------------------------
!                                                             GetPoissonRatio
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-11-08
! summary: Returns Poisson's ratio from the given elastic constants
!
! If `nu` is present, the function returns it.
! Otherwise it computes Poisson's ratio from two other constants.
! If both `G` and `mu` are present, the function uses `mu`.
! The valid pairs are:
!
! - `lambda` with `G`, `mu`, `E` or `K`;
! - `G` or `mu` with `E` or `K`;
! - `E` with `K`.
!
! @note
! Pass only the constants of one valid pair.
! For any other combination, the result has no defined value.
! A debug build stops with an error.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - Poisson's ratio
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/GetPoissonRatio_test_1.F90)
!
! See also: [[GetYoungsModulus]], [[GetShearModulus]]

INTERFACE
  MODULE FUNCTION GetPoissonRatio(E, G, lambda, mu, nu, K) RESULT(ans)
    REAL(DFP), OPTIONAL, INTENT(IN) :: E
    !! Young's modulus
    REAL(DFP), OPTIONAL, INTENT(IN) :: G
    !! shear modulus
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! first Lame parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: mu
    !! shear modulus (second Lame parameter)
    REAL(DFP), OPTIONAL, INTENT(IN) :: nu
    !! Poisson's ratio
    REAL(DFP), OPTIONAL, INTENT(IN) :: K
    !! bulk modulus
    REAL(DFP) :: ans
    !! Poisson's ratio
  END FUNCTION GetPoissonRatio
END INTERFACE

!----------------------------------------------------------------------------
!                                                             GetElasticParam
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns `lam`, `G`, `EE` and `nu` from two given constants
!
! This routine fills all four constants from any one valid pair of inputs.
! It copies the given pair into the matching outputs.
! It computes the other two outputs from that pair.
! The valid pairs are:
!
! - `youngsModulus` with `poissonRatio`;
! - `shearModulus` with `youngsModulus` or `poissonRatio`;
! - `lambda` with `shearModulus`, `youngsModulus` or `poissonRatio`.
!
! @note
! Pass only the constants of one valid pair.
! For any other combination, the outputs stay unchanged.
! A debug build stops with an error.
! @endnote
!
! Examples
!
! - [test 2](|classes|LinearElasticModel/examples/GetElasticParam_test_2.F90)
!
! See also: [[GetLameParam]]

INTERFACE
  MODULE SUBROUTINE GetElasticParam(lam, G, EE, nu, shearModulus, &
                                    youngsModulus, poissonRatio, lambda)
    REAL(DFP), INTENT(INOUT) :: lam
    !! first Lame parameter, output
    REAL(DFP), INTENT(INOUT) :: G
    !! shear modulus, output
    REAL(DFP), INTENT(INOUT) :: EE
    !! Young's modulus, output
    REAL(DFP), INTENT(INOUT) :: nu
    !! Poisson's ratio, output
    REAL(DFP), OPTIONAL, INTENT(IN) :: shearModulus
    !! shear modulus, input
    REAL(DFP), OPTIONAL, INTENT(IN) :: youngsModulus
    !! Young's modulus, input
    REAL(DFP), OPTIONAL, INTENT(IN) :: poissonRatio
    !! Poisson's ratio, input
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! first Lame parameter, input
  END SUBROUTINE GetElasticParam
END INTERFACE

!----------------------------------------------------------------------------
!                                                                GetLameParam
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the Lame parameters `lam` and `mu` from two constants
!
! This routine computes the first Lame parameter `lam` and the shear
! modulus `mu` from any one valid pair of inputs.
! The valid pairs are:
!
! - `youngsModulus` with `poissonRatio`;
! - `shearModulus` with `youngsModulus` or `poissonRatio`;
! - `lambda` with `shearModulus`, `youngsModulus` or `poissonRatio`.
!
! @note
! Pass only the constants of one valid pair.
! For any other combination, the outputs stay unchanged.
! A debug build stops with an error.
! @endnote
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/GetLameParam_test_1.F90)
!
! See also: [[GetLameParamFEVar_]], [[GetElasticParam]]

INTERFACE
  MODULE SUBROUTINE GetLameParam(lam, mu, shearModulus, &
                                 youngsModulus, poissonRatio, lambda)
    REAL(DFP), INTENT(INOUT) :: lam
    !! first Lame parameter, output
    REAL(DFP), INTENT(INOUT) :: mu
    !! shear modulus (second Lame parameter), output
    REAL(DFP), OPTIONAL, INTENT(IN) :: shearModulus
    !! shear modulus, input
    REAL(DFP), OPTIONAL, INTENT(IN) :: youngsModulus
    !! Young's modulus, input
    REAL(DFP), OPTIONAL, INTENT(IN) :: poissonRatio
    !! Poisson's ratio, input
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! first Lame parameter, input
  END SUBROUTINE GetLameParam
END INTERFACE

!----------------------------------------------------------------------------
!                                                          GetLameParamFEVar_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the Lame parameters `lam` and `mu` as FE variables
!
! This is the `FEVariable_` version of [[GetLameParam]].
! It computes `lam` and `mu` value by value from any one valid pair.
! The valid pairs are the same as in [[GetLameParam]].
!
! @note
! Initiate `lam` and `mu` before the call.
! They must have the same length as the input variables.
! A debug build checks this and stops with an error.
! @endnote
!
! @note
! Pass only the constants of one valid pair.
! For any other combination, the outputs stay unchanged.
! @endnote
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/GetLameParamFEVar__test_1.F90)
!
! See also: [[GetLameParam]]

INTERFACE
  MODULE SUBROUTINE GetLameParamFEVar_(lam, mu, shearModulus, &
                                       youngsModulus, poissonRatio, lambda)
    TYPE(FEVariable_), INTENT(INOUT) :: lam
    !! first Lame parameter, output; initiate it before the call
    TYPE(FEVariable_), INTENT(INOUT) :: mu
    !! shear modulus (second Lame parameter), output; initiate it
    !! before the call
    TYPE(FEVariable_), OPTIONAL, INTENT(IN) :: shearModulus
    !! shear modulus, input
    TYPE(FEVariable_), OPTIONAL, INTENT(IN) :: youngsModulus
    !! Young's modulus, input
    TYPE(FEVariable_), OPTIONAL, INTENT(IN) :: poissonRatio
    !! Poisson's ratio, input
    TYPE(FEVariable_), OPTIONAL, INTENT(IN) :: lambda
    !! first Lame parameter, input
  END SUBROUTINE GetLameParamFEVar_
END INTERFACE

!----------------------------------------------------------------------------
!                                                               Include error
!----------------------------------------------------------------------------

END MODULE LinearElasticModelUtility

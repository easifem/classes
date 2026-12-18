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

MODULE LinearElasticModelUtility
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: err => e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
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
! summary:  This routine returns C and invC from E and nu

INTERFACE
  MODULE SUBROUTINE Get_3D_C_InvC(C, invC, youngsModulus, nu)
    REAL(DFP), INTENT(INOUT) :: C(:, :)
    REAL(DFP), INTENT(INOUT) :: invC(:, :)
    REAL(DFP), INTENT(IN) :: youngsModulus
    REAL(DFP), INTENT(IN) :: nu
  END SUBROUTINE Get_3D_C_InvC
END INTERFACE

!----------------------------------------------------------------------------
!                                                     Get_PlaneStrain_C_InvC
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-12-01
! summary:  This routine returns C and invC from E and nu

INTERFACE
  MODULE SUBROUTINE Get_PlaneStrain_C_InvC(C, invC, youngsModulus, nu)
    REAL(DFP), INTENT(INOUT) :: C(:, :)
    REAL(DFP), INTENT(INOUT) :: invC(:, :)
    REAL(DFP), INTENT(IN) :: youngsModulus
    REAL(DFP), INTENT(IN) :: nu
  END SUBROUTINE Get_PlaneStrain_C_InvC
END INTERFACE

!----------------------------------------------------------------------------
!                                                      Get_PlaneStress_C_InvC
!----------------------------------------------------------------------------

INTERFACE
  MODULE SUBROUTINE Get_PlaneStress_C_InvC(C, invC, youngsModulus, nu)
    REAL(DFP), INTENT(INOUT) :: C(:, :)
    REAL(DFP), INTENT(INOUT) :: invC(:, :)
    REAL(DFP), INTENT(IN) :: youngsModulus
    REAL(DFP), INTENT(IN) :: nu
  END SUBROUTINE Get_PlaneStress_C_InvC
END INTERFACE

!----------------------------------------------------------------------------
!                                                                        GetC
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-11-07
! summary:  master of Get C
!
! Give two elastic constants. The shear modulus can be given as `G` or
! as `mu`.
!
! `nsd` must be 1, 2 or 3; in debug builds another value raises an
! error, and `C` is not changed.
!
! Changes:
!   - 2026-12-18: `G` is passed on; before, it had no effect (#1250).
!   - 2026-12-18: A debug error for `nsd` other than 1, 2, 3 (#1254).
!
! Examples
!
! - [test 4](|classes|LinearElasticModel/examples/GetC_test_4.F90)
! - [test 6](|classes|LinearElasticModel/examples/GetC_test_6.F90)
!   `nsd = 4`
! - [test 2](|classes|LinearElasticModel/examples/Get3DC_test_2.F90)
!   the shear modulus as `G`

INTERFACE
  MODULE SUBROUTINE GetC(C, E, G, lambda, mu, nu, K, &
                         nsd, isPlaneStrain)
    REAL(DFP), INTENT(INOUT) :: C(:, :)
    REAL(DFP), OPTIONAL, INTENT(IN) :: E, G, lambda, mu, nu, K
    INTEGER(I4B), INTENT(IN) :: nsd
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isPlaneStrain
  END SUBROUTINE GetC
END INTERFACE

!----------------------------------------------------------------------------
!                                                                        GetC
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-11-07
! summary:  master of Get C
!
! Give two elastic constants. The shear modulus can be given as `G` or
! as `mu`.
!
! Changes:
!   - 2026-12-18: `G` is passed on; before, it had no effect (#1250).
!
! Examples
!
! - [test 2](|classes|LinearElasticModel/examples/Get3DC_test_2.F90)
!   the shear modulus as `G`

INTERFACE
  MODULE SUBROUTINE Get3DC(C, E, G, lambda, mu, nu, K)
    REAL(DFP), INTENT(INOUT) :: C(:, :)
    REAL(DFP), OPTIONAL, INTENT(IN) :: E, G, lambda, mu, nu, K
  END SUBROUTINE Get3DC
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetPlaneStrainC
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-11-07
! summary:  Get C for plane strain
!
! Give two elastic constants. The shear modulus can be given as `G` or
! as `mu`.
!
! Changes:
!   - 2026-12-18: `G` is passed on; before, it had no effect (#1250).
!
! Examples
!
! - [test 2](|classes|LinearElasticModel/examples/Get3DC_test_2.F90)
!   the shear modulus as `G`

INTERFACE
  MODULE SUBROUTINE GetPlaneStrainC(C, E, G, lambda, mu, nu, K)
    REAL(DFP), INTENT(INOUT) :: C(:, :)
    REAL(DFP), OPTIONAL, INTENT(IN) :: E, G, lambda, mu, nu, K
  END SUBROUTINE GetPlaneStrainC
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetPlaneStressC
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-11-07
! summary:  Get C for plane stress
!
! Give two elastic constants. The shear modulus can be given as `G` or
! as `mu`.
!
! Changes:
!   - 2026-12-18: `G` is passed on; before, it had no effect (#1250).
!
! Examples
!
! - [test 2](|classes|LinearElasticModel/examples/Get3DC_test_2.F90)
!   the shear modulus as `G`

INTERFACE
  MODULE SUBROUTINE GetPlaneStressC(C, E, G, lambda, mu, nu, K)
    REAL(DFP), INTENT(INOUT) :: C(:, :)
    REAL(DFP), OPTIONAL, INTENT(IN) :: E, G, lambda, mu, nu, K
  END SUBROUTINE GetPlaneStressC
END INTERFACE

!----------------------------------------------------------------------------
!                                                            GetYoungsModulus
!----------------------------------------------------------------------------

INTERFACE
  MODULE FUNCTION GetYoungsModulus(E, G, lambda, mu, nu, K) RESULT(ans)
    REAL(DFP), OPTIONAL, INTENT(IN) :: E
    REAL(DFP), OPTIONAL, INTENT(IN) :: G
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    REAL(DFP), OPTIONAL, INTENT(IN) :: mu
    REAL(DFP), OPTIONAL, INTENT(IN) :: nu
    REAL(DFP), OPTIONAL, INTENT(IN) :: K
    REAL(DFP) :: ans
  END FUNCTION GetYoungsModulus
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

INTERFACE
  MODULE FUNCTION GetYoungsModulusFEVar(E, G, lambda, mu, nu, K) RESULT(ans)
    TYPE(FEVariable_), OPTIONAL, INTENT(IN) :: E
    TYPE(FEVariable_), OPTIONAL, INTENT(IN) :: G
    TYPE(FEVariable_), OPTIONAL, INTENT(IN) :: lambda
    TYPE(FEVariable_), OPTIONAL, INTENT(IN) :: mu
    TYPE(FEVariable_), OPTIONAL, INTENT(IN) :: nu
    TYPE(FEVariable_), OPTIONAL, INTENT(IN) :: K
    TYPE(FEVariable_) :: ans
  END FUNCTION GetYoungsModulusFEVar
END INTERFACE

!----------------------------------------------------------------------------
!                                                           GetShearModulus
!----------------------------------------------------------------------------

INTERFACE
  MODULE FUNCTION GetShearModulus(E, G, lambda, mu, nu, K) RESULT(ans)
    REAL(DFP), OPTIONAL, INTENT(IN) :: E
    REAL(DFP), OPTIONAL, INTENT(IN) :: G
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    REAL(DFP), OPTIONAL, INTENT(IN) :: mu
    REAL(DFP), OPTIONAL, INTENT(IN) :: nu
    REAL(DFP), OPTIONAL, INTENT(IN) :: K
    REAL(DFP) :: ans
  END FUNCTION GetShearModulus
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

INTERFACE
  MODULE FUNCTION GetShearModulusFEVar(E, G, lambda, mu, nu, K) RESULT(ans)
    TYPE(FEVariable_), OPTIONAL, INTENT(IN) :: E
    TYPE(FEVariable_), OPTIONAL, INTENT(IN) :: G
    TYPE(FEVariable_), OPTIONAL, INTENT(IN) :: lambda
    TYPE(FEVariable_), OPTIONAL, INTENT(IN) :: mu
    TYPE(FEVariable_), OPTIONAL, INTENT(IN) :: nu
    TYPE(FEVariable_), OPTIONAL, INTENT(IN) :: K
    TYPE(FEVariable_) :: ans
  END FUNCTION GetShearModulusFEVar
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-11-08
! summary:  Get Poisson ratio from other parameters
!
! It returns `nu` if present, otherwise it computes the ratio from two of
! `lambda`, `G` (or `mu`), `E` and `K`.
!
! Changes:
!   - 2026-11-27: the pair `E`, `K` gives `(3K - E) / (6K)`; it gave
!     `(3K - E) K / 6`.
!
! Examples
!
! - [test 1](|classes|LinearElasticModel/examples/GetPoissonRatio_test_1.F90)
! - [test 2](|classes|LinearElasticModel/examples/GetPoissonRatio_test_2.F90)

INTERFACE
  MODULE FUNCTION GetPoissonRatio(E, G, lambda, mu, nu, K) RESULT(ans)
    REAL(DFP), OPTIONAL, INTENT(IN) :: E
    REAL(DFP), OPTIONAL, INTENT(IN) :: G
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    REAL(DFP), OPTIONAL, INTENT(IN) :: mu
    REAL(DFP), OPTIONAL, INTENT(IN) :: nu
    REAL(DFP), OPTIONAL, INTENT(IN) :: K
    REAL(DFP) :: ans
  END FUNCTION GetPoissonRatio
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

INTERFACE
  MODULE SUBROUTINE GetElasticParam(lam, G, EE, nu, shearModulus, &
                                    youngsModulus, poissonRatio, lambda)
    REAL(DFP), INTENT(INOUT) :: lam
    REAL(DFP), INTENT(INOUT) :: G
    REAL(DFP), INTENT(INOUT) :: EE
    REAL(DFP), INTENT(INOUT) :: nu
    REAL(DFP), OPTIONAL, INTENT(IN) :: shearModulus
    REAL(DFP), OPTIONAL, INTENT(IN) :: youngsModulus
    REAL(DFP), OPTIONAL, INTENT(IN) :: poissonRatio
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
  END SUBROUTINE GetElasticParam
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

INTERFACE
  MODULE SUBROUTINE GetLameParam(lam, mu, shearModulus, &
                                 youngsModulus, poissonRatio, lambda)
    REAL(DFP), INTENT(INOUT) :: lam
    REAL(DFP), INTENT(INOUT) :: mu
    REAL(DFP), OPTIONAL, INTENT(IN) :: shearModulus
    REAL(DFP), OPTIONAL, INTENT(IN) :: youngsModulus
    REAL(DFP), OPTIONAL, INTENT(IN) :: poissonRatio
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
  END SUBROUTINE GetLameParam
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

INTERFACE
  MODULE SUBROUTINE GetLameParamFEVar_(lam, mu, shearModulus, &
                                       youngsModulus, poissonRatio, lambda)
    TYPE(FEVariable_), INTENT(INOUT) :: lam
    !! lam should be initiated properly before calling this method
    TYPE(FEVariable_), INTENT(INOUT) :: mu
    !! mu should be initiated properly before calling this method
    TYPE(FEVariable_), OPTIONAL, INTENT(IN) :: shearModulus
    TYPE(FEVariable_), OPTIONAL, INTENT(IN) :: youngsModulus
    TYPE(FEVariable_), OPTIONAL, INTENT(IN) :: poissonRatio
    TYPE(FEVariable_), OPTIONAL, INTENT(IN) :: lambda
  END SUBROUTINE GetLameParamFEVar_
END INTERFACE

!----------------------------------------------------------------------------
!                                                               Include error
!----------------------------------------------------------------------------

END MODULE LinearElasticModelUtility

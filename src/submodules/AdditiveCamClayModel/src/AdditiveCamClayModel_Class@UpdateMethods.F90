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
! summary: Point methods of AdditiveCamClayModel_ that use the elastic laws
!
! The methods here share the parameters of a point (`CamClayParam_`).
! They also share the elastic laws. So they live together with the
! return mapping.
!
!# Return mapping
!
! Notation (compression positive): p, q, `eps_v`, `eps_s`, see the module.
! The unknowns of the local Newton method are X = (X1, g, y):
!
! - X1: x = ln(p / `p_n`) (hypoelastic) or u = `eps_v`^e / kappa*
!   (hyperelastic);
! - g: plastic multiplier (dimensionless, the flow is g * Ftilde);
! - y = ln(`p_c` / `p_cn`);
!
! with the residuals
!
! - r1 = kappa* X1 - `V_tr` + g Fp        (elastic volumetric relation)
! - r2 = f(p, q, `p_c`) / S               (consistency)
! - r3 = (lambda* - kappa*) y - g Fp    (hardening)
!
! where `V_tr` = d `eps_v` (hypo) or `eps_v`^`e_tr` (hyper).
! Also Fp = d `eps_v`^p / g, and S = `p_cn`^2 (MCC) or `p_cn` (OCC).
! q is an explicit function of (X1, g) (radial return):
!
! - hypo, MCC: q = q*(Gb) / (1 + c g Gb), c = 6 / (M^2 `p_cn`);
! - hypo, OCC: q = q*(Gb) - 3 Gb g;
! - hyper: `eps_s` = `eps_s_tr` / (1 + c mu g) (MCC), `eps_s_tr` - g (OCC),
!   q = 3 mu `eps_s`;
!
! where q*(Gb) is the deviatoric trial stress s* = `s_n` + 2 Gb de (Gb:
! secant or constant shear modulus). The stress is
! sigma = -p I + rho s* (hypo) or -p I + 2 mu rho `e_tr` (hyper).
! Here rho = q / q* (or `eps_s` / `eps_s_tr`) is a scalar.
!
! The consistent tangent is
! D = dsigma/deps|_X - dsigma/`dX` J^{-1} dr/deps.
!
! Changes:
!   - 2026-11-27: moved to classes from the elastoplasticity kernel,
!     without the Sekiguchi-Ohta anisotropy and the subloading surface.

SUBMODULE(AdditiveCamClayModel_Class) UpdateMethods
USE AbstractInfinitesimalStrainModel_Class, ONLY: &
  TypeInfinitesimalStrainModelOpt
USE BaseType, ONLY: math => TypeMathOpt
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE MaterialJacobian_Method, ONLY: Rank4DeviatoricProjector
USE MaterialJacobian_Method, ONLY: Rank4IdentityOtimesIdentity
USE VoigtUtility, ONLY: VoigtDev
USE VoigtUtility, ONLY: VoigtIdentity
USE VoigtUtility, ONLY: VoigtOuter
USE VoigtUtility, ONLY: VoigtStressNorm
USE VoigtUtility, ONLY: VoigtTrace
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: maxLocalIter = 60
!! maximum number of iterations of the local Newton method
REAL(DFP), PARAMETER :: localTol = 1.0D-12
!! tolerance of the local Newton method
INTEGER(I4B), PARAMETER :: infoNotConverged = -2
!! info when the local Newton method does not converge

!----------------------------------------------------------------------------
!                                                               CamClayLocal_
!----------------------------------------------------------------------------

!> Local residual, Jacobian, stress, and their derivatives at the local
! unknowns X of the return mapping (result of EvalLocal in `obj_Update`)

TYPE :: CamClayLocal_
  REAL(DFP) :: r(3) = math%zero
  REAL(DFP) :: J(3, 3) = math%zero
  REAL(DFP) :: p = math%zero
  REAL(DFP) :: q = math%zero
  REAL(DFP) :: pc = math%zero
  REAL(DFP) :: Fp = math%zero
  REAL(DFP) :: Fq = math%zero
  REAL(DFP) :: sig(6) = math%zero
  REAL(DFP) :: dsdX(6, 3) = math%zero
  REAL(DFP) :: dsde(6, 6) = math%zero
  REAL(DFP) :: drde(3, 6) = math%zero
  REAL(DFP) :: rho = math%zero
  REAL(DFP) :: sStar(6) = math%zero
  REAL(DFP) :: Gb = math%zero
  REAL(DFP) :: mu = math%zero
END TYPE CamClayLocal_

!----------------------------------------------------------------------------
!                                                                CamClayWork_
!----------------------------------------------------------------------------

!> Derivatives shared by the parts of EvalLocal in obj_Update

TYPE :: CamClayWork_
  REAL(DFP) :: g = math%zero
  REAL(DFP) :: pX1 = math%zero, pg = math%zero, pde(6) = math%zero
  REAL(DFP) :: qX1 = math%zero, qg = math%zero, qde(6) = math%zero
  REAL(DFP) :: fval = math%zero
  REAL(DFP) :: dfdp = math%zero, dfdq = math%zero, dfdpc = math%zero
  REAL(DFP) :: FpP = math%zero, FpPc = math%zero
  REAL(DFP) :: FpX1 = math%zero, FpG = math%zero, Fpde(6) = math%zero
END TYPE CamClayWork_

!----------------------------------------------------------------------------
!                                                               CamClayParam_
!----------------------------------------------------------------------------

!> Parameters of a point (from props) and derived values

TYPE :: CamClayParam_
  REAL(DFP) :: lambdaStar = math%zero
  REAL(DFP) :: kappaStar = math%zero
  REAL(DFP) :: M = math%zero
  REAL(DFP) :: e0 = math%zero
  REAL(DFP) :: nu = math%zero
  REAL(DFP) :: G0 = math%zero
  REAL(DFP) :: alphaHyper = math%zero
  REAL(DFP) :: pRef = math%zero
  REAL(DFP) :: OCR = math%zero
  REAL(DFP) :: pc0 = math%zero
  REAL(DFP) :: pMin = math%zero
END TYPE CamClayParam_

CONTAINS

!----------------------------------------------------------------------------
!                                                    GetReferenceElasticParam
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetReferenceElasticParam
TYPE(CamClayParam_) :: pp

pp = CamClayParamFromProps(props)
bulkModulus = pp%pRef / pp%kappaStar
shearModulus = ReferenceShearModulus(obj%elasticityType, pp)
END PROCEDURE obj_GetReferenceElasticParam

!----------------------------------------------------------------------------
!                                                           GetElasticTangent
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetElasticTangent
REAL(DFP) :: KK, GG
TYPE(LinearElasticModel_) :: linear

! the isotropic tangent of the reference moduli
CALL obj%GetReferenceElasticParam(props=props, bulkModulus=KK, &
                                  shearModulus=GG)
CALL linear%GetElasticTangent(props=[KK, GG], Ce=Ce)
END PROCEDURE obj_GetElasticTangent

!----------------------------------------------------------------------------
!                                                         GetElasticTangentAt
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetElasticTangentAt
REAL(DFP) :: p, K, G
TYPE(CamClayParam_) :: pp

pp = CamClayParamFromProps(props)

IF (obj%elasticityType .EQ. CC_ELASTIC_HYPER) THEN
  CALL HyperTangent(pp, internal(CC_INDX_ELASTIC:CC_INDX_ELASTIC + 5), Ce)
  RETURN
END IF

p = -VoigtTrace(stress) / math%three
IF (p .LE. math%zero) p = pp%pRef
K = p / pp%kappaStar
IF (obj%elasticityType .EQ. CC_ELASTIC_POISSON) THEN
  G = PoissonFactor(pp%nu) * K
ELSE
  G = pp%G0
END IF

Ce = K * Rank4IdentityOtimesIdentity() + &
     math%two * G * Rank4DeviatoricProjector()
END PROCEDURE obj_GetElasticTangentAt

!----------------------------------------------------------------------------
!                                                          InitializeInternal
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_InitializeInternal
REAL(DFP) :: p0, q0, s0(6), pcNC, pc
INTEGER(I4B) :: ntot
TYPE(CamClayParam_) :: pp

pp = CamClayParamFromProps(props)

ntot = obj%GetTotalInternal()
internal(1:ntot) = math%zero
info = TypeInfinitesimalStrainModelOpt%elastic

p0 = -VoigtTrace(stress) / math%three
s0 = VoigtDev(stress)

IF (p0 .LE. MAX(pp%pMin, math%zero)) THEN
  info = TypeInfinitesimalStrainModelOpt%failure
  RETURN
END IF

q0 = math%sqrt_three_by_two * VoigtStressNorm(s0)

! preconsolidation pressure of the yield surface through (p0, q0)
IF (obj%yieldType .EQ. CC_YIELD_MODIFIED) THEN
  pcNC = p0 + q0**2 / (pp%M**2 * p0)
ELSE
  pcNC = p0 * EXP(q0 / (pp%M * p0))
END IF

IF (obj%pc0Given) THEN
  pc = pp%pc0
  IF (pc .LT. pcNC * (math%one - 1.0D-10)) THEN
    ! the initial stress is outside the yield surface
    info = TypeInfinitesimalStrainModelOpt%failure
    RETURN
  END IF
ELSE
  pc = pp%OCR * pcNC
END IF

internal(CC_INDX_PC) = pc
internal(CC_INDX_VOID) = pp%e0

IF (obj%elasticityType .EQ. CC_ELASTIC_HYPER) THEN
  CALL HyperInitialStrain(pp, p0, q0, s0, &
                          internal(CC_INDX_ELASTIC:CC_INDX_ELASTIC + 5))
END IF
END PROCEDURE obj_InitializeInternal

!----------------------------------------------------------------------------
!                                                                      Update
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Update
LOGICAL(LGT) :: isHyper, isMCC, isConv
INTEGER(I4B) :: it, ls, iinfo, ntot
REAL(DFP) :: de(6), dev, deT(6), pn, sn(6), pcn, eeN(6), eeTr(6), &
             eTr(6), evTr, esTr, nTr(6), Vtr, ks, ls_, S, X(3), dX(3), &
             Xt(3), w(3), rn, rnt, step, sStar(6), a, pk, Gk, qs, dvp, &
             dsp, dep(6), Z(3, 6), ftr, ns
TYPE(CamClayLocal_) :: loc
TYPE(CamClayParam_) :: pp

pp = CamClayParamFromProps(props)

isHyper = obj%elasticityType .EQ. CC_ELASTIC_HYPER
isMCC = obj%yieldType .EQ. CC_YIELD_MODIFIED
ks = pp%kappaStar
ls_ = pp%lambdaStar - pp%kappaStar

ntot = obj%GetTotalInternal()
internal(1:ntot) = internal0(1:ntot)
plasticStrain(1:6) = plasticStrain0(1:6)
stress = stress0

de = strain - strain0
dev = -(de(1) + de(2) + de(3))
deT = MATMUL(Rank4DeviatoricProjector(), de)
pn = -VoigtTrace(stress0) / math%three
sn = VoigtDev(stress0)
pcn = internal0(CC_INDX_PC)
eeN = internal0(CC_INDX_ELASTIC:CC_INDX_ELASTIC + 5)

IF (pcn .LE. math%zero .OR. ((.NOT. isHyper) .AND. pn .LE. math%zero)) THEN
  info = TypeInfinitesimalStrainModelOpt%failure
  RETURN
END IF

IF (isMCC) THEN
  S = pcn**2
ELSE
  S = pcn
END IF

! trial elastic strain (hyperelastic)
eeTr = eeN + de
evTr = -(eeTr(1) + eeTr(2) + eeTr(3))
eTr = MATMUL(Rank4DeviatoricProjector(), eeTr)
ns = VoigtStressNorm(eTr)
esTr = math%sqrt_two_by_three * ns
nTr = math%zero
IF (ns .GT. 1.0D-14 * MAX(ABS(evTr), 1.0D-12)) nTr = eTr / ns

IF (isHyper) THEN
  Vtr = evTr
ELSE
  Vtr = dev
END IF

!----------------------------------------------------------------------------
!                                     elastic trial: X = (Vtr / kappa*, 0, 0)
!----------------------------------------------------------------------------
X = [Vtr / ks, math%zero, math%zero]
CALL EvalLocal(X, loc)
ftr = loc%r(2)

IF (ftr .LE. TypeInfinitesimalStrainModelOpt%yieldTolerance) THEN
  stress = loc%sig
  info = TypeInfinitesimalStrainModelOpt%elastic
  CALL UpdateInternal(math%zero, math%zero, loc, internal, plasticStrain)

  ! elastic tangent: X1 = Vtr / kappa*, dX1/de = -I / kappa*
  IF (PRESENT(D)) THEN
    D = loc%dsde - VoigtOuter(loc%dsdX(:, 1), VoigtIdentity()) / ks
  END IF

  RETURN
END IF

!----------------------------------------------------------------------------
!                   original Cam clay: return to the corner (p, q) = (p_c, 0)
!----------------------------------------------------------------------------
IF (.NOT. isMCC) THEN
  IF (isHyper) THEN
    a = (LOG(pp%pRef / pcn) + evTr / ks) / (math%one / ks + math%one / ls_)
    pk = pp%pRef * EXP((evTr - a) / ks)
    qs = esTr
    Gk = math%zero
  ELSE
    a = (LOG(pn / pcn) + dev / ks) / (math%one / ks + math%one / ls_)
    pk = pn * EXP((dev - a) / ks)
    Gk = ShearHypo((dev - a) / ks)
    sStar = sn + math%two * Gk * deT
    ! required deviatoric plastic strain to bring s to zero,
    ! E = s* / (2 G), qs = sqrt(2/3) ||E||
    qs = math%sqrt_two_by_three * VoigtStressNorm(sStar) / (math%two * Gk)
  END IF

  ! normal cone of the corner: qs <= a / M
  IF (a .GT. math%zero .AND. qs * pp%M .LE. a) THEN
    stress = math%zero
    stress(1:3) = -pk
    info = TypeInfinitesimalStrainModelOpt%apex
    ! plastic strain: volumetric a, deviatoric removes all of s (or e)
    IF (isHyper) THEN
      dep = TensorToEng(eTr)
    ELSE
      dep = TensorToEng(sStar / (math%two * Gk))
    END IF

    dep(1:3) = dep(1:3) - a / math%three
    internal(1) = internal0(1) + qs
    plasticStrain(1:6) = plasticStrain0(1:6) + dep
    internal(CC_INDX_PC) = pk
    internal(CC_INDX_EPSVP) = internal0(CC_INDX_EPSVP) + a
    internal(CC_INDX_VOID) = VoidRatio()
    internal(CC_INDX_ELASTIC:CC_INDX_ELASTIC + 5) = eeN + de - dep
    ! along the normal compression line: dp = p / lambda* d eps_v
    IF (PRESENT(D)) THEN
      D = (pk / pp%lambdaStar) * &
          VoigtOuter(VoigtIdentity(), VoigtIdentity())
    END IF

    RETURN
  END IF
END IF

!----------------------------------------------------------------------------
!                               smooth return: Newton method with line search
!----------------------------------------------------------------------------
w = [math%one / ks, math%one, math%one / ls_]
rn = MAXVAL(ABS(w * loc%r))
isConv = .FALSE.

it_loop: DO it = 1, maxLocalIter
  dX = math%zero
  CALL SolveNMulti(3, loc%J, RESHAPE(-loc%r, [3, 1]), Z(:, 1:1), iinfo)
  IF (iinfo .NE. 0) EXIT it_loop
  dX = Z(:, 1)

  step = math%one
  ls_loop: DO ls = 1, 30
    Xt = X + step * dX
    CALL EvalLocal(Xt, loc)
    rnt = MAXVAL(ABS(w * loc%r))
    IF (rnt .LT. (math%one - 1.0D-4 * step) * rn .OR. &
        rnt .LE. localTol) EXIT ls_loop
    step = math%half * step
  END DO ls_loop

  X = Xt
  rn = rnt
  IF (rn .LE. localTol) THEN
    isConv = .TRUE.
    EXIT it_loop
  END IF
END DO it_loop

IF (.NOT. isConv .OR. X(2) .LT. math%zero .OR. loc%q .LT. math%zero) THEN
  info = infoNotConverged
  stress = stress0
  RETURN
END IF

stress = loc%sig
info = TypeInfinitesimalStrainModelOpt%plastic
dvp = X(2) * loc%Fp
dsp = X(2) * loc%Fq
CALL UpdateInternal(dvp, dsp, loc, internal, plasticStrain)

IF (PRESENT(D)) THEN
  CALL SolveNMulti(3, loc%J, loc%drde, Z, iinfo)
  D = loc%dsde - MATMUL(loc%dsdX, Z)
END IF

CONTAINS

!----------------------------------------------------------------------------
!                                                                   ShearHypo
!----------------------------------------------------------------------------

! Shear modulus of hypoelastic laws as a function of x = ln(p / p_n)

PURE FUNCTION ShearHypo(x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x
  REAL(DFP) :: ans, phi, dphi

  IF (obj%elasticityType .EQ. CC_ELASTIC_SHEAR) THEN
    ans = pp%G0
  ELSE
    CALL SecantFactor(x, phi, dphi)
    ans = PoissonFactor(pp%nu) * pn * phi / ks
  END IF
END FUNCTION ShearHypo

!----------------------------------------------------------------------------
!                                                                   EvalLocal
!----------------------------------------------------------------------------

! Local residual, Jacobian, stress and their derivatives at X

PURE SUBROUTINE EvalLocal(X, loc)
  REAL(DFP), INTENT(IN) :: X(3)
  TYPE(CamClayLocal_), INTENT(OUT) :: loc
  TYPE(CamClayWork_) :: wk

  wk%g = X(2)
  loc%pc = pcn * EXP(X(3))

  ! p, q, stress, and their derivatives
  IF (isHyper) THEN
    CALL EvalStressHyper(X, loc, wk)
  ELSE
    CALL EvalStressHypo(X, loc, wk)
  END IF

  ! yield function and flow direction
  CALL EvalYield(loc, wk)

  ! residual and Jacobian
  CALL EvalResidual(X, loc, wk)
END SUBROUTINE EvalLocal

!----------------------------------------------------------------------------
!                                                              EvalStressHypo
!----------------------------------------------------------------------------

! Stress of the hypoelastic laws: p = p_n exp(x)

PURE SUBROUTINE EvalStressHypo(X, loc, wk)
  REAL(DFP), INTENT(IN) :: X(3)
  TYPE(CamClayLocal_), INTENT(INOUT) :: loc
  TYPE(CamClayWork_), INTENT(INOUT) :: wk
  REAL(DFP) :: g, c, den, Gb, Gbx, phi, dphi, nsS, qStar, qsX, qsde(6), &
               sStar(6), dsStarX(6), rho, rhoX1, rhog, rhode(6)

  g = wk%g
  rhode = math%zero

  loc%p = pn * EXP(X(1))
  wk%pX1 = loc%p
  wk%pg = math%zero
  IF (obj%elasticityType .EQ. CC_ELASTIC_SHEAR) THEN
    Gb = pp%G0
    Gbx = math%zero
  ELSE
    CALL SecantFactor(X(1), phi, dphi)
    Gb = PoissonFactor(pp%nu) * pn * phi / ks
    Gbx = PoissonFactor(pp%nu) * pn * dphi / ks
  END IF

  ! deviatoric trial stress, s* = s_n + 2 Gb de
  sStar = sn + math%two * Gb * deT
  dsStarX = math%two * Gbx * deT
  nsS = VoigtStressNorm(sStar)
  qStar = math%sqrt_three_by_two * nsS
  qsX = math%zero
  qsde = math%zero
  IF (qStar .GT. math%zero) THEN
    qsX = 1.5_DFP * DotM(sStar, dsStarX) / qStar
    qsde = math%three * Gb * sStar / qStar
  END IF

  IF (isMCC) THEN
    c = math%six / (pp%M**2 * pcn)
    den = math%one + c * g * Gb
    rho = math%one / den
    loc%q = qStar * rho
    wk%qX1 = qsX * rho - qStar * c * g * Gbx / den**2
    wk%qg = -qStar * c * Gb / den**2
    wk%qde = rho * qsde
    rhoX1 = -c * g * Gbx / den**2
    rhog = -c * Gb / den**2
  ELSE
    loc%q = qStar - math%three * Gb * g
    wk%qX1 = qsX - math%three * g * Gbx
    wk%qg = math%minus_three * Gb
    wk%qde = qsde
    rho = math%one
    rhoX1 = math%zero
    rhog = math%zero
    IF (qStar .GT. math%zero) THEN
      rho = loc%q / qStar
      rhoX1 = math%minus_three * g * Gbx / qStar + &
              math%three * Gb * g * qsX / qStar**2
      rhog = math%minus_three * Gb / qStar
      rhode = math%three * Gb * g / qStar**2 * qsde
    END IF
  END IF

  loc%sig = -loc%p * VoigtIdentity() + rho * sStar
  loc%dsdX(:, 1) = -wk%pX1 * VoigtIdentity() + rhoX1 * sStar + &
                   rho * dsStarX
  loc%dsdX(:, 2) = rhog * sStar
  loc%dsdX(:, 3) = math%zero
  loc%dsde = rho * math%two * Gb * Rank4DeviatoricProjector() + &
             VoigtOuter(sStar, rhode)

  loc%rho = rho
  loc%sStar = sStar
  loc%Gb = Gb
END SUBROUTINE EvalStressHypo

!----------------------------------------------------------------------------
!                                                             EvalStressHyper
!----------------------------------------------------------------------------

! Stress of the hyperelastic law: eps_v^e = kappa* u

PURE SUBROUTINE EvalStressHyper(X, loc, wk)
  REAL(DFP), INTENT(IN) :: X(3)
  TYPE(CamClayLocal_), INTENT(INOUT) :: loc
  TYPE(CamClayWork_), INTENT(INOUT) :: wk
  REAL(DFP) :: g, c, den, P0, mu, muU, beta, es, esU, esG, esde(6), rho, &
               rhoX1, rhog, rhode(6)

  g = wk%g
  rhode = math%zero

  P0 = pp%pRef * EXP(X(1))
  mu = pp%G0 + pp%alphaHyper * P0
  muU = pp%alphaHyper * P0
  beta = 1.5_DFP * pp%alphaHyper / ks

  IF (isMCC) THEN
    c = math%six / (pp%M**2 * pcn)
    den = math%one + c * mu * g
    rho = math%one / den
    es = esTr * rho
    esU = -esTr * c * g * muU / den**2
    esG = -esTr * c * mu / den**2
    esde = rho * math%sqrt_two_by_three * nTr
    rhoX1 = -c * g * muU / den**2
    rhog = -c * mu / den**2
  ELSE
    es = esTr - g
    esU = math%zero
    esG = math%minus_one
    esde = math%sqrt_two_by_three * nTr
    rho = math%one
    rhoX1 = math%zero
    rhog = math%zero
    IF (esTr .GT. math%zero) THEN
      rho = es / esTr
      rhog = math%minus_one / esTr
      rhode = g / esTr**2 * math%sqrt_two_by_three * nTr
    END IF
  END IF

  loc%p = P0 * (math%one + beta * es**2)
  wk%pX1 = loc%p + math%two * beta * P0 * es * esU
  wk%pg = math%two * beta * P0 * es * esG
  wk%pde = math%two * beta * P0 * es * esde
  loc%q = math%three * mu * es
  wk%qX1 = math%three * muU * es + math%three * mu * esU
  wk%qg = math%three * mu * esG
  wk%qde = math%three * mu * esde

  loc%sig = -loc%p * VoigtIdentity() + math%two * mu * rho * eTr
  loc%dsdX(:, 1) = -wk%pX1 * VoigtIdentity() + &
                   math%two * (muU * rho + mu * rhoX1) * eTr
  loc%dsdX(:, 2) = -wk%pg * VoigtIdentity() + math%two * mu * rhog * eTr
  loc%dsdX(:, 3) = math%zero
  loc%dsde = -VoigtOuter(VoigtIdentity(), wk%pde) + &
             math%two * mu * rho * Rank4DeviatoricProjector() + &
             math%two * mu * VoigtOuter(eTr, rhode)

  loc%rho = rho
  loc%mu = mu
END SUBROUTINE EvalStressHyper

!----------------------------------------------------------------------------
!                                                                   EvalYield
!----------------------------------------------------------------------------

! Yield function and flow (d f / d p, d f / d q)

PURE SUBROUTINE EvalYield(loc, wk)
  TYPE(CamClayLocal_), INTENT(INOUT) :: loc
  TYPE(CamClayWork_), INTENT(INOUT) :: wk
  REAL(DFP) :: p, q, pc

  p = loc%p
  q = loc%q
  pc = loc%pc

  IF (isMCC) THEN
    wk%fval = q**2 / pp%M**2 + p * (p - pc)
    wk%dfdp = math%two * p - pc
    wk%dfdq = math%two * q / pp%M**2
    wk%dfdpc = -p
    loc%Fp = wk%dfdp / pcn
    loc%Fq = wk%dfdq / pcn
    wk%FpP = math%two / pcn
    wk%FpPc = math%minus_one / pcn
  ELSE
    wk%fval = q + pp%M * p * LOG(p / pc)
    wk%dfdp = pp%M * (LOG(p / pc) + math%one)
    wk%dfdq = math%one
    wk%dfdpc = -pp%M * p / pc
    loc%Fp = wk%dfdp
    loc%Fq = math%one
    wk%FpP = pp%M / p
    wk%FpPc = -pp%M / pc
  END IF

  wk%FpX1 = wk%FpP * wk%pX1
  wk%FpG = wk%FpP * wk%pg
  wk%Fpde = wk%FpP * wk%pde
END SUBROUTINE EvalYield

!----------------------------------------------------------------------------
!                                                                EvalResidual
!----------------------------------------------------------------------------

! Residual of the local equations, its Jacobian, and d r / d strain

PURE SUBROUTINE EvalResidual(X, loc, wk)
  REAL(DFP), INTENT(IN) :: X(3)
  TYPE(CamClayLocal_), INTENT(INOUT) :: loc
  TYPE(CamClayWork_), INTENT(IN) :: wk
  REAL(DFP) :: g, pc, Fp

  g = wk%g
  pc = loc%pc
  Fp = loc%Fp

  loc%r(1) = ks * X(1) - Vtr + g * Fp
  loc%r(2) = wk%fval / S
  loc%r(3) = ls_ * X(3) - g * Fp

  loc%J(1, 1) = ks + g * wk%FpX1
  loc%J(1, 2) = Fp + g * wk%FpG
  loc%J(1, 3) = g * wk%FpPc * pc
  loc%J(2, 1) = (wk%dfdp * wk%pX1 + wk%dfdq * wk%qX1) / S
  loc%J(2, 2) = (wk%dfdp * wk%pg + wk%dfdq * wk%qg) / S
  loc%J(2, 3) = wk%dfdpc * pc / S
  loc%J(3, 1) = -g * wk%FpX1
  loc%J(3, 2) = -(Fp + g * wk%FpG)
  loc%J(3, 3) = ls_ - g * wk%FpPc * pc

  loc%drde(1, :) = VoigtIdentity() + g * wk%Fpde
  loc%drde(2, :) = (wk%dfdp * wk%pde + wk%dfdq * wk%qde) / S
  loc%drde(3, :) = -g * wk%Fpde
END SUBROUTINE EvalResidual

!----------------------------------------------------------------------------
!                                                              UpdateInternal
!----------------------------------------------------------------------------

! Internal variables after the update

PURE SUBROUTINE UpdateInternal(dvp, dsp, loc, internal, plasticStrain)
  REAL(DFP), INTENT(IN) :: dvp, dsp
  TYPE(CamClayLocal_), INTENT(IN) :: loc
  REAL(DFP), INTENT(INOUT) :: internal(:)
  REAL(DFP), INTENT(INOUT) :: plasticStrain(:)
  REAL(DFP) :: dep(6)

  ! deviatoric plastic strain (tensor components), radial
  IF (isHyper) THEN
    dep = (math%one - loc%rho) * eTr
  ELSE IF (loc%Gb .GT. math%zero) THEN
    dep = (math%one - loc%rho) * loc%sStar / (math%two * loc%Gb)
  ELSE
    dep = math%zero
  END IF

  dep = TensorToEng(dep)
  dep(1:3) = dep(1:3) - dvp / math%three
  internal(1) = internal0(1) + dsp
  plasticStrain(1:6) = plasticStrain0(1:6) + dep
  internal(CC_INDX_PC) = loc%pc
  internal(CC_INDX_EPSVP) = internal0(CC_INDX_EPSVP) + dvp
  internal(CC_INDX_VOID) = VoidRatio()
  internal(CC_INDX_ELASTIC:CC_INDX_ELASTIC + 5) = eeN + de - dep
END SUBROUTINE UpdateInternal

!----------------------------------------------------------------------------
!                                                                   VoidRatio
!----------------------------------------------------------------------------

PURE FUNCTION VoidRatio() RESULT(ans)
  REAL(DFP) :: ans

  ! eps_v (compression positive) from the initial state
  ans = (math%one + pp%e0) * EXP(strain(1) + strain(2) + strain(3)) - &
        math%one
END FUNCTION VoidRatio

END PROCEDURE obj_Update

!----------------------------------------------------------------------------
!                                                       CamClayParamFromProps
!----------------------------------------------------------------------------

!> Parameters of a point from props, with lambda* and kappa*

PURE FUNCTION CamClayParamFromProps(props) RESULT(ans)
  REAL(DFP), INTENT(IN) :: props(:)
  TYPE(CamClayParam_) :: ans

  ans%e0 = props(CC_E0)
  ans%lambdaStar = props(CC_LAMBDA) / (math%one + ans%e0)
  ans%kappaStar = props(CC_KAPPA) / (math%one + ans%e0)
  ans%M = props(CC_M)
  ans%nu = props(CC_NU)
  ans%G0 = props(CC_G0)
  ans%alphaHyper = props(CC_ALPHA)
  ans%pRef = props(CC_PREF)
  ans%OCR = props(CC_OCR)
  ans%pc0 = props(CC_PC0)
  ans%pMin = props(CC_PMIN)
END FUNCTION CamClayParamFromProps

!----------------------------------------------------------------------------
!                                                       ReferenceShearModulus
!----------------------------------------------------------------------------

!> Shear modulus of the elastic law at the reference pressure

PURE FUNCTION ReferenceShearModulus(elasticityType, pp) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: elasticityType
  TYPE(CamClayParam_), INTENT(IN) :: pp
  REAL(DFP) :: ans

  REAL(DFP) :: K

  SELECT CASE (elasticityType)
  CASE (CC_ELASTIC_POISSON)
    K = pp%pRef / pp%kappaStar
    ans = PoissonFactor(pp%nu) * K
  CASE (CC_ELASTIC_SHEAR)
    ans = pp%G0
  CASE DEFAULT
    ans = pp%G0 + pp%alphaHyper * pp%pRef
  END SELECT
END FUNCTION ReferenceShearModulus

!----------------------------------------------------------------------------
!                                                               PoissonFactor
!----------------------------------------------------------------------------

!> Factor of the shear modulus, G = 3 (1 - 2 nu) / (2 (1 + nu)) K

PURE FUNCTION PoissonFactor(nu) RESULT(ans)
  REAL(DFP), INTENT(IN) :: nu
  REAL(DFP) :: ans

  ans = 1.5_DFP * (math%one - math%two * nu) / (math%one + nu)
END FUNCTION PoissonFactor

!----------------------------------------------------------------------------
!                                                                SecantFactor
!----------------------------------------------------------------------------

!> phi(x) = (exp(x) - 1) / x and its derivative (secant bulk modulus,
! `K_bar` = `p_n` phi(x) / kappa*)

PURE SUBROUTINE SecantFactor(x, phi, dphi)
  REAL(DFP), INTENT(IN) :: x
  REAL(DFP), INTENT(OUT) :: phi
  REAL(DFP), INTENT(OUT) :: dphi

  REAL(DFP) :: ex

  IF (ABS(x) .LT. 1.0D-4) THEN
    phi = math%one + x / math%two + x**2 / math%six + x**3 / 24.0_DFP
    dphi = math%half + x / math%three + x**2 / math%eight + x**3 / 30.0_DFP
  ELSE
    ex = EXP(x)
    phi = (ex - math%one) / x
    dphi = (x * ex - ex + math%one) / x**2
  END IF
END SUBROUTINE SecantFactor

!----------------------------------------------------------------------------
!                                                                        DotM
!----------------------------------------------------------------------------

!> Contraction a : b of two stress-like (tensor component) Voigt vectors

PURE FUNCTION DotM(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(6)
  REAL(DFP), INTENT(IN) :: b(6)
  REAL(DFP) :: ans

  ans = a(1) * b(1) + a(2) * b(2) + a(3) * b(3) + &
        math%two * (a(4) * b(4) + a(5) * b(5) + a(6) * b(6))
END FUNCTION DotM

!----------------------------------------------------------------------------
!                                                                 TensorToEng
!----------------------------------------------------------------------------

!> Tensor components to engineering (strain-like) Voigt vector

PURE FUNCTION TensorToEng(a) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(6)
  REAL(DFP) :: ans(6)

  ans(1:3) = a(1:3)
  ans(4:6) = math%two * a(4:6)
END FUNCTION TensorToEng

!----------------------------------------------------------------------------
!                                                                 SolveNMulti
!----------------------------------------------------------------------------

!> Solve A X = B, A (n x n), B (n x m), Gaussian elimination with partial
! pivoting

PURE SUBROUTINE SolveNMulti(n, A, B, X, info)
  INTEGER(I4B), INTENT(IN) :: n
  REAL(DFP), INTENT(IN) :: A(:, :)
  REAL(DFP), INTENT(IN) :: B(:, :)
  REAL(DFP), INTENT(OUT) :: X(:, :)
  INTEGER(I4B), INTENT(OUT) :: info

  REAL(DFP) :: M(n, n), Rm(n, SIZE(B, 2)), tmpA(n), tmpB(SIZE(B, 2)), f
  INTEGER(I4B) :: k, i, piv

  M = A(1:n, 1:n)
  Rm = B(1:n, :)
  info = 0
  elim_loop: DO k = 1, n
    piv = k - 1 + MAXLOC(ABS(M(k:n, k)), 1)
    IF (ABS(M(piv, k)) .LE. TINY(math%one)) THEN
      info = 1
      X = math%zero
      RETURN
    END IF

    IF (piv .NE. k) THEN
      tmpA = M(k, :)
      M(k, :) = M(piv, :)
      M(piv, :) = tmpA
      tmpB = Rm(k, :)
      Rm(k, :) = Rm(piv, :)
      Rm(piv, :) = tmpB
    END IF

    DO i = k + 1, n
      f = M(i, k) / M(k, k)
      M(i, k:n) = M(i, k:n) - f * M(k, k:n)
      Rm(i, :) = Rm(i, :) - f * Rm(k, :)
    END DO
  END DO elim_loop

  back_loop: DO k = n, 1, -1
    X(k, :) = Rm(k, :)
    DO i = k + 1, n
      X(k, :) = X(k, :) - M(k, i) * X(i, :)
    END DO

    X(k, :) = X(k, :) / M(k, k)
  END DO back_loop
END SUBROUTINE SolveNMulti

!----------------------------------------------------------------------------
!                                                                HyperTangent
!----------------------------------------------------------------------------

!> Elastic tangent of the hyperelastic law at the elastic strain ee

PURE SUBROUTINE HyperTangent(pp, ee, Ce)
  TYPE(CamClayParam_), INTENT(IN) :: pp
  REAL(DFP), INTENT(IN) :: ee(6)
  REAL(DFP), INTENT(INOUT) :: Ce(6, 6)

  REAL(DFP) :: ev, eT(6), ns, es, n(6), P0, mu, p, beta, c

  ev = -(ee(1) + ee(2) + ee(3))
  eT = MATMUL(Rank4DeviatoricProjector(), ee)
  ns = VoigtStressNorm(eT)
  es = math%sqrt_two_by_three * ns
  n = math%zero
  IF (ns .GT. math%zero) n = eT / ns
  P0 = pp%pRef * EXP(ev / pp%kappaStar)
  mu = pp%G0 + pp%alphaHyper * P0
  beta = 1.5_DFP * pp%alphaHyper / pp%kappaStar
  p = P0 * (math%one + beta * es**2)
  ! dp/d eps_s = dq/d eps_v = 3 alpha P0 eps_s / kappa*
  c = math%sqrt_two_by_three * math%three * pp%alphaHyper * P0 * es / &
      pp%kappaStar
  Ce = (p / pp%kappaStar) * Rank4IdentityOtimesIdentity() - &
       c * (VoigtOuter(VoigtIdentity(), n) + &
            VoigtOuter(n, VoigtIdentity())) + &
       math%two * mu * Rank4DeviatoricProjector()
END SUBROUTINE HyperTangent

!----------------------------------------------------------------------------
!                                                          HyperInitialStrain
!----------------------------------------------------------------------------

!> Elastic strain of the hyperelastic law for the stress (p0, q0, s0)

SUBROUTINE HyperInitialStrain(pp, p0, q0, s0, ee)
  TYPE(CamClayParam_), INTENT(IN) :: pp
  REAL(DFP), INTENT(IN) :: p0
  REAL(DFP), INTENT(IN) :: q0
  REAL(DFP), INTENT(IN) :: s0(6)
  REAL(DFP), INTENT(OUT) :: ee(6)

  REAL(DFP) :: u, pe, mu, es, h, dh, desdu, beta, n(6), ns0
  INTEGER(I4B) :: it

  beta = 1.5_DFP * pp%alphaHyper / pp%kappaStar
  u = LOG(p0 / pp%pRef)
  it_loop: DO it = 1, 100
    pe = pp%pRef * EXP(u)
    mu = pp%G0 + pp%alphaHyper * pe
    es = q0 / (math%three * mu)
    h = pe * (math%one + beta * es**2) - p0
    IF (ABS(h) .LE. 1.0D-14 * p0) EXIT it_loop
    desdu = -q0 * pp%alphaHyper * pe / (math%three * mu**2)
    dh = pe * (math%one + beta * es**2) + math%two * pe * beta * es * desdu
    u = u - h / dh
  END DO it_loop

  ns0 = VoigtStressNorm(s0)
  n = math%zero
  IF (ns0 .GT. math%zero) n = s0 / ns0
  ! e = sqrt(3/2) eps_s n (tensor components), eps_v = kappa* u
  ee = TensorToEng(math%sqrt_three_by_two * es * n)
  ee(1:3) = ee(1:3) - pp%kappaStar * u / math%three
END SUBROUTINE HyperInitialStrain

END SUBMODULE UpdateMethods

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

SUBMODULE(LCVStfemAlgorithm2_Class) Methods
USE ApproxUtility, ONLY: OPERATOR(.approxeq.)
USE BaseType, ONLY: QuadraturePoint_
USE Display_Method, ONLY: Display
USE ElemshapeData_Method, ONLY: Elemsd_Set => Set
USE FEFactoryUtility, ONLY: OneDimFEFactory
USE Lapack_Method, ONLY: GetInvMat
USE ProductUtility, ONLY: OuterProd_
USE QuadraturePoint_Method, ONLY: QuadPoint_Initiate => Initiate
USE ReallocateUtility, ONLY: Reallocate
USE StringUtility, ONLY: UpperCase

#ifdef DEBUG_VER
USE Display_Method, ONLY: ToString
#endif

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "LCVStfemAlgorithm2_Class@Methods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                    Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: nnt, nips, ii

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (PRESENT(alpha)) obj%alpha = alpha

#ifdef DEBUG_VER
isok = (obj%alpha .GE. math%zero) .AND. (obj%alpha .LE. math%one)
IF (.NOT. isok) THEN
  obj%isInit = math%no
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    '[CONFIG ERROR] :: alpha = '//ToString(obj%alpha)// &
                    ' is not in [0, 1]')
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF

isok = PRESENT(fe) .OR. (obj%alpha .APPROXEQ. math%one)
IF (.NOT. isok) THEN
  obj%isInit = math%no
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    '[CONFIG ERROR] :: fe is needed when alpha = '// &
                    ToString(obj%alpha)//' is not 1')
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

! scalingOpt, nrow, ncol, dt, the arrays, kt, mt and their inverses
CALL obj%AbstractStfemAlgorithm2_%Initiate( &
  elemsd=elemsd, facetElemsd=facetElemsd, scalingOpt=scalingOpt)

#ifdef DEBUG_VER
IF (.NOT. obj%IsInitiated()) THEN
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

nnt = obj%nrow
nips = elemsd%nips

CALL Reallocate(obj%at, nips)
CALL Reallocate(obj%tat, nnt)
CALL Reallocate(obj%bt, nnt, nips)
CALL Reallocate(obj%bt_left, nnt)
CALL Reallocate(obj%bt_right, nnt)
CALL Reallocate(obj%wmt, nnt, nnt)
CALL Reallocate(obj%st, nnt, nnt)

! wmt = (mt_inv kt)^T
obj%wmt = TRANSPOSE(MATMUL(obj%mt_inv, obj%kt))

CALL GetAt(obj=obj, elemsd=elemsd, facetElemsd=facetElemsd)

IF (obj%alpha .APPROXEQ. math%one) THEN
  CALL GetBt(obj=obj, elemsd=elemsd, facetElemsd=facetElemsd)
ELSE
  CALL GetBt(obj=obj, elemsd=elemsd, facetElemsd=facetElemsd, fe=fe)
END IF

CALL GetSt(obj=obj, elemsd=elemsd)

CALL GetScaledCoeffs(obj=obj, facetElemsd=facetElemsd)

CALL GetUpdateCoeffs(obj=obj, facetElemsd=facetElemsd)

! u(t_q) = at(q) u0 + bt(:, q) . sol, v(t_q) = T_q . sol
obj%disQP = math%zero
obj%disQP(1, 1:nips) = obj%at(1:nips)
obj%disQP(4:nnt + 3, 1:nips) = obj%bt(1:nnt, 1:nips)
obj%velQP = math%zero
obj%velQP(4:nnt + 3, 1:nips) = elemsd%N(1:nnt, 1:nips)
CALL obj%SetTestQP(elemsd=elemsd)

! vNodal = sol; uNodal is the L2 projection of u onto T:
! kt_inv (tat u0 + st sol). For alpha = 1 it is mt_inv (Tn u0 + kt sol)
obj%stvel_sol = math%zero
DO ii = 1, nnt
  obj%stvel_sol(ii, ii) = math%one
END DO
obj%stvel_u0 = math%zero
obj%stdisp_sol = MATMUL(obj%kt_inv, obj%st)
obj%stdisp_u0 = MATMUL(obj%kt_inv, obj%tat)

! interpolated nodal displacement; for alpha = 1 u is in the span of T.
! Without fe (an input error for alpha /= 1, checked in debug builds)
! the projection is used.
CALL Reallocate(obj%stdispInterp_u0, nnt)
CALL Reallocate(obj%stdispInterp_sol, nnt, nnt)
IF ((obj%alpha .APPROXEQ. math%one) .OR. (.NOT. PRESENT(fe))) THEN
  obj%stdispInterp_u0 = obj%stdisp_u0
  obj%stdispInterp_sol = obj%stdisp_sol
ELSE
  CALL GetInterpCoeffs(obj=obj, facetElemsd=facetElemsd, fe=fe)
END IF

CALL obj%MakeZeros()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Initiate

!----------------------------------------------------------------------------
!                                                                       GetAt
!----------------------------------------------------------------------------

! at = T . mt_inv Tn at the quadrature points and at the ends,
! tat = INT T at dt. Call it after wmt.
SUBROUTINE GetAt(obj, elemsd, facetElemsd)
  CLASS(LCVStfemAlgorithm2_), INTENT(INOUT) :: obj
  TYPE(ElemShapeData_), INTENT(IN) :: elemsd, facetElemsd

  REAL(DFP) :: temp(obj%nrow), areal
  INTEGER(I4B) :: nnt, ii

  nnt = obj%nrow
  temp = MATMUL(obj%mt_inv, facetElemsd%N(1:nnt, 1))

  obj%at_left = DOT_PRODUCT(facetElemsd%N(1:nnt, 1), temp)
  obj%at_right = DOT_PRODUCT(facetElemsd%N(1:nnt, 2), temp)

  obj%tat = math%zero
  DO ii = 1, elemsd%nips
    obj%at(ii) = DOT_PRODUCT(elemsd%N(1:nnt, ii), temp)
    areal = obj%at(ii) * elemsd%ws(ii) * elemsd%thickness(ii) * &
            elemsd%js(ii)
    obj%tat = obj%tat + elemsd%N(1:nnt, ii) * areal
  END DO
END SUBROUTINE GetAt

!----------------------------------------------------------------------------
!                                                             GetInterpCoeffs
!----------------------------------------------------------------------------

! stdispInterp_sol = V^{-1} bt(xi)^T with V(k, j) = T_j(xi_k), and
! stdispInterp_u0 = V^{-1} at(xi) = mt_inv Tn. The points xi are the
! interpolation points of a Lagrange element, else nnt equidistant
! points in [-1, 1]. Call it after wmt, at and bt, with the fe given to
! Initiate.
SUBROUTINE GetInterpCoeffs(obj, facetElemsd, fe)
  CLASS(LCVStfemAlgorithm2_), INTENT(INOUT) :: obj
  TYPE(ElemShapeData_), INTENT(IN) :: facetElemsd
  CLASS(AbstractOneDimFE_), INTENT(INOUT) :: fe

  INTEGER(I4B) :: nnt, ii, nrow, ncol
  REAL(DFP) :: xi(obj%nrow), bmat(obj%nrow, obj%nrow), &
               vmat(obj%nrow, obj%nrow), vinv(obj%nrow, obj%nrow)
  REAL(DFP), ALLOCATABLE :: xij(:, :), points(:, :)
  TYPE(QuadraturePoint_) :: quad
  TYPE(ElemShapeData_) :: refElemsd
  CHARACTER(:), ALLOCATABLE :: baseInterpolation

  nnt = obj%nrow

  ! points
  baseInterpolation = UpperCase(fe%GetBaseInterpolation())
  ncol = 0
  IF (INDEX(baseInterpolation, "LAGRANGE") .GT. 0) THEN
    ALLOCATE (xij(3, nnt))
    CALL fe%GetInterpolationPoints(xij=xij, nrow=nrow, ncol=ncol)
  END IF
  IF (ncol .EQ. nnt) THEN
    xi = xij(1, 1:nnt)
  ELSE
    DO ii = 1, nnt
      xi(ii) = -math%one + 2.0_DFP * REAL(ii - 1, DFP) / REAL(nnt - 1, DFP)
    END DO
  END IF

  ! V(k, j) = T_j(xi_k)
  ALLOCATE (points(2, nnt))
  points(1, 1:nnt) = xi
  points(2, 1:nnt) = math%one
  CALL QuadPoint_Initiate(obj=quad, points=points)
  CALL fe%GetLocalElemShapeData(refElemsd, quad)
  vmat = TRANSPOSE(refElemsd%N(1:nnt, 1:nnt))
  CALL GetInvMat(A=vmat, invA=vinv)

  ! bmat(:, k) = bt at xi_k
  CALL obj%GetBt_(fe=fe, xi=xi, ans=bmat, nrow=nrow, ncol=ncol)
  obj%stdispInterp_sol = MATMUL(vinv, TRANSPOSE(bmat))

  ! at(t) = T(t) . mt_inv Tn is in the span of T, so its interpolant is
  ! mt_inv Tn itself
  obj%stdispInterp_u0 = MATMUL(obj%mt_inv, facetElemsd%N(1:nnt, 1))
END SUBROUTINE GetInterpCoeffs

!----------------------------------------------------------------------------
!                                                                       GetBt
!----------------------------------------------------------------------------

! bt = alpha wmt T + (1 - alpha) INT_{tn}^{t} T dt at the quadrature
! points of elemsd, and bt_left, bt_right at the ends. The integral is
! computed with the quadrature of fe, mapped to [tn, t_q]. fe is needed
! only when alpha is not 1.
SUBROUTINE GetBt(obj, elemsd, facetElemsd, fe)
  CLASS(LCVStfemAlgorithm2_), INTENT(INOUT) :: obj
  TYPE(ElemShapeData_), INTENT(IN) :: elemsd, facetElemsd
  CLASS(AbstractOneDimFE_), OPTIONAL, INTENT(INOUT) :: fe

  INTEGER(I4B) :: nnt, nips, ii, jj, kk, quadOrder, subsetNipt
  REAL(DFP) :: subsetRefTime(1, 2), scale, t1, t2
  REAL(DFP), ALLOCATABLE :: intBt(:, :), quadPoints(:, :), &
                            linearN(:, :), linearDNdXi(:, :, :)
  TYPE(ElemShapeData_) :: linearElemsd, subsetElemsd
  TYPE(QuadraturePoint_) :: subsetQuad
  CLASS(AbstractOneDimFE_), POINTER :: subfe
  CHARACTER(:), ALLOCATABLE :: baseInterpolation
  REAL(DFP) :: intT(obj%nrow)

  nnt = obj%nrow
  nips = elemsd%nips

  ! the integral part is zero at tn and INT T dt over the slab at tn+1.
  ! The row sums of kt give INT T dt only if the T sum to 1 (Lagrange),
  ! so the integral is computed with the quadrature of elemsd.
  intT = math%zero
  DO ii = 1, nips
    intT = intT + elemsd%N(1:nnt, ii) * elemsd%ws(ii) * elemsd%js(ii) &
           * elemsd%thickness(ii)
  END DO
  obj%bt_left = obj%alpha * MATMUL(obj%wmt, facetElemsd%N(1:nnt, 1))
  obj%bt_right = obj%alpha * MATMUL(obj%wmt, facetElemsd%N(1:nnt, 2)) &
                 + (math%one - obj%alpha) * intT

  obj%bt = obj%alpha * MATMUL(obj%wmt, elemsd%N(1:nnt, 1:nips))

  IF (.NOT. PRESENT(fe)) RETURN

  ALLOCATE (intBt(nnt, nips))
  intBt = math%zero

  baseInterpolation = fe%GetBaseInterpolation()
  subfe => OneDimFEFactory(baseInterpolation=baseInterpolation)

  CALL subfe%Copy(fe)
  CALL subfe%GetParam(quadratureOrder=quadOrder)
  CALL subfe%SetOrder(1)
  CALL subfe%SetQuadratureOrder(quadOrder)

  CALL subfe%GetQuadraturePoints(subsetQuad)
  CALL subfe%GetLocalElemShapeData(linearElemsd, subsetQuad)

  ! copies, because Set must not get components of linearElemsd as
  ! arguments while it changes linearElemsd
  linearN = linearElemsd%N
  linearDNdXi = linearElemsd%dNdXi

  subsetRefTime(1, 1) = -math%one
  quadPoints = subsetQuad%points
  subsetNipt = SIZE(quadPoints, 2)

  t1 = facetElemsd%coord(1, 1)
  t2 = facetElemsd%coord(1, 2)

  DO ii = 1, nips
    ! time of the quadrature point of elemsd, mapped to [-1, 1]
    subsetRefTime(1, 2) = math%two * (elemsd%coord(1, ii) - t1) &
                          / (t2 - t1) - math%one

    CALL Elemsd_Set(obj=linearElemsd, val=subsetRefTime, N=linearN, &
                    dNdXi=linearDNdXi)
    quadPoints(1, 1:subsetNipt) = linearElemsd%coord(1, 1:subsetNipt)
    CALL QuadPoint_Initiate(obj=subsetQuad, &
                            points=quadPoints(:, 1:subsetNipt))

    CALL fe%GetLocalElemShapeData(subsetElemsd, subsetQuad)

    ! linearElemsd%js(1) = (1 + xi_ii) / 2, Jacobian of the map
    ! from [-1, 1] to [-1, xi_ii]
    DO jj = 1, nnt
      DO kk = 1, subsetNipt
        scale = subsetElemsd%ws(kk) * elemsd%js(1) * linearElemsd%js(1)
        intBt(jj, ii) = intBt(jj, ii) + scale * subsetElemsd%N(jj, kk)
      END DO
    END DO
  END DO

  obj%bt = obj%bt + (math%one - obj%alpha) * intBt

  ! subfe is allocated by OneDimFEFactory
  CALL subfe%DEALLOCATE()
  DEALLOCATE (subfe)
  subfe => NULL()
END SUBROUTINE GetBt

!----------------------------------------------------------------------------
!                                                                       GetSt
!----------------------------------------------------------------------------

! st = INT T bt^T dt. Call it after GetBt.
SUBROUTINE GetSt(obj, elemsd)
  CLASS(LCVStfemAlgorithm2_), INTENT(INOUT) :: obj
  TYPE(ElemShapeData_), INTENT(IN) :: elemsd

  INTEGER(I4B) :: nnt, ips, ii, jj
  REAL(DFP) :: scale

  nnt = obj%nrow
  obj%st = math%zero
  DO ips = 1, elemsd%nips
    scale = elemsd%ws(ips) * elemsd%thickness(ips) * elemsd%js(ips)
    CALL OuterProd_(a=elemsd%N(1:nnt, ips), b=obj%bt(1:nnt, ips), &
                    ans=obj%st, nrow=ii, ncol=jj, anscoeff=math%one, &
                    scale=scale)
  END DO
END SUBROUTINE GetSt

!----------------------------------------------------------------------------
!                                                             GetScaledCoeffs
!----------------------------------------------------------------------------

! forceCoeff, the matrix coefficients and the right hand side for
! scalingOpt, see the table of LCVStfemAlgorithm2_
SUBROUTINE GetScaledCoeffs(obj, facetElemsd)
  CLASS(LCVStfemAlgorithm2_), INTENT(INOUT) :: obj
  TYPE(ElemShapeData_), INTENT(IN) :: facetElemsd

  INTEGER(I4B) :: nnt, ii

  nnt = obj%nrow

  SELECT CASE (obj%scalingOpt)
  CASE ("I")
    obj%forceCoeff = math%zero
    DO ii = 1, nnt
      obj%forceCoeff(ii, ii) = math%one
    END DO
  CASE ("K")
    CALL GetInvMat(A=obj%st, invA=obj%forceCoeff)
  CASE DEFAULT
    ! "M"
    obj%forceCoeff = obj%mt_inv
  END SELECT

  obj%massMatCoeff = MATMUL(obj%forceCoeff, obj%mt)
  obj%dampMatCoeff = MATMUL(obj%forceCoeff, obj%kt)
  obj%stiffMatCoeff = MATMUL(obj%forceCoeff, obj%st)

  ! exact identities, without round-off
  SELECT CASE (obj%scalingOpt)
  CASE ("K")
    obj%stiffMatCoeff = math%zero
    DO ii = 1, nnt
      obj%stiffMatCoeff(ii, ii) = math%one
    END DO
  CASE ("M")
    obj%massMatCoeff = math%zero
    DO ii = 1, nnt
      obj%massMatCoeff(ii, ii) = math%one
    END DO
    obj%mt_inv_kt = obj%dampMatCoeff
  CASE DEFAULT
    ! "I": no identity
  END SELECT

  ! M v0 and K u0; the other terms are zero
  obj%rhs_m_v1 = MATMUL(obj%forceCoeff, facetElemsd%N(1:nnt, 1))
  obj%rhs_k_u1 = math%minus_one * MATMUL(obj%forceCoeff, obj%tat)
  obj%rhs_m_u1 = math%zero
  obj%rhs_c_u1 = math%zero
  obj%rhs_c_v1 = math%zero
  obj%rhs_k_v1 = math%zero
END SUBROUTINE GetScaledCoeffs

!----------------------------------------------------------------------------
!                                                             GetUpdateCoeffs
!----------------------------------------------------------------------------

! dis, vel, acc, jumpDis, jumpVel and initialGuess. They do not depend
! on scalingOpt.
SUBROUTINE GetUpdateCoeffs(obj, facetElemsd)
  CLASS(LCVStfemAlgorithm2_), INTENT(INOUT) :: obj
  TYPE(ElemShapeData_), INTENT(IN) :: facetElemsd

  INTEGER(I4B) :: nnt

  nnt = obj%nrow

  obj%dis = math%zero
  obj%vel = math%zero
  obj%acc = math%zero
  obj%jumpDis = math%zero
  obj%jumpVel = math%zero
  obj%initialGuess = math%zero

  obj%dis(1) = obj%at_right
  obj%dis(4:nnt + 3) = obj%bt_right
  obj%vel(4:nnt + 3) = facetElemsd%N(1:nnt, 2)
  obj%acc(4:nnt + 3) = facetElemsd%dNdXt(1:nnt, 1, 2)
  obj%jumpDis(1) = obj%at_left - math%one
  obj%jumpDis(4:nnt + 3) = obj%bt_left
  obj%jumpVel(2) = math%minus_one
  obj%jumpVel(4:nnt + 3) = facetElemsd%N(1:nnt, 1)
  ! the guess of every nodal velocity is v0
  obj%initialGuess(2) = math%one
END SUBROUTINE GetUpdateCoeffs

!----------------------------------------------------------------------------
!                                                                      GetBt_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetBt_
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetBt_()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: ii, nq
REAL(DFP) :: half
REAL(DFP), ALLOCATABLE :: points(:, :), subPoints(:, :)
TYPE(QuadraturePoint_) :: quad
TYPE(ElemShapeData_) :: refElemsd

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
CALL AssertError1(obj%isInit, myName, &
                  'the object is not initiated, call Initiate first')
isok = (SIZE(ans, 1) .GE. obj%nrow) .AND. (SIZE(ans, 2) .GE. SIZE(xi))
CALL AssertError1(isok, myName, &
                  'ans needs at least nrow rows and SIZE(xi) columns')
isok = ALL(ABS(xi) .LE. math%one + 1.0E-10_DFP)
CALL AssertError1(isok, myName, 'xi must be in [-1, 1]')
#endif

nrow = obj%nrow
ncol = SIZE(xi)

! shape functions at xi
ALLOCATE (points(2, ncol))
points(1, 1:ncol) = xi(1:ncol)
points(2, 1:ncol) = math%one
CALL QuadPoint_Initiate(obj=quad, points=points)
CALL fe%GetLocalElemShapeData(refElemsd, quad)

ans(1:nrow, 1:ncol) = obj%alpha * MATMUL(obj%wmt(1:nrow, 1:nrow), &
                                         refElemsd%N(1:nrow, 1:ncol))

IF (.NOT. (obj%alpha .APPROXEQ. math%one)) THEN
  ! quadrature of fe, mapped from [-1, 1] to [-1, xi(ii)]
  CALL fe%GetQuadraturePoints(quad)
  points = quad%points
  nq = SIZE(points, 2)
  ALLOCATE (subPoints(2, nq))

  DO ii = 1, ncol
    half = math%half * (math%one + xi(ii))
    subPoints(1, 1:nq) = -math%one + half * (math%one + points(1, 1:nq))
    subPoints(2, 1:nq) = half * points(2, 1:nq)
    CALL QuadPoint_Initiate(obj=quad, points=subPoints)
    CALL fe%GetLocalElemShapeData(refElemsd, quad)
    ! dt/2 maps reference time to global time
    ans(1:nrow, ii) = ans(1:nrow, ii) + (math%one - obj%alpha) &
                      * math%half * obj%dt &
                      * MATMUL(refElemsd%N(1:nrow, 1:nq), subPoints(2, 1:nq))
  END DO
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetBt_

!----------------------------------------------------------------------------
!                                                                  Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Deallocate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Deallocate()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%AbstractStfemAlgorithm2_%DEALLOCATE()

obj%alpha = math%one
obj%at_left = math%zero
obj%at_right = math%zero
IF (ALLOCATED(obj%at)) DEALLOCATE (obj%at)
IF (ALLOCATED(obj%tat)) DEALLOCATE (obj%tat)
IF (ALLOCATED(obj%bt)) DEALLOCATE (obj%bt)
IF (ALLOCATED(obj%bt_left)) DEALLOCATE (obj%bt_left)
IF (ALLOCATED(obj%bt_right)) DEALLOCATE (obj%bt_right)
IF (ALLOCATED(obj%wmt)) DEALLOCATE (obj%wmt)
IF (ALLOCATED(obj%st)) DEALLOCATE (obj%st)
IF (ALLOCATED(obj%stdispInterp_u0)) DEALLOCATE (obj%stdispInterp_u0)
IF (ALLOCATED(obj%stdispInterp_sol)) DEALLOCATE (obj%stdispInterp_sol)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Deallocate

!----------------------------------------------------------------------------
!                                                                     Display
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Display
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Display()"
#endif

INTEGER(I4B) :: nnt

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%AbstractStfemAlgorithm2_%Display(msg=msg, unitno=unitno)
CALL Display(obj%alpha, "alpha: ", unitno=unitno)

IF (obj%isInit) THEN
  nnt = obj%nrow
  CALL Display(obj%at_left, "at_left: ", unitno=unitno)
  CALL Display(obj%at_right, "at_right: ", unitno=unitno)
  CALL Display(obj%bt_left(1:nnt), "bt_left: ", unitno=unitno)
  CALL Display(obj%bt_right(1:nnt), "bt_right: ", unitno=unitno)
  CALL Display(obj%st(1:nnt, 1:nnt), "st: ", unitno=unitno)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Display

!----------------------------------------------------------------------------
!                                                             Include errors
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE Methods

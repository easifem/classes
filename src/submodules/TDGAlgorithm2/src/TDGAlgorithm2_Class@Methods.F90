! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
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

SUBMODULE(TDGAlgorithm2_Class) Methods
USE ApproxUtility, ONLY: OPERATOR(.approxeq.)
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: elemOpt => TypeElemNameOpt
USE BaseType, ONLY: quadOpt => TypeQuadratureOpt
USE Display_Method, ONLY: Display
USE ElemshapeData_Method, ONLY: LagrangeElemShapeData
USE ElemshapeData_Method, ONLY: Elemsd_Allocate => ALLOCATE
USE ElemshapeData_Method, ONLY: HierarchicalElemShapeData
USE ElemshapeData_Method, ONLY: Elemsd_Set => Set
USE ElemshapeData_Method, ONLY: Elemsd_Initiate => Initiate
USE ElemshapeData_Method, ONLY: OrthogonalElemShapeData
USE FEFactoryUtility, ONLY: OneDimFEFactory
USE InputUtility, ONLY: Input
USE Lapack_Method, ONLY: GetInvMat
USE MassMatrix_Method, ONLY: MassMatrix_
USE ProductUtility, ONLY: OuterProd_
USE QuadraturePoint_Method, ONLY: GetPoints
USE QuadraturePoint_Method, ONLY: GetQuadratureWeights_
USE QuadraturePoint_Method, ONLY: GetTotalQuadraturePoints
USE QuadraturePoint_Method, ONLY: QuadPoint_Initiate => Initiate
USE QuadraturePoint_Method, ONLY: QuadPoint_Set => Set
USE QuadraturePoint_Method, ONLY: Quad_Size => SIZE
USE QuadraturePoint_Method, ONLY: Quad_Display => Display
USE ReallocateUtility, ONLY: Reallocate
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "TDGAlgorithm2_Class()"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                 IsInitiated
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsInitiated
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_IsInitiated()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = obj%isInit

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_IsInitiated

!----------------------------------------------------------------------------
!                                                                    Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate()"
#endif

INTEGER(I4B) :: i1

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%isInit = math%yes

obj%nrow = elemsd%nns
obj%ncol = obj%nrow
CALL obj%AllocateData(nnt=obj%nrow, nips=elemsd%nips)

IF (PRESENT(alpha)) THEN
  obj%alpha = alpha
END IF

CALL GetCt(obj, elemsd)

CALL GetMt(obj, elemsd, facetElemsd)

CALL GetWt(obj)

CALL GetAt(obj, elemsd, facetElemsd)

CALL GetBt(obj, elemsd, facetElemsd, fe)

CALL GetKt(obj, elemsd)

obj%dis(1) = obj%at_right

obj%jumpDis(1) = obj%at_left - math%one

obj%jumpVel(2) = math%minus_one

! the guess of every nodal velocity is v0
obj%initialGuess(2) = math%one

DO i1 = 1, obj%nrow
  obj%dis(i1 + 3) = obj%bt_right(i1)
  obj%jumpDis(i1 + 3) = obj%bt_left(i1)
  obj%vel(i1 + 3) = facetElemsd%N(i1, 2)
  obj%jumpVel(i1 + 3) = facetElemsd%N(i1, 1)
  obj%acc(i1 + 3) = facetElemsd%dNdXt(i1, 1, 2)
  obj%rhs_m_v1(i1) = facetElemsd%N(i1, 1)
  obj%rhs_k_u1(i1) = -obj%tat(i1)
  ! minus sign
END DO

CALL obj%MakeZeros()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Initiate

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Getting Kt, coefficients for the stiffness matrix
! This should be called after GetBt

SUBROUTINE GetKt(obj, elemsd)
  CLASS(TDGAlgorithm2_), INTENT(INOUT) :: obj
  TYPE(ElemShapeData_), INTENT(IN) :: elemsd

  INTEGER(I4B) :: nrow, ncol, ips, ii, jj
  REAL(DFP) :: scale

  nrow = obj%nrow
  ncol = nrow
  obj%kt(1:nrow, 1:ncol) = math%zero

  DO ips = 1, elemsd%nips

    scale = elemsd%ws(ips) * elemsd%thickness(ips) * elemsd%js(ips)

    CALL OuterProd_(a=elemsd%N(1:nrow, ips), &
                    b=obj%bt(1:ncol, ips), &
                    ans=obj%kt, nrow=ii, ncol=jj, &
                    anscoeff=math%one, scale=scale)

  END DO

END SUBROUTINE GetKt

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Getting Ct, coefficients for the damping matrix

SUBROUTINE GetCt(obj, elemsd)
  CLASS(TDGAlgorithm2_), INTENT(INOUT) :: obj
  TYPE(ElemShapeData_), INTENT(IN) :: elemsd

  CALL MassMatrix_(test=elemsd, trial=elemsd, ans=obj%ct, nrow=obj%nrow, &
                   ncol=obj%ncol)

END SUBROUTINE GetCt

!----------------------------------------------------------------------------
!                                                                       GetMt
!----------------------------------------------------------------------------

! Getting Mt, coefficients for the mass matrix (not temporal mass matrix)

SUBROUTINE GetMt(obj, elemsd, facetElemsd)
  CLASS(TDGAlgorithm2_), INTENT(INOUT) :: obj
  TYPE(ElemShapeData_), INTENT(IN) :: elemsd, facetElemsd

  INTEGER(I4B) :: i1, i2

  CALL MassMatrix_(N=elemsd%N, M=elemsd%dNdXt(:, 1, :), &
                   js=elemsd%js, ws=elemsd%ws, thickness=elemsd%thickness, &
                   nips=elemsd%nips, nns1=elemsd%nns, nns2=elemsd%nns, &
                   ans=obj%mt, nrow=obj%nrow, ncol=obj%ncol)

  ! jump contribution
  CALL OuterProd_(a=facetElemsd%N(1:obj%nrow, 1), &
                  b=facetElemsd%N(1:obj%nrow, 1), &
                  ans=obj%mt, nrow=i1, ncol=i2, scale=math%one, &
                  anscoeff=math%one)

END SUBROUTINE GetMt

!----------------------------------------------------------------------------
!                                                                GetWt
!----------------------------------------------------------------------------

! Getting Wt and Wmt. This should be called after GetMt

SUBROUTINE GetWt(obj)
  CLASS(TDGAlgorithm2_), INTENT(INOUT) :: obj

  INTEGER(I4B) :: nrow, ncol

  nrow = obj%nrow
  ncol = obj%ncol

  obj%wt(1:nrow, 1:ncol) = obj%mt(1:nrow, 1:ncol)  ! temp mass + jump contri
  CALL GetInvMat(obj%wt(1:nrow, 1:ncol))

  obj%wmt(1:nrow, 1:ncol) = &
    MATMUL(obj%wt(1:nrow, 1:ncol), obj%ct(1:nrow, 1:ncol))

  obj%wmt(1:nrow, 1:ncol) = TRANSPOSE(obj%wmt(1:nrow, 1:ncol))

END SUBROUTINE GetWt

!----------------------------------------------------------------------------
!                                                               GetAt
!----------------------------------------------------------------------------

! Getting At
! This should be called after GetWt

SUBROUTINE GetAt(obj, elemsd, facetElemsd)
  CLASS(TDGAlgorithm2_), INTENT(INOUT) :: obj
  TYPE(ElemShapeData_), INTENT(IN) :: elemsd, facetElemsd
  REAL(DFP) :: temp(obj%nrow), areal
  INTEGER(I4B) :: nrow, ncol, tsize, ii

  nrow = obj%nrow
  ncol = obj%ncol

  tsize = elemsd%nips

  temp(1:nrow) = &
    MATMUL(obj%wt(1:nrow, 1:ncol), facetElemsd%N(1:ncol, 1))

  obj%tat(1:nrow) = math%zero

  obj%at_right = DOT_PRODUCT(facetElemsd%N(1:nrow, 2), temp(1:nrow))
  obj%at_left = DOT_PRODUCT(facetElemsd%N(1:nrow, 1), temp(1:nrow))

  DO ii = 1, tsize
    obj%at(ii) = DOT_PRODUCT(elemsd%N(1:nrow, ii), temp(1:nrow))
    areal = obj%at(ii) * elemsd%ws(ii) * elemsd%thickness(ii) * elemsd%js(ii)
    obj%tat(1:nrow) = obj%tat(1:nrow) + elemsd%N(1:nrow, ii) * areal
  END DO

END SUBROUTINE GetAt

!----------------------------------------------------------------------------
!                                                                 GetBt
!----------------------------------------------------------------------------

! Getting Bt
! This should be called after GetWt
! The quadrature points are those of elemsd. They can differ from the
! quadrature points of fe. facetElemsd gives the start and the end time.

SUBROUTINE GetBt(obj, elemsd, facetElemsd, fe)
  CLASS(TDGAlgorithm2_), INTENT(INOUT) :: obj
  TYPE(ElemShapeData_), INTENT(IN) :: elemsd, facetElemsd
  CLASS(AbstractOneDimFE_), INTENT(INOUT) :: fe

  INTEGER(I4B) :: nrow, ncol, ii, jj, kk, quadOrder, subsetNipt
  REAL(DFP) :: tmpBt(obj%nrow, elemsd%nips), subsetRefTime(1, 2), &
               scale, t1, t2
  REAL(DFP), ALLOCATABLE :: subsetWs(:), linearN(:, :), &
                            linearDNdXi(:, :, :)
  TYPE(ElemShapeData_) :: linearElemsd, subsetElemsd
  TYPE(QuadraturePoint_) :: subsetQuad
  CLASS(AbstractOneDimFE_), POINTER :: subfe
  CHARACTER(:), ALLOCATABLE :: baseInterpolation

  nrow = obj%nrow
  ncol = elemsd%nips

  obj%bt_right(1:nrow) = MATMUL(obj%wmt(1:nrow, 1:nrow), &
                                facetElemsd%N(1:nrow, 2))

  obj%bt_left(1:nrow) = MATMUL(obj%wmt(1:nrow, 1:nrow), &
                               facetElemsd%N(1:nrow, 1))

  ! BT for uvst
  obj%bt(1:nrow, 1:ncol) = MATMUL(obj%wmt(1:nrow, 1:nrow), &
                                  elemsd%N(1:nrow, 1:ncol))

  obj%bt(1:nrow, 1:ncol) = obj%alpha * obj%bt(1:nrow, 1:ncol)

  IF (obj%alpha .APPROXEQ. math%one) RETURN

  ! BT for vst
  tmpBt(1:nrow, 1:ncol) = obj%bt(1:nrow, 1:ncol)

  obj%bt(1:nrow, 1:ncol) = math%zero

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
  subsetNipt = GetTotalQuadraturePoints(obj=subsetQuad)
  ALLOCATE (subsetWs(subsetNipt))
  CALL GetQuadratureWeights_(obj=subsetQuad, weights=subsetWs, &
                             tsize=subsetNipt)

  t1 = facetElemsd%coord(1, 1)
  t2 = facetElemsd%coord(1, 2)

  DO ii = 1, ncol

    ! time of the quadrature point of elemsd, mapped to [-1, 1]
    subsetRefTime(1, 2) = math%two * (elemsd%coord(1, ii) - t1) &
                          / (t2 - t1) - math%one

    CALL Elemsd_Set(obj=linearElemsd, val=subsetRefTime, N=linearN, &
                    dNdXi=linearDNdXi)
    CALL QuadPoint_Set(obj=subsetQuad, &
                       points=linearElemsd%coord(1:1, 1:subsetNipt), &
                       weights=subsetWs)

    CALL fe%GetLocalElemShapeData(subsetElemsd, subsetQuad)

    ! linearElemsd%js(1) = (1 + xi_ii) / 2, Jacobian of the map
    ! from [-1, 1] to [-1, xi_ii]
    DO jj = 1, nrow
      DO kk = 1, subsetNipt
        scale = subsetElemsd%ws(kk) * elemsd%js(1) * linearElemsd%js(1)
        obj%bt(jj, ii) = obj%bt(jj, ii) + &
                         scale * subsetElemsd%N(jj, kk)
      END DO
    END DO

  END DO

  obj%bt(1:nrow, 1:ncol) = tmpBt(1:nrow, 1:ncol) + &
                           (1.0_DFP - obj%alpha) * obj%bt(1:nrow, 1:ncol)

  ! subfe is allocated by OneDimFEFactory
  CALL subfe%DEALLOCATE()
  DEALLOCATE (subfe)
  subfe => NULL()

END SUBROUTINE GetBt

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
REAL(DFP), ALLOCATABLE :: points(:, :), x0(:, :), ws0(:)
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
  nq = GetTotalQuadraturePoints(obj=quad)
  ALLOCATE (x0(1, nq), ws0(nq))
  x0 = GetPoints(quad)
  CALL GetQuadratureWeights_(obj=quad, weights=ws0, tsize=nq)

  DO ii = 1, ncol
    half = math%half * (math%one + xi(ii))
    CALL QuadPoint_Set(obj=quad, weights=half * ws0, &
                       points=-math%one + half * (math%one + x0))
    CALL fe%GetLocalElemShapeData(refElemsd, quad)
    ! dt/2 maps reference time to global time
    ans(1:nrow, ii) = ans(1:nrow, ii) + (math%one - obj%alpha) &
                      * math%half * dt &
                      * MATMUL(refElemsd%N(1:nrow, 1:nq), half * ws0)
  END DO
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetBt_

!----------------------------------------------------------------------------
!                                                               AllocateData
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_AllocateData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_AllocateData()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL Reallocate(obj%initialGuess, nnt + 3)
CALL Reallocate(obj%jumpDis, nnt + 3)
CALL Reallocate(obj%jumpVel, nnt + 3)
CALL Reallocate(obj%dis, nnt + 3)
CALL Reallocate(obj%vel, nnt + 3)
CALL Reallocate(obj%acc, nnt + 3)

CALL Reallocate(obj%initialGuess_zero, nnt + 3)
CALL Reallocate(obj%jumpDis_zero, nnt + 3)
CALL Reallocate(obj%jumpVel_zero, nnt + 3)
CALL Reallocate(obj%dis_zero, nnt + 3)
CALL Reallocate(obj%vel_zero, nnt + 3)
CALL Reallocate(obj%acc_zero, nnt + 3)

CALL Reallocate(obj%mt, nnt, nnt)
CALL Reallocate(obj%ct, nnt, nnt)
CALL Reallocate(obj%kt, nnt, nnt)
CALL Reallocate(obj%wt, nnt, nnt)
CALL Reallocate(obj%wmt, nnt, nnt)
CALL Reallocate(obj%bt, nnt, nips)

CALL Reallocate(obj%bt_left, nnt)
CALL Reallocate(obj%bt_right, nnt)
CALL Reallocate(obj%at, nips)
CALL Reallocate(obj%tat, nnt)
obj%at_left = math%zero
obj%at_right = math%zero

CALL Reallocate(obj%rhs_m_u1, nnt)
CALL Reallocate(obj%rhs_m_v1, nnt)
CALL Reallocate(obj%rhs_m_a1, nnt)
CALL Reallocate(obj%rhs_k_u1, nnt)
CALL Reallocate(obj%rhs_k_v1, nnt)
CALL Reallocate(obj%rhs_k_a1, nnt)
CALL Reallocate(obj%rhs_c_u1, nnt)
CALL Reallocate(obj%rhs_c_v1, nnt)
CALL Reallocate(obj%rhs_c_a1, nnt)

CALL Reallocate(obj%rhs_m_u1_zero, nnt)
CALL Reallocate(obj%rhs_m_v1_zero, nnt)
CALL Reallocate(obj%rhs_m_a1_zero, nnt)
CALL Reallocate(obj%rhs_k_u1_zero, nnt)
CALL Reallocate(obj%rhs_k_v1_zero, nnt)
CALL Reallocate(obj%rhs_k_a1_zero, nnt)
CALL Reallocate(obj%rhs_c_u1_zero, nnt)
CALL Reallocate(obj%rhs_c_v1_zero, nnt)
CALL Reallocate(obj%rhs_c_a1_zero, nnt)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_AllocateData

!----------------------------------------------------------------------------
!                                                               SetZeroFlags
!----------------------------------------------------------------------------

! Sets flag to true where a is zero within a relative tolerance.
! The first nhead entries are compared with 1. The other entries are
! compared with the largest absolute value among them.

PURE SUBROUTINE SetZeroFlags(a, flag, nhead)
  REAL(DFP), INTENT(IN) :: a(:)
  LOGICAL(LGT), INTENT(INOUT) :: flag(:)
  INTEGER(I4B), INTENT(IN) :: nhead

  REAL(DFP), PARAMETER :: zeroTol = 1.0E-12_DFP
  REAL(DFP) :: scale
  INTEGER(I4B) :: n

  n = SIZE(a)
  flag(1:nhead) = ABS(a(1:nhead)) .LE. zeroTol
  IF (n .LE. nhead) RETURN
  scale = MAXVAL(ABS(a(nhead + 1:n)))
  flag(nhead + 1:n) = ABS(a(nhead + 1:n)) .LE. zeroTol * scale
END SUBROUTINE SetZeroFlags

!----------------------------------------------------------------------------
!                                                                   MakeZeros
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MakeZeros
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_MakeZeros()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL SetZeroFlags(obj%initialGuess, obj%initialGuess_zero, 3)
CALL SetZeroFlags(obj%jumpDis, obj%jumpDis_zero, 3)
CALL SetZeroFlags(obj%jumpVel, obj%jumpVel_zero, 3)
CALL SetZeroFlags(obj%dis, obj%dis_zero, 3)
CALL SetZeroFlags(obj%vel, obj%vel_zero, 3)
CALL SetZeroFlags(obj%acc, obj%acc_zero, 3)
CALL SetZeroFlags(obj%rhs_m_u1, obj%rhs_m_u1_zero, 0)
CALL SetZeroFlags(obj%rhs_m_v1, obj%rhs_m_v1_zero, 0)
CALL SetZeroFlags(obj%rhs_m_a1, obj%rhs_m_a1_zero, 0)
CALL SetZeroFlags(obj%rhs_c_u1, obj%rhs_c_u1_zero, 0)
CALL SetZeroFlags(obj%rhs_c_v1, obj%rhs_c_v1_zero, 0)
CALL SetZeroFlags(obj%rhs_c_a1, obj%rhs_c_a1_zero, 0)
CALL SetZeroFlags(obj%rhs_k_u1, obj%rhs_k_u1_zero, 0)
CALL SetZeroFlags(obj%rhs_k_v1, obj%rhs_k_v1_zero, 0)
CALL SetZeroFlags(obj%rhs_k_a1, obj%rhs_k_a1_zero, 0)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_MakeZeros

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

obj%isInit = math%no

obj%name = "TDG2"
obj%alpha = math%one
obj%nrow = math%zero_i
obj%ncol = math%zero_i

IF (ALLOCATED(obj%initialGuess)) DEALLOCATE (obj%initialGuess)
IF (ALLOCATED(obj%jumpDis)) DEALLOCATE (obj%jumpDis)
IF (ALLOCATED(obj%jumpVel)) DEALLOCATE (obj%jumpVel)
IF (ALLOCATED(obj%dis)) DEALLOCATE (obj%dis)
IF (ALLOCATED(obj%vel)) DEALLOCATE (obj%vel)
IF (ALLOCATED(obj%acc)) DEALLOCATE (obj%acc)
IF (ALLOCATED(obj%initialGuess_zero)) DEALLOCATE (obj%initialGuess_zero)
IF (ALLOCATED(obj%jumpDis_zero)) DEALLOCATE (obj%jumpDis_zero)
IF (ALLOCATED(obj%jumpVel_zero)) DEALLOCATE (obj%jumpVel_zero)
IF (ALLOCATED(obj%dis_zero)) DEALLOCATE (obj%dis_zero)
IF (ALLOCATED(obj%vel_zero)) DEALLOCATE (obj%vel_zero)
IF (ALLOCATED(obj%acc_zero)) DEALLOCATE (obj%acc_zero)
IF (ALLOCATED(obj%mt)) DEALLOCATE (obj%mt)
IF (ALLOCATED(obj%ct)) DEALLOCATE (obj%ct)
IF (ALLOCATED(obj%kt)) DEALLOCATE (obj%kt)
IF (ALLOCATED(obj%wt)) DEALLOCATE (obj%wt)
IF (ALLOCATED(obj%wmt)) DEALLOCATE (obj%wmt)
IF (ALLOCATED(obj%bt)) DEALLOCATE (obj%bt)
IF (ALLOCATED(obj%bt_left)) DEALLOCATE (obj%bt_left)
IF (ALLOCATED(obj%bt_right)) DEALLOCATE (obj%bt_right)
IF (ALLOCATED(obj%at)) DEALLOCATE (obj%at)
IF (ALLOCATED(obj%tat)) DEALLOCATE (obj%tat)
IF (ALLOCATED(obj%rhs_m_u1)) DEALLOCATE (obj%rhs_m_u1)
IF (ALLOCATED(obj%rhs_m_v1)) DEALLOCATE (obj%rhs_m_v1)
IF (ALLOCATED(obj%rhs_m_a1)) DEALLOCATE (obj%rhs_m_a1)
IF (ALLOCATED(obj%rhs_k_u1)) DEALLOCATE (obj%rhs_k_u1)
IF (ALLOCATED(obj%rhs_k_v1)) DEALLOCATE (obj%rhs_k_v1)
IF (ALLOCATED(obj%rhs_k_a1)) DEALLOCATE (obj%rhs_k_a1)
IF (ALLOCATED(obj%rhs_c_u1)) DEALLOCATE (obj%rhs_c_u1)
IF (ALLOCATED(obj%rhs_c_v1)) DEALLOCATE (obj%rhs_c_v1)
IF (ALLOCATED(obj%rhs_c_a1)) DEALLOCATE (obj%rhs_c_a1)
IF (ALLOCATED(obj%rhs_m_u1_zero)) DEALLOCATE (obj%rhs_m_u1_zero)
IF (ALLOCATED(obj%rhs_m_v1_zero)) DEALLOCATE (obj%rhs_m_v1_zero)
IF (ALLOCATED(obj%rhs_m_a1_zero)) DEALLOCATE (obj%rhs_m_a1_zero)
IF (ALLOCATED(obj%rhs_k_u1_zero)) DEALLOCATE (obj%rhs_k_u1_zero)
IF (ALLOCATED(obj%rhs_k_v1_zero)) DEALLOCATE (obj%rhs_k_v1_zero)
IF (ALLOCATED(obj%rhs_k_a1_zero)) DEALLOCATE (obj%rhs_k_a1_zero)
IF (ALLOCATED(obj%rhs_c_u1_zero)) DEALLOCATE (obj%rhs_c_u1_zero)
IF (ALLOCATED(obj%rhs_c_v1_zero)) DEALLOCATE (obj%rhs_c_v1_zero)
IF (ALLOCATED(obj%rhs_c_a1_zero)) DEALLOCATE (obj%rhs_c_a1_zero)
obj%at_left = math%zero
obj%at_right = math%zero

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Deallocate

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Display
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Display()"
#endif

INTEGER(I4B) :: nrow, ncol

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL Display(msg, unitno=unitno)
CALL Display(obj%isInit, "isInit: ", unitno=unitno)

IF (.NOT. obj%isInit) THEN
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

CALL Display(obj%alpha, "alpha: ", unitno=unitno)
CALL Display(obj%name, "name: ", unitno=unitno)
CALL Display(obj%nrow, "nrow: ", unitno=unitno)
CALL Display(obj%ncol, "ncol: ", unitno=unitno)

nrow = obj%nrow
ncol = obj%ncol

CALL Display(obj%initialGuess(1:nrow + 3), "initialGuess: ", &
             unitno=unitno, ADVANCE="NO")
CALL Display(obj%initialGuess_zero(1:nrow + 3), "initialGuess_zero: ", &
             unitno=unitno)

CALL Display(obj%jumpDis(1:nrow + 3), "jumpDis: ", unitno=unitno, &
             ADVANCE="NO")
CALL Display(obj%jumpDis_zero(1:nrow + 3), "jumpDis_zero: ", unitno=unitno)

CALL Display(obj%jumpVel(1:nrow + 3), "jumpVel: ", unitno=unitno, &
             ADVANCE="NO")
CALL Display(obj%jumpVel_zero(1:nrow + 3), "jumpVel_zero: ", unitno=unitno)

CALL Display(obj%dis(1:nrow + 3), "dis: ", unitno=unitno, &
             ADVANCE="NO")
CALL Display(obj%dis_zero(1:nrow + 3), "dis_zero: ", unitno=unitno)

CALL Display(obj%vel(1:nrow + 3), "vel: ", unitno=unitno, ADVANCE="NO")
CALL Display(obj%vel_zero(1:nrow + 3), "vel_zero: ", unitno=unitno)

CALL Display(obj%acc(1:nrow + 3), "acc: ", unitno=unitno, ADVANCE="NO")
CALL Display(obj%acc_zero(1:nrow + 3), "acc_zero: ", unitno=unitno)

CALL Display(obj%mt(1:nrow, 1:ncol), "mt: ", unitno=unitno)
CALL Display(obj%ct(1:nrow, 1:ncol), "ct: ", unitno=unitno)
CALL Display(obj%kt(1:nrow, 1:ncol), "kt: ", unitno=unitno)

CALL Display(obj%rhs_m_u1(1:nrow), "rhs_m_u1: ", unitno=unitno, &
             ADVANCE="NO")
CALL Display(obj%rhs_m_u1_zero(1:nrow), "rhs_m_u1_zero: ", unitno=unitno)

CALL Display(obj%rhs_m_v1(1:nrow), "rhs_m_v1: ", unitno=unitno, &
             ADVANCE="NO")
CALL Display(obj%rhs_m_v1_zero(1:nrow), "rhs_m_v1_zero: ", unitno=unitno)

CALL Display(obj%rhs_m_a1(1:nrow), "rhs_m_a1: ", unitno=unitno, &
             ADVANCE="NO")
CALL Display(obj%rhs_m_a1_zero(1:nrow), "rhs_m_a1_zero: ", unitno=unitno)

CALL Display(obj%rhs_c_u1(1:nrow), "rhs_c_u1: ", unitno=unitno, &
             ADVANCE="NO")
CALL Display(obj%rhs_c_u1_zero(1:nrow), "rhs_c_u1_zero: ", unitno=unitno)

CALL Display(obj%rhs_c_v1(1:nrow), "rhs_c_v1: ", unitno=unitno, &
             ADVANCE="NO")
CALL Display(obj%rhs_c_v1_zero(1:nrow), "rhs_c_v1_zero: ", unitno=unitno)

CALL Display(obj%rhs_c_a1(1:nrow), "rhs_c_a1: ", unitno=unitno, &
             ADVANCE="NO")
CALL Display(obj%rhs_c_a1_zero(1:nrow), "rhs_c_a1_zero: ", unitno=unitno)

CALL Display(obj%rhs_k_u1(1:nrow), "rhs_k_u1: ", unitno=unitno, &
             ADVANCE="NO")
CALL Display(obj%rhs_k_u1_zero(1:nrow), "rhs_k_u1_zero: ", unitno=unitno)

CALL Display(obj%rhs_k_v1(1:nrow), "rhs_k_v1: ", unitno=unitno, &
             ADVANCE="NO")
CALL Display(obj%rhs_k_v1_zero(1:nrow), "rhs_k_v1_zero: ", unitno=unitno)

CALL Display(obj%rhs_k_a1(1:nrow), "rhs_k_a1: ", unitno=unitno, &
             ADVANCE="NO")
CALL Display(obj%rhs_k_a1_zero(1:nrow), "rhs_k_a1_zero: ", unitno=unitno)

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

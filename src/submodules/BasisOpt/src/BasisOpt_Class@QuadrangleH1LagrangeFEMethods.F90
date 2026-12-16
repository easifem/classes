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

SUBMODULE(BasisOpt_Class) QuadrangleH1LagrangeFEMethods
USE ElemshapeData_Method, ONLY: Elemsd_Allocate => ALLOCATE
USE ElemshapeData_Method, ONLY: Elemsd_Set => Set
USE ElemshapeData_Method, ONLY: Elemsd_SetNormal => SetNormal
USE LineInterpolationUtility, ONLY: InterpolationPoint_Line_
USE LineInterpolationUtility, ONLY: LagrangeEvalAll_Line_
USE LineInterpolationUtility, ONLY: LagrangeGradientEvalAll_Line_
USE QuadrangleInterpolationUtility, ONLY: FacetConnectivity_Quadrangle
USE QuadrangleInterpolationUtility, ONLY: IJ2VEFC_Quadrangle_AntiClockwise
USE QuadrangleInterpolationUtility, ONLY: InterpolationPoint_Quadrangle_
USE QuadrangleInterpolationUtility, ONLY: LagrangeEvalAll_Quadrangle_
USE QuadrangleInterpolationUtility, ONLY: LagrangeGradientEvalAll_Quadrangle_
USE QuadraturePoint_Method, ONLY: GetQuadratureWeights_
USE QuadraturePoint_Method, ONLY: GetTotalQuadraturePoints
USE ReallocateUtility, ONLY: Reallocate
USE ReverseUtility, ONLY: Reverse
USE SwapUtility, ONLY: SWAP_
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "BasisOpt_Class@QuadrangleH1LagrangeFEMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                     QuadrangleH1LagFE_GetLocalElemShapeData
!----------------------------------------------------------------------------

MODULE PROCEDURE QuadrangleH1LagFE_GetLocalElemShapeData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = &
                           "QuadrangleH1LagFE_GetLocalElemShapeData()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: nips, tdof, indx(10), ii, jj, p, q

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

nips = GetTotalQuadraturePoints(obj=quad)
tdof = obj%GetTotalDOF()

CALL Elemsd_Allocate(obj=elemsd, nsd=obj%nsd, xidim=obj%xidim, &
                     nns=tdof, nips=nips)

CALL GetQuadratureWeights_(obj=quad, weights=elemsd%ws, tsize=nips)

p = MERGE(obj%anisoOrder(1), obj%order, obj%isAnisotropicOrder)
q = MERGE(obj%anisoOrder(2), obj%order, obj%isAnisotropicOrder)

! A degree-zero cell has one constant basis and no lattice vertices.
IF (MAX(p, q) .EQ. 0) THEN
  elemsd%N(1, 1:nips) = 1.0_DFP
  elemsd%dNdXi(1, 1:obj%xidim, 1:nips) = 0.0_DFP
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - [END] ')
#endif
  RETURN
END IF

! The Lagrange routines of base take one order for both directions.
IF (p .NE. q) THEN
  CALL GetAnisotropicShapes(obj=obj, quad=quad, p=p, q=q, nips=nips, &
                            elemsd=elemsd)
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - [END] ')
#endif
  RETURN
END IF

CALL Reallocate(obj%xij, 3, tdof, isExpand=.TRUE., expandFactor=2_I4B)
! coeff does not depend on quad. Reallocate would set it to zero.
IF (obj%firstCall) THEN
  CALL Reallocate(obj%coeff, tdof, tdof, isExpand=.TRUE., &
                  expandFactor=2_I4B)
END IF

#ifdef DEBUG_VER
isok = ALL(SHAPE(obj%coeff) .GE. tdof)
CALL AssertError1(isok, myName, &
                  "firstCall is false, but coeff is smaller than tdof.")
#endif

CALL Reallocate(obj%xx, nips, tdof, isExpand=.TRUE., expandFactor=2_I4B)
CALL Reallocate(obj%temp, nips, tdof, 3, isExpand=.TRUE., expandFactor=2_I4B)

! order, ipType, ans, nrow, ncol, layout, xij, alpha, beta, lambda)
CALL InterpolationPoint_Quadrangle_( &
  order=p, ipType=obj%ipType, ans=obj%xij, nrow=indx(1), &
  ncol=indx(2), layout="VEFC", xij=obj%refelemCoord(1:obj%xidim, 1:4), &
  alpha=obj%alpha(1), beta=obj%beta(1), lambda=obj%lambda(1))

! order, x, xij, ans, nrow, ncol, coeff, xx, firstCall, basisType, alpha, &
! beta, lambda)
CALL LagrangeEvalAll_Quadrangle_( &
  order=p, x=quad%points(1:quad%txi, 1:nips), &
  xx=obj%xx(1:nips, 1:tdof), xij=obj%xij(1:indx(1), 1:indx(2)), &
  ans=obj%temp(:, :, 1), nrow=indx(3), ncol=indx(4), &
  coeff=obj%coeff(1:tdof, 1:tdof), firstCall=obj%firstCall, &
  basisType=obj%basisType(1), alpha=obj%alpha(1), beta=obj%beta(1), &
  lambda=obj%lambda(1))

DO CONCURRENT(ii=1:indx(4), jj=1:indx(3))
  elemsd%N(ii, jj) = obj%temp(jj, ii, 1)
END DO

! order, x, xij, ans, dim1, dim2, dim3, coeff, firstCall, basisType, &
! alpha, beta, lambda
CALL LagrangeGradientEvalAll_Quadrangle_( &
  order=p, x=quad%points(1:quad%txi, 1:nips), &
  xij=obj%xij(1:indx(1), 1:indx(2)), ans=obj%temp, dim1=indx(5), &
  dim2=indx(6), dim3=indx(7), coeff=obj%coeff(1:tdof, 1:tdof), &
  firstCall=.FALSE., basisType=obj%basisType(1), alpha=obj%alpha(1), &
  beta=obj%beta(1), lambda=obj%lambda(1))

CALL SWAP_(a=elemsd%dNdXi, b=obj%temp(1:indx(5), 1:indx(6), 1:indx(7)), &
           i1=2, i2=3, i3=1)

! The next call reuses coeff
obj%firstCall = .FALSE.

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE QuadrangleH1LagFE_GetLocalElemShapeData

!----------------------------------------------------------------------------
!                                                        GetAnisotropicShapes
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Evaluate quadrangle shapes of order `p` in x and `q` in y
!
! Each function is the product of a line function in x and one in y.
! The functions have the VEFC layout of `InterpolationPoint_Quadrangle_`.
! The reference quadrangle has its sides along the axes.

SUBROUTINE GetAnisotropicShapes(obj, quad, p, q, nips, elemsd)
  CLASS(BasisOpt_), INTENT(IN) :: obj
  !! Basis options object.
  TYPE(QuadraturePoint_), INTENT(IN) :: quad
  !! Quadrature points on the reference quadrangle.
  INTEGER(I4B), INTENT(IN) :: p
  !! Order in x.
  INTEGER(I4B), INTENT(IN) :: q
  !! Order in y.
  INTEGER(I4B), INTENT(IN) :: nips
  !! Number of quadrature points.
  TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
  !! Shape data, already allocated. The routine sets `N` and `dNdXi`.

  REAL(DFP) :: xnode(1, p + 1), ynode(1, q + 1), lineCoord(1, 2)
  REAL(DFP) :: nx(nips, p + 1), ny(nips, q + 1)
  REAL(DFP) :: dnx(nips, p + 1, 1), dny(nips, q + 1, 1)
  REAL(DFP) :: xindx(p + 1, q + 1), yindx(p + 1, q + 1)
  REAL(DFP) :: lattice(2, (p + 1) * (q + 1))
  INTEGER(I4B) :: ii, jj, kk, ips, dims(3)

  ! Line functions in x, the side from vertex 1 to vertex 2
  lineCoord(1, 1:2) = obj%refelemCoord(1, 1:2)

  CALL InterpolationPoint_Line_( &
    order=p, ipType=obj%ipType, layout="INCREASING", xij=lineCoord, &
    alpha=obj%alpha(1), beta=obj%beta(1), lambda=obj%lambda(1), &
    ans=xnode, nrow=dims(1), ncol=dims(2))

  CALL LagrangeEvalAll_Line_( &
    order=p, x=quad%points(1:1, 1:nips), xij=xnode, &
    basisType=obj%basisType(1), alpha=obj%alpha(1), beta=obj%beta(1), &
    lambda=obj%lambda(1), ans=nx, nrow=dims(1), ncol=dims(2))

  CALL LagrangeGradientEvalAll_Line_( &
    order=p, x=quad%points(1:1, 1:nips), xij=xnode, &
    basisType=obj%basisType(1), alpha=obj%alpha(1), beta=obj%beta(1), &
    lambda=obj%lambda(1), ans=dnx, dim1=dims(1), dim2=dims(2), dim3=dims(3))

  ! Line functions in y, the side from vertex 2 to vertex 3
  lineCoord(1, 1:2) = obj%refelemCoord(2, 2:3)

  CALL InterpolationPoint_Line_( &
    order=q, ipType=obj%ipType, layout="INCREASING", xij=lineCoord, &
    alpha=obj%alpha(1), beta=obj%beta(1), lambda=obj%lambda(1), &
    ans=ynode, nrow=dims(1), ncol=dims(2))

  CALL LagrangeEvalAll_Line_( &
    order=q, x=quad%points(2:2, 1:nips), xij=ynode, &
    basisType=obj%basisType(1), alpha=obj%alpha(1), beta=obj%beta(1), &
    lambda=obj%lambda(1), ans=ny, nrow=dims(1), ncol=dims(2))

  CALL LagrangeGradientEvalAll_Line_( &
    order=q, x=quad%points(2:2, 1:nips), xij=ynode, &
    basisType=obj%basisType(1), alpha=obj%alpha(1), beta=obj%beta(1), &
    lambda=obj%lambda(1), ans=dny, dim1=dims(1), dim2=dims(2), dim3=dims(3))

  ! Put the lattice indices, not the coordinates, in VEFC order
  DO jj = 1, q + 1
    DO ii = 1, p + 1
      xindx(ii, jj) = REAL(ii, DFP)
      yindx(ii, jj) = REAL(jj, DFP)
    END DO
  END DO

  CALL IJ2VEFC_Quadrangle_AntiClockwise( &
    xi=xindx, eta=yindx, temp=lattice, p=p, q=q, startNode=1_I4B)

  DO ips = 1, nips
    DO kk = 1, (p + 1) * (q + 1)
      ii = NINT(lattice(1, kk), I4B)
      jj = NINT(lattice(2, kk), I4B)
      elemsd%N(kk, ips) = nx(ips, ii) * ny(ips, jj)
      elemsd%dNdXi(kk, 1, ips) = dnx(ips, ii, 1) * ny(ips, jj)
      elemsd%dNdXi(kk, 2, ips) = nx(ips, ii) * dny(ips, jj, 1)
    END DO
  END DO
END SUBROUTINE GetAnisotropicShapes

!----------------------------------------------------------------------------
!                                    QuadrangleH1LagFE_GetGlobalElemShapeData
!----------------------------------------------------------------------------

MODULE PROCEDURE QuadrangleH1LagFE_GetGlobalElemShapeData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = &
                           "QuadrangleH1LagFE_GetGlobalElemShapeData()"
#endif

INTEGER(I4B) :: nns, nips, nsd, xidim, n1, n2, p, q
LOGICAL(LGT) :: isok, bool1

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

nns = geoelemsd%nns
nips = geoelemsd%nips
nsd = geoelemsd%nsd
xidim = geoelemsd%xidim

CALL Elemsd_Set(obj=elemsd, val=xij(1:nsd, 1:nns), &
                N=geoelemsd%N(1:nns, 1:nips), &
                dNdXi=geoelemsd%dNdXi(1:nns, 1:xidim, 1:nips))

p = MERGE(obj%anisoOrder(1), obj%order, obj%isAnisotropicOrder)
q = MERGE(obj%anisoOrder(2), obj%order, obj%isAnisotropicOrder)

! If p or q is zero, there are no vertex and edge functions to flip
bool1 = (nns .NE. elemsd%nns) .AND. (MAX(p, q) .GT. 2_I4B) &
        .AND. (MIN(p, q) .GT. 0_I4B) .AND. obj%isFaceOrient

IF (.NOT. bool1) THEN
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

n1 = 1
n2 = 4
! Edge-1: 1 --> 2
n1 = n2 + 1
n2 = n2 + p - 1
isok = bool1 .AND. (obj%faceOrient(1, 1) .EQ. -1_I4B)
IF (isok) THEN
  CALL Reverse(ans=elemsd%N, r1=n1, r2=n2, c1=1, c2=elemsd%nips, dim=1)
  CALL Reverse(ans=elemsd%dNdXi, r1=n1, r2=n2, c1=1, c2=elemsd%xidim, &
               d1=1, d2=elemsd%nips, dim=1)
  CALL Reverse(ans=elemsd%dNdXt, r1=n1, r2=n2, c1=1, c2=elemsd%nsd, &
               d1=1, d2=elemsd%nips, dim=1)
END IF

! Edge-2: 2 --> 3
n1 = n2 + 1
n2 = n2 + q - 1
isok = bool1 .AND. (obj%faceOrient(1, 2) .EQ. -1_I4B)
IF (isok) THEN
  CALL Reverse(ans=elemsd%N, r1=n1, r2=n2, c1=1, c2=elemsd%nips, dim=1)
  CALL Reverse(ans=elemsd%dNdXi, r1=n1, r2=n2, c1=1, c2=elemsd%xidim, &
               d1=1, d2=elemsd%nips, dim=1)
  CALL Reverse(ans=elemsd%dNdXt, r1=n1, r2=n2, c1=1, c2=elemsd%nsd, &
               d1=1, d2=elemsd%nips, dim=1)
END IF

! Edge-3: 3 --> 4
n1 = n2 + 1
n2 = n2 + p - 1
isok = bool1 .AND. (obj%faceOrient(1, 3) .EQ. -1_I4B)
IF (isok) THEN
  CALL Reverse(ans=elemsd%N, r1=n1, r2=n2, c1=1, c2=elemsd%nips, dim=1)
  CALL Reverse(ans=elemsd%dNdXi, r1=n1, r2=n2, c1=1, c2=elemsd%xidim, &
               d1=1, d2=elemsd%nips, dim=1)
  CALL Reverse(ans=elemsd%dNdXt, r1=n1, r2=n2, c1=1, c2=elemsd%nsd, &
               d1=1, d2=elemsd%nips, dim=1)
END IF

! Edge-4: 4 --> 1
n1 = n2 + 1
n2 = n2 + q - 1
isok = bool1 .AND. (obj%faceOrient(1, 4) .EQ. -1_I4B)
IF (isok) THEN
  CALL Reverse(ans=elemsd%N, r1=n1, r2=n2, c1=1, c2=elemsd%nips, dim=1)
  CALL Reverse(ans=elemsd%dNdXi, r1=n1, r2=n2, c1=1, c2=elemsd%xidim, &
               d1=1, d2=elemsd%nips, dim=1)
  CALL Reverse(ans=elemsd%dNdXt, r1=n1, r2=n2, c1=1, c2=elemsd%nsd, &
               d1=1, d2=elemsd%nips, dim=1)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE QuadrangleH1LagFE_GetGlobalElemShapeData

!----------------------------------------------------------------------------
!                                QuadrangleH1LagFE_GetLocalFacetElemShapeData
!----------------------------------------------------------------------------

MODULE PROCEDURE QuadrangleH1LagFE_GetLocalFacetElemShapeData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = &
                           "QuadrangleH1LagFE_GetLocalFacetElemShapeData()"
#endif

INTEGER(I4B) :: nips, tdof, indx(10), ii, jj, xidim, order
REAL(DFP), PARAMETER :: lineCoord(1, 2) = RESHAPE([-1.0_DFP, 1.0_DFP], [1, 2])

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%QuadrangleH1LagFE_GetLocalElemShapeData(elemsd=elemsd, quad=quad)

nips = GetTotalQuadraturePoints(obj=facetQuad)

! Edges 1 and 3 run along x, edges 2 and 4 run along y
ii = MERGE(1_I4B, 2_I4B, MOD(localFaceNumber, 2_I4B) .EQ. 1_I4B)
order = MERGE(obj%anisoOrder(ii), obj%order, obj%isAnisotropicOrder)
tdof = order + 1

xidim = obj%xidim - 1
CALL Elemsd_Allocate(obj=facetElemsd, nsd=obj%nsd, xidim=xidim, &
                     nns=tdof, nips=nips)

CALL GetQuadratureWeights_(obj=facetQuad, weights=facetElemsd%ws, &
                           tsize=nips)

CALL Reallocate(obj%xij, 3, tdof, isExpand=.TRUE., expandFactor=2_I4B)
CALL Reallocate(obj%facetCoeff, tdof, tdof, isExpand=.TRUE., &
                expandFactor=2_I4B)
CALL Reallocate(obj%temp, nips, tdof, 3, isExpand=.TRUE., expandFactor=2_I4B)
CALL Reallocate(obj%xx, nips, tdof, isExpand=.TRUE., expandFactor=2_I4B)

! order, ipType, ans, nrow, ncol, layout, xij, alpha, beta, lambda)
CALL InterpolationPoint_Line_( &
  order=order, ipType=obj%ipType, layout="VEFC", &
  xij=lineCoord, alpha=obj%alpha(1), beta=obj%beta(1), &
  lambda=obj%lambda(1), ans=obj%xij, nrow=indx(1), ncol=indx(2))

CALL LagrangeEvalAll_Line_( &
  order=order, xij=obj%xij(1:indx(1), 1:indx(2)), &
  x=facetQuad%points(1:facetQuad%txi, 1:nips), &
  coeff=obj%facetCoeff(1:tdof, 1:tdof), xx=obj%xx, firstCall=.TRUE., &
  basisType=obj%basisType(1), alpha=obj%alpha(1), beta=obj%beta(1), &
  lambda=obj%lambda(1), ans=obj%temp(:, :, 1), nrow=indx(3), ncol=indx(4))

DO CONCURRENT(ii=1:indx(4), jj=1:indx(3))
  facetElemsd%N(ii, jj) = obj%temp(jj, ii, 1)
END DO

CALL LagrangeGradientEvalAll_Line_( &
  order=order, x=facetQuad%points(1:facetQuad%txi, 1:nips), &
  xij=obj%xij(1:indx(1), 1:indx(2)), &
  ans=obj%temp, dim1=indx(5), dim2=indx(6), dim3=indx(7), &
  coeff=obj%facetCoeff(1:tdof, 1:tdof), firstCall=.FALSE., &
  basisType=obj%basisType(1), alpha=obj%alpha(1), beta=obj%beta(1), &
  lambda=obj%lambda(1))

CALL SWAP_(a=facetElemsd%dNdXi, b=obj%temp(1:indx(5), 1:indx(6), 1:indx(7)), &
           i1=2, i2=3, i3=1)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE QuadrangleH1LagFE_GetLocalFacetElemShapeData

!----------------------------------------------------------------------------
!                                QuadrangleH1LagFE_GetGlobalFacetElemShapeData
!----------------------------------------------------------------------------

MODULE PROCEDURE QuadrangleH1LagFE_GetGlobalFacetElemShapeData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = &
                           "QuadrangleH1LagFE_GetGlobalFacetElemShapeData()"
#endif

INTEGER(I4B) :: faceCon(2, 4), nns, nips, nsd, xidim, n1, n2
REAL(DFP) :: line_xij(3, 2)
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%QuadrangleH1LagFE_GetGlobalElemShapeData( &
  elemsd=elemsd, geoElemsd=geoElemsd, xij=xij)

faceCon = FacetConnectivity_Quadrangle()

nns = geoFacetElemsd%nns

#ifdef DEBUG_VER
isok = nns .EQ. 2_I4B
CALL AssertError1(isok, myName, &
                  "WIP, this routine currently works for nns .eq. 2 "// &
                  "for geoFacetElemsd")
#endif

nips = geoFacetElemsd%nips
nsd = geoFacetElemsd%nsd
xidim = geoFacetElemsd%xidim

line_xij = 0.0_DFP
line_xij(1:nsd, 1:nns) = xij(1:nsd, faceCon(1:2, localFaceNumber))

CALL Elemsd_Set(obj=facetElemsd, val=line_xij(1:nsd, 1:nns), &
                N=geoFacetElemsd%N(1:nns, 1:nips), &
                dNdXi=geoFacetElemsd%dNdXi(1:nns, 1:xidim, 1:nips))

CALL Elemsd_SetNormal(obj=facetElemsd)

n1 = 3
n2 = facetElemsd%nns
isok = obj%isFaceOrient &
       .AND. (obj%faceOrient(1, localFaceNumber) .EQ. -1_I4B) &
       .AND. n2 .GT. n1

! Reverse the interior functions; the two end points keep their places
IF (isok) THEN
  CALL Reverse(ans=facetElemsd%N, r1=n1, r2=n2, c1=1, c2=facetElemsd%nips, &
               dim=1)
  CALL Reverse(ans=facetElemsd%dNdXi, r1=n1, r2=n2, c1=1, &
               c2=facetElemsd%xidim, d1=1, d2=facetElemsd%nips, dim=1)
  CALL Reverse(ans=facetElemsd%dNdXt, r1=n1, r2=n2, c1=1, &
               c2=facetElemsd%nsd, d1=1, d2=facetElemsd%nips, dim=1)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE QuadrangleH1LagFE_GetGlobalFacetElemShapeData

!----------------------------------------------------------------------------
!                                                                      Error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE QuadrangleH1LagrangeFEMethods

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

SUBMODULE(BasisOpt_Class) TriangleH1LagrangeFEMethods
USE ElemshapeData_Method, ONLY: Elemsd_Allocate => ALLOCATE
USE ElemshapeData_Method, ONLY: Elemsd_Set => Set
USE ElemshapeData_Method, ONLY: Elemsd_SetNormal => SetNormal
USE LineInterpolationUtility, ONLY: InterpolationPoint_Line_
USE LineInterpolationUtility, ONLY: LagrangeEvalAll_Line_
USE LineInterpolationUtility, ONLY: LagrangeGradientEvalAll_Line_
USE QuadraturePoint_Method, ONLY: GetQuadratureWeights_
USE QuadraturePoint_Method, ONLY: GetTotalQuadraturePoints
USE ReallocateUtility, ONLY: Reallocate
USE ReverseUtility, ONLY: Reverse
USE SwapUtility, ONLY: SWAP_
USE TriangleInterpolationUtility, ONLY: FacetConnectivity_Triangle
USE TriangleInterpolationUtility, ONLY: InterpolationPoint_Triangle_
USE TriangleInterpolationUtility, ONLY: LagrangeEvalAll_Triangle_
USE TriangleInterpolationUtility, ONLY: LagrangeGradientEvalAll_Triangle_
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "BasisOpt_Class@TriangleH1LagrangeFEMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                       TriangleH1LagFE_GetLocalElemShapeData
!----------------------------------------------------------------------------

MODULE PROCEDURE TriangleH1LagFE_GetLocalElemShapeData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "TriangleH1LagFE_GetLocalElemShapeData()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: nips, tdof, indx(10), ii, jj, order

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

nips = GetTotalQuadraturePoints(obj=quad)
tdof = obj%GetTotalDOF()

! A triangle has a single order, the first anisotropic one.
! LagrangeDOF counts tdof in the same way.
order = MERGE(obj%anisoOrder(1), obj%order, obj%isAnisotropicOrder)

CALL Elemsd_Allocate(obj=elemsd, nsd=obj%nsd, xidim=obj%xidim, &
                     nns=tdof, nips=nips)

CALL GetQuadratureWeights_(obj=quad, weights=elemsd%ws, tsize=nips)

! A degree-zero cell has one constant basis and no lattice vertices.
IF (order .EQ. 0) THEN
  elemsd%N(1, 1:nips) = 1.0_DFP
  elemsd%dNdXi(1, 1:obj%xidim, 1:nips) = 0.0_DFP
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

CALL Reallocate(obj%temp, nips, tdof, 3, isExpand=.TRUE., expandFactor=2_I4B)

CALL InterpolationPoint_Triangle_( &
  order=order, ipType=obj%ipType, ans=obj%xij, nrow=indx(1), &
  ncol=indx(2), layout="VEFC", xij=obj%refelemCoord(1:obj%xidim, 1:3), &
  alpha=obj%alpha(1), beta=obj%beta(1), lambda=obj%lambda(1))

CALL LagrangeEvalAll_Triangle_( &
  order=order, x=quad%points(1:quad%txi, 1:nips), &
  xij=obj%xij(1:indx(1), 1:indx(2)), refTriangle=obj%refelemDomain, &
  ans=obj%temp(:, :, 1), nrow=indx(3), ncol=indx(4), &
  coeff=obj%coeff(1:tdof, 1:tdof), firstCall=obj%firstCall, &
  basisType=obj%basisType(1), alpha=obj%alpha(1), beta=obj%beta(1), &
  lambda=obj%lambda(1))

DO CONCURRENT(ii=1:indx(4), jj=1:indx(3))
  elemsd%N(ii, jj) = obj%temp(jj, ii, 1)
END DO

CALL LagrangeGradientEvalAll_Triangle_( &
  order=order, x=quad%points(1:quad%txi, 1:nips), &
  xij=obj%xij(1:indx(1), 1:indx(2)), ans=obj%temp, dim1=indx(5), &
  dim2=indx(6), dim3=indx(7), refTriangle=obj%refelemDomain, &
  coeff=obj%coeff(1:tdof, 1:tdof), firstCall=.FALSE., &
  basisType=obj%basisType(1), alpha=obj%alpha(1), beta=obj%beta(1), &
  lambda=obj%lambda(1))

CALL SWAP_(a=elemsd%dNdXi, b=obj%temp(1:indx(5), 1:indx(6), 1:indx(7)), &
           i1=2, i2=3, i3=1)

! The next call reuses coeff
obj%firstCall = .FALSE.

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE TriangleH1LagFE_GetLocalElemShapeData

!----------------------------------------------------------------------------
!                                  TriangleH1LagFE_GetLocalFacetElemShapeData
!----------------------------------------------------------------------------

MODULE PROCEDURE TriangleH1LagFE_GetLocalFacetElemShapeData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = &
                           "TriangleH1LagFE_GetLocalFacetElemShapeData()"
#endif

INTEGER(I4B) :: nips, tdof, indx(10), ii, jj, xidim, order
REAL(DFP), PARAMETER :: lineCoord(1, 2) = RESHAPE([-1.0_DFP, 1.0_DFP], [1, 2])

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%TriangleH1LagFE_GetLocalElemShapeData(elemsd=elemsd, quad=quad)

nips = GetTotalQuadraturePoints(obj=facetQuad)
order = MERGE(obj%anisoOrder(1), obj%order, obj%isAnisotropicOrder)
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

CALL InterpolationPoint_Line_( &
  order=order, ipType=obj%ipType, layout="VEFC", &
  xij=lineCoord, alpha=obj%alpha(1), beta=obj%beta(1), &
  lambda=obj%lambda(1), ans=obj%xij, nrow=indx(1), ncol=indx(2))

CALL LagrangeEvalAll_Line_( &
  order=order, xij=obj%xij(1:indx(1), 1:indx(2)), &
  x=facetQuad%points(1:facetQuad%txi, 1:nips), &
  coeff=obj%facetCoeff(1:tdof, 1:tdof), firstCall=.TRUE., &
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
END PROCEDURE TriangleH1LagFE_GetLocalFacetElemShapeData

!----------------------------------------------------------------------------
!                                      TriangleH1LagFE_GetGlobalElemShapeData
!----------------------------------------------------------------------------

MODULE PROCEDURE TriangleH1LagFE_GetGlobalElemShapeData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "TriangleH1LagFE_GetGlobalElemShapeData()"
#endif

INTEGER(I4B) :: nns, nips, nsd, xidim, n1, n2, order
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

order = MERGE(obj%anisoOrder(1), obj%order, obj%isAnisotropicOrder)
bool1 = (nns .NE. elemsd%nns) .AND. (order .GT. 2_I4B) &
        .AND. obj%isFaceOrient

IF (.NOT. bool1) THEN
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

n1 = 1
n2 = 3
! Edge-1: 1 --> 2
! dof starts from 3+1 to 3+order-1
n1 = n2 + 1
n2 = n2 + order - 1
isok = obj%faceOrient(1, 1) .EQ. -1_I4B
IF (isok) THEN
  CALL Reverse(ans=elemsd%N, r1=n1, r2=n2, c1=1, c2=elemsd%nips, dim=1)
  CALL Reverse(ans=elemsd%dNdXi, r1=n1, r2=n2, c1=1, c2=elemsd%xidim, &
               d1=1, d2=elemsd%nips, dim=1)
  CALL Reverse(ans=elemsd%dNdXt, r1=n1, r2=n2, c1=1, c2=elemsd%nsd, &
               d1=1, d2=elemsd%nips, dim=1)
END IF

! Edge-2: 2 --> 3
! dof starts from 3+1 to 3+order-1
n1 = n2 + 1
n2 = n2 + order - 1
isok = obj%faceOrient(1, 2) .EQ. -1_I4B
IF (isok) THEN
  CALL Reverse(ans=elemsd%N, r1=n1, r2=n2, c1=1, c2=elemsd%nips, dim=1)
  CALL Reverse(ans=elemsd%dNdXi, r1=n1, r2=n2, c1=1, c2=elemsd%xidim, &
               d1=1, d2=elemsd%nips, dim=1)
  CALL Reverse(ans=elemsd%dNdXt, r1=n1, r2=n2, c1=1, c2=elemsd%nsd, &
               d1=1, d2=elemsd%nips, dim=1)
END IF

! Edge-3: 3 --> 1
! dof starts from 3+1 to 3+order-1
n1 = n2 + 1
n2 = n2 + order - 1
isok = obj%faceOrient(1, 3) .EQ. -1_I4B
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
END PROCEDURE TriangleH1LagFE_GetGlobalElemShapeData

!----------------------------------------------------------------------------
!                                TriangleH1LagFE_GetGlobalFacetElemShapeData
!----------------------------------------------------------------------------

MODULE PROCEDURE TriangleH1LagFE_GetGlobalFacetElemShapeData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = &
                           "TriangleH1LagFE_GetGlobalFacetElemShapeData()"
#endif

INTEGER(I4B) :: faceCon(2, 3), nns, nips, nsd, xidim, n1, n2
REAL(DFP) :: line_xij(3, 2)
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%TriangleH1LagFE_GetGlobalElemShapeData(elemsd=elemsd, &
                                                geoElemsd=geoElemsd, &
                                                xij=xij)

faceCon = FacetConnectivity_Triangle()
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
END PROCEDURE TriangleH1LagFE_GetGlobalFacetElemShapeData

!----------------------------------------------------------------------------
!                                                                      Error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE TriangleH1LagrangeFEMethods

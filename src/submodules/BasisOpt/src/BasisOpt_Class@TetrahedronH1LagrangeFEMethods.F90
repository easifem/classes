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

SUBMODULE(BasisOpt_Class) TetrahedronH1LagrangeFEMethods
USE Display_Method, ONLY: ToString
USE ElemshapeData_Method, ONLY: Elemsd_Allocate => ALLOCATE
USE ElemshapeData_Method, ONLY: Elemsd_Set => Set
USE ElemshapeData_Method, ONLY: Elemsd_SetNormal => SetNormal
USE LineInterpolationUtility, ONLY: InterpolationPoint_Line_
USE LineInterpolationUtility, ONLY: LagrangeEvalAll_Line_
USE QuadraturePoint_Method, ONLY: GetQuadratureWeights_
USE QuadraturePoint_Method, ONLY: GetTotalQuadraturePoints
USE ReallocateUtility, ONLY: Reallocate
USE ReverseUtility, ONLY: Reverse
USE SwapUtility, ONLY: SWAP_
USE TetrahedronInterpolationUtility, ONLY: FacetConnectivity_Tetrahedron
USE TetrahedronInterpolationUtility, ONLY: InterpolationPoint_Tetrahedron_
USE TetrahedronInterpolationUtility, ONLY: LagrangeEvalAll_Tetrahedron_
USE TetrahedronInterpolationUtility, ONLY: &
  LagrangeGradientEvalAll_Tetrahedron_
USE TriangleInterpolationUtility, ONLY: InterpolationPoint_Triangle_
USE TriangleInterpolationUtility, ONLY: LagrangeEvalAll_Triangle_
USE TriangleInterpolationUtility, ONLY: LagrangeGradientEvalAll_Triangle_
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "BasisOpt_Class@TetrahedronH1LagrangeFEMethods.F90"
#endif

! Cell edge of each facet edge, for each face of
! FacetConnectivity_Tetrahedron. Facet edge ii runs from facet vertex ii
! to ii + 1. The sign is negative when it runs against the cell edge.
! The cell edges are 1-2, 1-3, 1-4, 2-3, 2-4 and 3-4.
INTEGER(I4B), PARAMETER :: faceEdge(3, 4) = RESHAPE( &
                           [2, -4, -1, 1, 5, -3, 3, -6, -2, 4, 6, -5], &
                           [3, 4])

CONTAINS

!----------------------------------------------------------------------------
!                                    TetrahedronH1LagFE_GetLocalElemShapeData
!----------------------------------------------------------------------------

MODULE PROCEDURE TetrahedronH1LagFE_GetLocalElemShapeData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = &
                           "TetrahedronH1LagFE_GetLocalElemShapeData()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: nips, tdof, indx(10), ii, jj, order
CHARACTER(6) :: refTet

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

nips = GetTotalQuadraturePoints(obj=quad)
tdof = obj%GetTotalDOF()

! A tetrahedron has a single order, the first anisotropic one.
order = MERGE(obj%anisoOrder(1), obj%order, obj%isAnisotropicOrder)

CALL Elemsd_Allocate(obj=elemsd, nsd=obj%nsd, xidim=obj%xidim, &
                     nns=tdof, nips=nips)

CALL GetQuadratureWeights_(obj=quad, weights=elemsd%ws, tsize=nips)

! A degree-zero cell has one constant basis and no lattice vertices.
IF (order .EQ. 0) THEN
  elemsd%N(1, 1:nips) = 1.0_DFP
  elemsd%dNdXi(1, 1:obj%xidim, 1:nips) = 0.0_DFP
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

! Base needs the full name of the reference tetrahedron.
refTet = "BIUNIT"
IF (obj%refelemDomain .EQ. "U") refTet = "UNIT"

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

CALL InterpolationPoint_Tetrahedron_( &
  order=order, ipType=obj%ipType, ans=obj%xij, nrow=indx(1), &
  ncol=indx(2), layout="VEFC", xij=obj%refelemCoord(1:3, 1:4), &
  alpha=obj%alpha(1), beta=obj%beta(1), lambda=obj%lambda(1))

CALL LagrangeEvalAll_Tetrahedron_( &
  order=order, x=quad%points(1:quad%txi, 1:nips), &
  xij=obj%xij(1:indx(1), 1:indx(2)), refTetrahedron=refTet, &
  ans=obj%temp(:, :, 1), nrow=indx(3), ncol=indx(4), &
  coeff=obj%coeff(1:tdof, 1:tdof), firstCall=obj%firstCall, &
  basisType=obj%basisType(1), alpha=obj%alpha(1), beta=obj%beta(1), &
  lambda=obj%lambda(1))

DO CONCURRENT(ii=1:indx(4), jj=1:indx(3))
  elemsd%N(ii, jj) = obj%temp(jj, ii, 1)
END DO

CALL LagrangeGradientEvalAll_Tetrahedron_( &
  order=order, x=quad%points(1:quad%txi, 1:nips), &
  xij=obj%xij(1:indx(1), 1:indx(2)), ans=obj%temp, dim1=indx(5), &
  dim2=indx(6), dim3=indx(7), refTetrahedron=refTet, &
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
END PROCEDURE TetrahedronH1LagFE_GetLocalElemShapeData

!----------------------------------------------------------------------------
!                               TetrahedronH1LagFE_GetLocalFacetElemShapeData
!----------------------------------------------------------------------------

MODULE PROCEDURE TetrahedronH1LagFE_GetLocalFacetElemShapeData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = &
                           "TetrahedronH1LagFE_GetLocalFacetElemShapeData()"
#endif

INTEGER(I4B) :: nips, tdof, indx(10), ii, jj, xidim, order

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%TetrahedronH1LagFE_GetLocalElemShapeData(elemsd=elemsd, quad=quad)

nips = GetTotalQuadraturePoints(obj=facetQuad)
order = MERGE(obj%anisoOrder(1), obj%order, obj%isAnisotropicOrder)
tdof = (order + 1) * (order + 2) / 2

xidim = obj%xidim - 1
CALL Elemsd_Allocate(obj=facetElemsd, nsd=obj%nsd, xidim=xidim, &
                     nns=tdof, nips=nips)

CALL GetQuadratureWeights_(obj=facetQuad, weights=facetElemsd%ws, &
                           tsize=nips)

! A degree-zero facet has one constant basis.
IF (order .EQ. 0) THEN
  facetElemsd%N(1, 1:nips) = 1.0_DFP
  facetElemsd%dNdXi(1, 1:xidim, 1:nips) = 0.0_DFP
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

CALL Reallocate(obj%xij, 3, tdof, isExpand=.TRUE., expandFactor=2_I4B)
CALL Reallocate(obj%facetCoeff, tdof, tdof, isExpand=.TRUE., &
                expandFactor=2_I4B)
CALL Reallocate(obj%temp, nips, tdof, 3, isExpand=.TRUE., expandFactor=2_I4B)

! The first three vertices of the reference tetrahedron, projected on
! the xy plane, form the reference triangle of the same domain.
CALL InterpolationPoint_Triangle_( &
  order=order, ipType=obj%ipType, ans=obj%xij, nrow=indx(1), &
  ncol=indx(2), layout="VEFC", xij=obj%refelemCoord(1:2, 1:3), &
  alpha=obj%alpha(1), beta=obj%beta(1), lambda=obj%lambda(1))

CALL LagrangeEvalAll_Triangle_( &
  order=order, x=facetQuad%points(1:facetQuad%txi, 1:nips), &
  xij=obj%xij(1:indx(1), 1:indx(2)), refTriangle=obj%refelemDomain, &
  ans=obj%temp(:, :, 1), nrow=indx(3), ncol=indx(4), &
  coeff=obj%facetCoeff(1:tdof, 1:tdof), firstCall=.TRUE., &
  basisType=obj%basisType(1), alpha=obj%alpha(1), beta=obj%beta(1), &
  lambda=obj%lambda(1))

DO CONCURRENT(ii=1:indx(4), jj=1:indx(3))
  facetElemsd%N(ii, jj) = obj%temp(jj, ii, 1)
END DO

CALL LagrangeGradientEvalAll_Triangle_( &
  order=order, x=facetQuad%points(1:facetQuad%txi, 1:nips), &
  xij=obj%xij(1:indx(1), 1:indx(2)), ans=obj%temp, dim1=indx(5), &
  dim2=indx(6), dim3=indx(7), refTriangle=obj%refelemDomain, &
  coeff=obj%facetCoeff(1:tdof, 1:tdof), firstCall=.FALSE., &
  basisType=obj%basisType(1), alpha=obj%alpha(1), beta=obj%beta(1), &
  lambda=obj%lambda(1))

CALL SWAP_(a=facetElemsd%dNdXi, b=obj%temp(1:indx(5), 1:indx(6), 1:indx(7)), &
           i1=2, i2=3, i3=1)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE TetrahedronH1LagFE_GetLocalFacetElemShapeData

!----------------------------------------------------------------------------
!                                   TetrahedronH1LagFE_GetGlobalElemShapeData
!----------------------------------------------------------------------------

MODULE PROCEDURE TetrahedronH1LagFE_GetGlobalElemShapeData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = &
                           "TetrahedronH1LagFE_GetGlobalElemShapeData()"
#endif

INTEGER(I4B) :: nns, nips, nsd, xidim, n1, n2, order, iedge, iface, nIn
INTEGER(I4B), ALLOCATABLE :: perm(:)
LOGICAL(LGT) :: isok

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
isok = (nns .NE. elemsd%nns) .AND. (order .GT. 2_I4B)

IF (.NOT. isok) THEN
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

! Each edge has order-1 interior functions after the four vertex
! functions. The edges are 1-2, 1-3, 1-4, 2-3, 2-4 and 3-4.
IF (obj%isEdgeOrient) THEN
  n2 = 4
  DO iedge = 1, 6
    n1 = n2 + 1
    n2 = n2 + order - 1
    IF (obj%edgeOrient(iedge) .EQ. -1_I4B) THEN
      CALL Reverse(ans=elemsd%N, r1=n1, r2=n2, c1=1, c2=elemsd%nips, dim=1)
      CALL Reverse(ans=elemsd%dNdXi, r1=n1, r2=n2, c1=1, &
                   c2=elemsd%xidim, d1=1, d2=elemsd%nips, dim=1)
      CALL Reverse(ans=elemsd%dNdXt, r1=n1, r2=n2, c1=1, c2=elemsd%nsd, &
                   d1=1, d2=elemsd%nips, dim=1)
    END IF
  END DO
END IF

! The interior functions of each face follow its global DOFs
IF (obj%isFaceOrient .AND. (order .GT. 3_I4B)) THEN
  ALLOCATE (perm((order - 1) * (order - 2) / 2))
  n2 = 4 + 6 * (order - 1)
  DO iface = 1, 4
    CALL obj%TetrahedronH1LagFE_GetFacePermutation( &
      localFaceNumber=iface, ans=perm, tsize=nIn)
    n1 = n2
    n2 = n2 + nIn
    elemsd%N(n1 + 1:n2, 1:nips) = elemsd%N(n1 + perm(1:nIn), 1:nips)
    elemsd%dNdXi(n1 + 1:n2, 1:xidim, 1:nips) = &
      elemsd%dNdXi(n1 + perm(1:nIn), 1:xidim, 1:nips)
    elemsd%dNdXt(n1 + 1:n2, 1:nsd, 1:nips) = &
      elemsd%dNdXt(n1 + perm(1:nIn), 1:nsd, 1:nips)
  END DO
  DEALLOCATE (perm)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE TetrahedronH1LagFE_GetGlobalElemShapeData

!----------------------------------------------------------------------------
!                              TetrahedronH1LagFE_GetGlobalFacetElemShapeData
!----------------------------------------------------------------------------

MODULE PROCEDURE TetrahedronH1LagFE_GetGlobalFacetElemShapeData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = &
                           "TetrahedronH1LagFE_GetGlobalFacetElemShapeData()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: faceCon(3, 4), nns, nips, nsd, xidim, order, ii, jj, &
                n1, n2, nIn
INTEGER(I4B), ALLOCATABLE :: perm(:)
REAL(DFP) :: face_xij(3, 3)
INTEGER(I4B) :: orient(3)
LOGICAL(LGT) :: isOrient

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%TetrahedronH1LagFE_GetGlobalElemShapeData( &
  elemsd=elemsd, geoElemsd=geoElemsd, xij=xij)

faceCon = FacetConnectivity_Tetrahedron(baseInterpol="LAGRANGE", &
                                        baseContinuity="H1")
nns = geoFacetElemsd%nns

#ifdef DEBUG_VER
isok = nns .EQ. 3_I4B
CALL AssertError1(isok, myName, &
                  "WIP, this routine currently works for nns .eq. 3 "// &
                  "for geoFacetElemsd")
#endif

nips = geoFacetElemsd%nips
nsd = geoFacetElemsd%nsd
xidim = geoFacetElemsd%xidim

face_xij = 0.0_DFP
face_xij(1:nsd, 1:nns) = xij(1:nsd, faceCon(1:3, localFaceNumber))

CALL Elemsd_Set(obj=facetElemsd, val=face_xij(1:nsd, 1:nns), &
                N=geoFacetElemsd%N(1:nns, 1:nips), &
                dNdXi=geoFacetElemsd%dNdXi(1:nns, 1:xidim, 1:nips))

CALL Elemsd_SetNormal(obj=facetElemsd)

! The facet functions follow the global DOFs of the facet, as the cell
! functions do (see TetrahedronH1LagFE_GetGlobalElemShapeData). Edges
! and faces have more than one interior function only above order 2.
order = MERGE(obj%anisoOrder(1), obj%order, obj%isAnisotropicOrder)
isOrient = (nns .NE. facetElemsd%nns) .AND. (order .GT. 2_I4B)

! Edge ii of the facet runs from facet vertex ii to ii + 1. Reverse its
! order-1 functions when it runs against the global direction.
IF (isOrient .AND. obj%isEdgeOrient) THEN
  CALL obj%TetrahedronH1LagFE_GetFacetEdgeOrient( &
    localFaceNumber=localFaceNumber, ans=orient, tsize=jj)
  n2 = 3
  DO ii = 1, 3
    n1 = n2 + 1
    n2 = n2 + order - 1
    IF (orient(ii) .EQ. -1_I4B) THEN
      CALL Reverse(ans=facetElemsd%N, r1=n1, r2=n2, c1=1, &
                   c2=facetElemsd%nips, dim=1)
      CALL Reverse(ans=facetElemsd%dNdXi, r1=n1, r2=n2, c1=1, &
                   c2=facetElemsd%xidim, d1=1, d2=facetElemsd%nips, dim=1)
      CALL Reverse(ans=facetElemsd%dNdXt, r1=n1, r2=n2, c1=1, &
                   c2=facetElemsd%nsd, d1=1, d2=facetElemsd%nips, dim=1)
    END IF
  END DO
END IF

! The interior functions of the face follow its global DOFs
IF (isOrient .AND. obj%isFaceOrient .AND. (order .GT. 3_I4B)) THEN
  ALLOCATE (perm((order - 1) * (order - 2) / 2))
  CALL obj%TetrahedronH1LagFE_GetFacePermutation( &
    localFaceNumber=localFaceNumber, ans=perm, tsize=nIn)
  n1 = 3 + 3 * (order - 1)
  n2 = n1 + nIn
  ii = facetElemsd%nips
  facetElemsd%N(n1 + 1:n2, 1:ii) = facetElemsd%N(n1 + perm(1:nIn), 1:ii)
  facetElemsd%dNdXi(n1 + 1:n2, :, 1:ii) = &
    facetElemsd%dNdXi(n1 + perm(1:nIn), :, 1:ii)
  facetElemsd%dNdXt(n1 + 1:n2, :, 1:ii) = &
    facetElemsd%dNdXt(n1 + perm(1:nIn), :, 1:ii)
  DEALLOCATE (perm)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE TetrahedronH1LagFE_GetGlobalFacetElemShapeData

!----------------------------------------------------------------------------
!                                     TetrahedronH1LagFE_GetEdgeElemShapeData
!----------------------------------------------------------------------------

MODULE PROCEDURE TetrahedronH1LagFE_GetEdgeElemShapeData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = &
                           "TetrahedronH1LagFE_GetEdgeElemShapeData()"
#endif

INTEGER(I4B) :: nips, tdof, order, nsd, ii, jj, indx(4)
REAL(DFP) :: xi1, xi2, t, js
REAL(DFP), ALLOCATABLE :: coeff(:, :)
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

order = MERGE(obj%anisoOrder(1), obj%order, obj%isAnisotropicOrder)

#ifdef DEBUG_VER
isok = order .GE. 1
CALL AssertError1(isok, myName, &
                  "The order should be at least 1, but it is "// &
                  ToString(order))
#endif

CALL obj%quadOpt%Line_GetQuadraturePoints(quad=quad)

nips = GetTotalQuadraturePoints(obj=quad)
tdof = order + 1
nsd = obj%nsd

CALL Elemsd_Allocate(obj=elemsd, nsd=nsd, xidim=1_I4B, nns=tdof, nips=nips)
CALL GetQuadratureWeights_(obj=quad, weights=elemsd%ws, tsize=nips)

CALL Reallocate(obj%xij, 3, tdof, isExpand=.TRUE., expandFactor=2_I4B)
CALL Reallocate(obj%temp, nips, tdof, 3, isExpand=.TRUE., expandFactor=2_I4B)
ALLOCATE (coeff(tdof, tdof))

! The quadrature points lie on the first edge of the reference cell,
! which runs along the first coordinate from xi1 to xi2.
xi1 = obj%refelemCoord(1, 1)
xi2 = obj%refelemCoord(1, 2)

CALL InterpolationPoint_Line_( &
  order=order, ipType=obj%ipType, layout="VEFC", &
  xij=obj%refelemCoord(1:1, 1:2), alpha=obj%alpha(1), beta=obj%beta(1), &
  lambda=obj%lambda(1), ans=obj%xij, nrow=indx(1), ncol=indx(2))

CALL LagrangeEvalAll_Line_( &
  order=order, xij=obj%xij(1:indx(1), 1:indx(2)), &
  x=quad%points(1:1, 1:nips), coeff=coeff, firstCall=.TRUE., &
  basisType=obj%basisType(1), alpha=obj%alpha(1), beta=obj%beta(1), &
  lambda=obj%lambda(1), ans=obj%temp(:, :, 1), nrow=indx(3), ncol=indx(4))

DO CONCURRENT(ii=1:indx(4), jj=1:indx(3))
  elemsd%N(ii, jj) = obj%temp(jj, ii, 1)
END DO

! The interior functions follow the global DOFs of the edge
isok = PRESENT(localEdgeNumber) .AND. (order .GT. 2) .AND. obj%isEdgeOrient
IF (isok) isok = obj%edgeOrient(localEdgeNumber) .EQ. math%minus_one_i
IF (isok) THEN
  DO jj = 1, nips
    elemsd%N(3:tdof, jj) = elemsd%N(tdof:3:-1, jj)
  END DO
END IF

! Map the points to the physical edge
js = NORM2(xij(1:nsd, 2) - xij(1:nsd, 1)) / (xi2 - xi1)
DO jj = 1, nips
  t = (quad%points(1, jj) - xi1) / (xi2 - xi1)
  elemsd%coord(1:nsd, jj) = (1.0_DFP - t) * xij(1:nsd, 1) + t * xij(1:nsd, 2)
  elemsd%js(jj) = js
END DO
elemsd%thickness(1:nips) = 1.0_DFP

DEALLOCATE (coeff)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE TetrahedronH1LagFE_GetEdgeElemShapeData

!----------------------------------------------------------------------------
!                                      TetrahedronH1LagFE_GetFacetEdgeOrient
!----------------------------------------------------------------------------

MODULE PROCEDURE TetrahedronH1LagFE_GetFacetEdgeOrient
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "TetrahedronH1LagFE_GetFacetEdgeOrient()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: ii, jj

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

tsize = 3

#ifdef DEBUG_VER
isok = (localFaceNumber .GE. 1) .AND. (localFaceNumber .LE. 4)
CALL AssertError1(isok, myName, &
                  "localFaceNumber should be from 1 to 4, but it is "// &
                  ToString(localFaceNumber))
isok = SIZE(ans) .GE. tsize
CALL AssertError1(isok, myName, &
                  "The size of ans is "//ToString(SIZE(ans))// &
                  ", but it should be at least "//ToString(tsize))
#endif

ans(1:tsize) = 1
IF (obj%isEdgeOrient) THEN
  DO ii = 1, tsize
    jj = faceEdge(ii, localFaceNumber)
    ans(ii) = SIGN(1_I4B, jj) * obj%edgeOrient(ABS(jj))
  END DO
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE TetrahedronH1LagFE_GetFacetEdgeOrient

!----------------------------------------------------------------------------
!                                      TetrahedronH1LagFE_GetFacePermutation
!----------------------------------------------------------------------------

MODULE PROCEDURE TetrahedronH1LagFE_GetFacePermutation
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "TetrahedronH1LagFE_GetFacePermutation()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: order, r, s, abc(3), ii, jj, kk, n0, indx(4)
REAL(DFP) :: corner(3, 3)
REAL(DFP), ALLOCATABLE :: loc(:, :), glb(:, :)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

order = MERGE(obj%anisoOrder(1), obj%order, obj%isAnisotropicOrder)
tsize = MAX((order - 1) * (order - 2) / 2, 0)

#ifdef DEBUG_VER
isok = SIZE(ans) .GE. tsize
CALL AssertError1(isok, myName, &
                  "The size of ans is "//ToString(SIZE(ans))// &
                  ", but it should be at least "//ToString(tsize))
#endif

DO ii = 1, tsize
  ans(ii) = ii
END DO

IF ((order .LT. 4_I4B) .OR. (.NOT. obj%isFaceOrient)) THEN
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

r = MODULO(obj%faceOrient(1, localFaceNumber), 3_I4B)
s = obj%faceOrient(2, localFaceNumber)

! Positions of the corners in the listing, smallest global node first,
! as in TetrahedronInterpolationUtility:OrientedFacet_Tetrahedron
abc(1) = r + 1
IF (s .GE. 0_I4B) THEN
  abc(2) = MODULO(r + 1_I4B, 3_I4B) + 1
  abc(3) = MODULO(r + 2_I4B, 3_I4B) + 1
ELSE
  abc(2) = MODULO(r + 2_I4B, 3_I4B) + 1
  abc(3) = MODULO(r + 1_I4B, 3_I4B) + 1
END IF

IF (ALL(abc .EQ. [1_I4B, 2_I4B, 3_I4B])) THEN
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

! Corners at order times the unit vectors give the nodes in barycentric
! lattice coordinates with respect to the listing
corner = 0.0_DFP
DO ii = 1, 3
  corner(ii, ii) = REAL(order, KIND=DFP)
END DO

kk = (order + 1) * (order + 2) / 2
ALLOCATE (loc(3, kk), glb(3, kk))

CALL InterpolationPoint_Triangle_( &
  order=order, ipType=ipopt%Equidistance, ans=loc, nrow=indx(1), &
  ncol=indx(2), layout="VEFC", xij=corner)

CALL InterpolationPoint_Triangle_( &
  order=order, ipType=ipopt%Equidistance, ans=glb, nrow=indx(3), &
  ncol=indx(4), layout="VEFC", xij=corner(1:3, abc))

n0 = indx(2) - tsize
DO kk = 1, tsize
  search: DO jj = 1, tsize
    IF (ALL(NINT(loc(1:3, n0 + jj)) .EQ. NINT(glb(1:3, n0 + kk)))) THEN
      ans(kk) = jj
      EXIT search
    END IF
  END DO search
END DO

DEALLOCATE (loc, glb)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE TetrahedronH1LagFE_GetFacePermutation

!----------------------------------------------------------------------------
!                                                                      Error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE TetrahedronH1LagrangeFEMethods

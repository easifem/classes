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

SUBMODULE(BasisOpt_Class) HexahedronH1HierarchicalFEMethods
USE Display_Method, ONLY: ToString
USE ElemshapeData_Method, ONLY: Elemsd_Allocate => ALLOCATE
USE ElemshapeData_Method, ONLY: Elemsd_Set => Set
USE ElemshapeData_Method, ONLY: Elemsd_SetNormal => SetNormal
USE HexahedronInterpolationUtility, ONLY: FacetConnectivity_Hexahedron
USE HexahedronInterpolationUtility, ONLY: HeirarchicalBasis_Hexahedron_
USE HexahedronInterpolationUtility, ONLY: &
  HeirarchicalBasisGradient_Hexahedron_
USE LineInterpolationUtility, ONLY: HeirarchicalBasis_Line_
USE LineInterpolationUtility, ONLY: HeirarchicalBasisGradient_Line_
USE LineInterpolationUtility, ONLY: QuadratureNumber_Line
USE LineInterpolationUtility, ONLY: QuadraturePoint_Line_
USE QuadrangleInterpolationUtility, ONLY: HeirarchicalBasis_Quadrangle_
USE QuadrangleInterpolationUtility, ONLY: &
  HeirarchicalBasisGradient_Quadrangle_
USE QuadraturePoint_Method, ONLY: GetPoints
USE QuadraturePoint_Method, ONLY: GetQuadratureWeights_
USE QuadraturePoint_Method, ONLY: GetTotalQuadraturePoints
USE QuadraturePoint_Method, ONLY: QuadPoint_Initiate => Initiate
USE ReallocateUtility, ONLY: Reallocate
USE SwapUtility, ONLY: SWAP_
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "BasisOpt_Class@HexahedronH1HierarchicalFEMethods.F90"
#endif

! Cell direction of each edge. The edges are 1-2, 1-4, 1-5, 2-3, 2-6,
! 3-4, 3-7, 4-8, 5-6, 5-8, 6-7 and 7-8.
INTEGER(I4B), PARAMETER :: edgeAxis(12) = [1, 2, 3, 2, 3, 1, 3, 3, 1, 2, &
                                           2, 1]

! Cell edge on each edge of a face. Face edge k runs from face vertex k to
! the next one. A negative number means that the cell edge runs the other
! way.
INTEGER(I4B), PARAMETER :: faceEdge(4, 6) = RESHAPE( &
                           [2, -6, -4, -1, 9, 11, 12, -10, 3, 10, -8, -2, &
                            4, 7, -11, -5, 1, 5, -9, -3, 6, 8, -12, -7], &
                           [4, 6])

CONTAINS

!----------------------------------------------------------------------------
!                                     HexahedronH1HieFE_GetLocalElemShapeData
!----------------------------------------------------------------------------

MODULE PROCEDURE HexahedronH1HieFE_GetLocalElemShapeData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = &
                           "HexahedronH1HieFE_GetLocalElemShapeData()"
#endif

INTEGER(I4B) :: nips, tdof, indx(5), ii, jj

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

nips = GetTotalQuadraturePoints(obj=quad)
tdof = obj%GetTotalDOF()

CALL Elemsd_Allocate(obj=elemsd, nsd=obj%nsd, xidim=obj%xidim, &
                     nns=tdof, nips=nips)

CALL GetQuadratureWeights_(obj=quad, weights=elemsd%ws, tsize=nips)

CALL Reallocate(obj%temp, nips, tdof, 3, isExpand=.TRUE., expandFactor=2_I4B)

CALL HeirarchicalBasis_Hexahedron_( &
  cellOrder=obj%cellOrder, faceOrder=obj%faceOrder, &
  edgeOrder=obj%edgeOrder, xij=GetPoints(quad), &
  ans=obj%temp(:, :, 1), nrow=indx(1), ncol=indx(2), &
  edgeOrient=obj%edgeOrient, faceOrient=obj%faceOrient)

DO CONCURRENT(ii=1:indx(2), jj=1:indx(1))
  elemsd%N(ii, jj) = obj%temp(jj, ii, 1)
END DO

CALL HeirarchicalBasisGradient_Hexahedron_( &
  cellOrder=obj%cellOrder, faceOrder=obj%faceOrder, &
  edgeOrder=obj%edgeOrder, xij=GetPoints(quad), &
  ans=obj%temp, dim1=indx(3), dim2=indx(4), dim3=indx(5), &
  edgeOrient=obj%edgeOrient, faceOrient=obj%faceOrient)

CALL SWAP_(a=elemsd%dNdXi, b=obj%temp(1:indx(3), 1:indx(4), 1:indx(5)), &
           i1=2, i2=3, i3=1)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE HexahedronH1HieFE_GetLocalElemShapeData

!----------------------------------------------------------------------------
!                                    HexahedronH1HieFE_GetGlobalElemShapeData
!----------------------------------------------------------------------------

MODULE PROCEDURE HexahedronH1HieFE_GetGlobalElemShapeData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = &
                           "HexahedronH1HieFE_GetGlobalElemShapeData()"
#endif

INTEGER(I4B) :: nns, nips, nsd, xidim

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

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE HexahedronH1HieFE_GetGlobalElemShapeData

!----------------------------------------------------------------------------
!                                HexahedronH1HieFE_GetLocalFacetElemShapeData
!----------------------------------------------------------------------------

MODULE PROCEDURE HexahedronH1HieFE_GetLocalFacetElemShapeData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = &
                           "HexahedronH1HieFE_GetLocalFacetElemShapeData()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: nips, tdof, indx(5), ii, jj, p, q, ord(4), orient(4)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = (localFaceNumber .GE. 1) .AND. (localFaceNumber .LE. 6)
CALL AssertError1(isok, myName, &
                  "localFaceNumber should be from 1 to 6, but it is "// &
                  ToString(localFaceNumber))
#endif

CALL obj%HexahedronH1HieFE_GetLocalElemShapeData(elemsd=elemsd, quad=quad)

p = obj%faceOrder(1, localFaceNumber)
q = obj%faceOrder(2, localFaceNumber)

! Orders of the face edges, and their orientation along the face
DO ii = 1, 4
  jj = faceEdge(ii, localFaceNumber)
  ord(ii) = obj%edgeOrder(ABS(jj))
  orient(ii) = SIGN(1_I4B, jj) * obj%edgeOrient(ABS(jj))
END DO

nips = GetTotalQuadraturePoints(obj=facetQuad)
tdof = 4 + SUM(ord - 1) + (p - 1) * (q - 1)

CALL Elemsd_Allocate(obj=facetElemsd, nsd=obj%nsd, xidim=obj%xidim - 1, &
                     nns=tdof, nips=nips)

CALL GetQuadratureWeights_(obj=facetQuad, weights=facetElemsd%ws, &
                           tsize=nips)

CALL Reallocate(obj%temp, nips, tdof, 3, isExpand=.TRUE., expandFactor=2_I4B)

! In the reference quadrangle pe3, qe2, pe4 and qe1 are the edges 1-2,
! 2-3, 3-4 and 4-1
CALL HeirarchicalBasis_Quadrangle_( &
  pb=p, qb=q, pe3=ord(1), pe4=ord(3), qe1=ord(4), qe2=ord(2), &
  xij=GetPoints(facetQuad), pe3Orient=orient(1), &
  pe4Orient=orient(3), qe1Orient=orient(4), qe2Orient=orient(2), &
  faceOrient=obj%faceOrient(1:3, localFaceNumber), &
  ans=obj%temp(:, :, 1), nrow=indx(1), ncol=indx(2))

DO CONCURRENT(ii=1:indx(2), jj=1:indx(1))
  facetElemsd%N(ii, jj) = obj%temp(jj, ii, 1)
END DO

CALL HeirarchicalBasisGradient_Quadrangle_( &
  pb=p, qb=q, pe3=ord(1), pe4=ord(3), qe1=ord(4), qe2=ord(2), &
  xij=GetPoints(facetQuad), pe3Orient=orient(1), &
  pe4Orient=orient(3), qe1Orient=orient(4), qe2Orient=orient(2), &
  faceOrient=obj%faceOrient(1:3, localFaceNumber), &
  ans=obj%temp, dim1=indx(3), dim2=indx(4), dim3=indx(5))

CALL SWAP_(a=facetElemsd%dNdXi, &
           b=obj%temp(1:indx(3), 1:indx(4), 1:indx(5)), i1=2, i2=3, i3=1)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE HexahedronH1HieFE_GetLocalFacetElemShapeData

!----------------------------------------------------------------------------
!                               HexahedronH1HieFE_GetGlobalFacetElemShapeData
!----------------------------------------------------------------------------

MODULE PROCEDURE HexahedronH1HieFE_GetGlobalFacetElemShapeData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = &
                           "HexahedronH1HieFE_GetGlobalFacetElemShapeData()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: faceCon(4, 6), nns, nips, nsd, xidim
REAL(DFP) :: face_xij(3, 4)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%HexahedronH1HieFE_GetGlobalElemShapeData( &
  elemsd=elemsd, geoElemsd=geoElemsd, xij=xij)

faceCon = FacetConnectivity_Hexahedron(baseInterpol="HIERARCHY", &
                                       baseContinuity="H1")
nns = geoFacetElemsd%nns

#ifdef DEBUG_VER
isok = nns .EQ. 4_I4B
CALL AssertError1(isok, myName, &
                  "WIP, this routine currently works for nns .eq. 4 "// &
                  "for geoFacetElemsd")
#endif

nips = geoFacetElemsd%nips
nsd = geoFacetElemsd%nsd
xidim = geoFacetElemsd%xidim

face_xij = 0.0_DFP
face_xij(1:nsd, 1:nns) = xij(1:nsd, faceCon(1:4, localFaceNumber))

CALL Elemsd_Set(obj=facetElemsd, val=face_xij(1:nsd, 1:nns), &
                N=geoFacetElemsd%N(1:nns, 1:nips), &
                dNdXi=geoFacetElemsd%dNdXi(1:nns, 1:xidim, 1:nips))

CALL Elemsd_SetNormal(obj=facetElemsd)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE HexahedronH1HieFE_GetGlobalFacetElemShapeData

!----------------------------------------------------------------------------
!                                      HexahedronH1HieFE_GetEdgeElemShapeData
!----------------------------------------------------------------------------

MODULE PROCEDURE HexahedronH1HieFE_GetEdgeElemShapeData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = &
                           "HexahedronH1HieFE_GetEdgeElemShapeData()"
LOGICAL(LGT) :: isok
#endif

REAL(DFP), PARAMETER :: lineCoord(1, 2) = RESHAPE( &
                        [-1.0_DFP, 1.0_DFP], [1, 2])

INTEGER(I4B) :: ax, order, tdof, nips, nsd, ii, jj, indx(3), qorder(3), &
                qtype(3), qnips(3)
REAL(DFP) :: t, js, qalpha(3), qbeta(3), qlambda(3)
REAL(DFP), ALLOCATABLE :: x(:)
LOGICAL(LGT) :: isOrder

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = (localEdgeNumber .GE. 1) .AND. (localEdgeNumber .LE. 12)
CALL AssertError1(isok, myName, &
                  "localEdgeNumber should be from 1 to 12, but it is "// &
                  ToString(localEdgeNumber))
#endif

ax = edgeAxis(localEdgeNumber)
order = obj%edgeOrder(localEdgeNumber)

#ifdef DEBUG_VER
isok = order .GE. 1
CALL AssertError1(isok, myName, &
                  "The order should be at least 1, but it is "// &
                  ToString(order))
#endif

CALL obj%quadOpt%GetParam( &
  isOrder=isOrder, order=qorder, nips=qnips, quadratureType=qtype, &
  alpha=qalpha, beta=qbeta, lambda=qlambda)

nips = qnips(ax)
IF (isOrder) nips = QuadratureNumber_Line(order=qorder(ax), &
                                          quadType=qtype(ax))

CALL QuadPoint_Initiate(obj=quad, tXi=1_I4B, tpoints=nips)
CALL QuadraturePoint_Line_( &
  nips=[nips], quadType=qtype(ax), layout="INCREASING", xij=lineCoord, &
  alpha=qalpha(ax), beta=qbeta(ax), lambda=qlambda(ax), ans=quad%points, &
  nrow=indx(1), ncol=indx(2))

tdof = order + 1
nsd = obj%nsd

CALL Elemsd_Allocate(obj=elemsd, nsd=nsd, xidim=1_I4B, nns=tdof, nips=nips)
CALL GetQuadratureWeights_(obj=quad, weights=elemsd%ws, tsize=nips)

CALL Reallocate(obj%temp, nips, tdof, 3, isExpand=.TRUE., expandFactor=2_I4B)

CALL HeirarchicalBasis_Line_( &
  order=order, xij=GetPoints(quad), refLine="BIUNIT", &
  orient=obj%edgeOrient(localEdgeNumber), ans=obj%temp(:, :, 1), &
  nrow=indx(1), ncol=indx(2))

DO CONCURRENT(ii=1:tdof, jj=1:nips)
  elemsd%N(ii, jj) = obj%temp(jj, ii, 1)
END DO

CALL HeirarchicalBasisGradient_Line_( &
  order=order, xij=GetPoints(quad), refLine="BIUNIT", &
  orient=obj%edgeOrient(localEdgeNumber), ans=obj%temp, &
  dim1=indx(1), dim2=indx(2), dim3=indx(3))

DO CONCURRENT(ii=1:tdof, jj=1:nips)
  elemsd%dNdXi(ii, 1, jj) = obj%temp(jj, ii, 1)
END DO

! Map the points to the physical edge
js = 0.5_DFP * NORM2(xij(1:nsd, 2) - xij(1:nsd, 1))
x = GetPoints(quad, dim=1)
DO jj = 1, nips
  t = 0.5_DFP * (1.0_DFP + x(jj))
  elemsd%coord(1:nsd, jj) = (1.0_DFP - t) * xij(1:nsd, 1) + t * xij(1:nsd, 2)
  elemsd%js(jj) = js
END DO
elemsd%thickness(1:nips) = 1.0_DFP

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE HexahedronH1HieFE_GetEdgeElemShapeData

!----------------------------------------------------------------------------
!                                                                      Error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE HexahedronH1HierarchicalFEMethods

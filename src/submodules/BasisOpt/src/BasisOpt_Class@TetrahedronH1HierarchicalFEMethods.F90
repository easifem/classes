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

SUBMODULE(BasisOpt_Class) TetrahedronH1HierarchicalFEMethods
USE Display_Method, ONLY: ToString
USE ElemshapeData_Method, ONLY: Elemsd_Allocate => ALLOCATE
USE ElemshapeData_Method, ONLY: Elemsd_Set => Set
USE ElemshapeData_Method, ONLY: Elemsd_SetNormal => SetNormal
USE LineInterpolationUtility, ONLY: HeirarchicalBasis_Line_
USE LineInterpolationUtility, ONLY: HeirarchicalBasisGradient_Line_
USE QuadraturePoint_Method, ONLY: GetPoints
USE QuadraturePoint_Method, ONLY: GetQuadratureWeights_
USE QuadraturePoint_Method, ONLY: GetTotalQuadraturePoints
USE ReallocateUtility, ONLY: Reallocate
USE SwapUtility, ONLY: SWAP_
USE TetrahedronInterpolationUtility, ONLY: FacetConnectivity_Tetrahedron
USE TetrahedronInterpolationUtility, ONLY: HeirarchicalBasis_Tetrahedron_
USE TetrahedronInterpolationUtility, ONLY: &
  HeirarchicalBasisGradient_Tetrahedron_
USE TriangleInterpolationUtility, ONLY: HeirarchicalBasis_Triangle_
USE TriangleInterpolationUtility, ONLY: HeirarchicalBasisGradient_Triangle_
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "BasisOpt_Class@TetrahedronH1HierarchicalFEMethods.F90"
#endif

! Cell edge on each edge of a face. The faces are 1-3-2, 1-2-4, 1-4-3 and
! 2-3-4, the edges 1-2, 1-3, 1-4, 2-3, 2-4 and 3-4. Face edge k runs from
! face vertex k to the next one. A negative number means that the cell
! edge runs the other way.
INTEGER(I4B), PARAMETER :: faceEdge(3, 4) = RESHAPE( &
                           [2, -4, -1, 1, 5, -3, 3, -6, -2, 4, 6, -5], &
                           [3, 4])

CONTAINS

!----------------------------------------------------------------------------
!                                    TetrahedronH1HieFE_GetLocalElemShapeData
!----------------------------------------------------------------------------

MODULE PROCEDURE TetrahedronH1HieFE_GetLocalElemShapeData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = &
                           "TetrahedronH1HieFE_GetLocalElemShapeData()"
#endif

INTEGER(I4B) :: nips, tdof, indx(5), ii, jj
CHARACTER(6) :: refTet

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

nips = GetTotalQuadraturePoints(obj=quad)
tdof = obj%GetTotalDOF()

CALL Elemsd_Allocate(obj=elemsd, nsd=obj%nsd, xidim=obj%xidim, &
                     nns=tdof, nips=nips)

CALL GetQuadratureWeights_(obj=quad, weights=elemsd%ws, tsize=nips)

! Base needs the full name of the reference tetrahedron.
refTet = "BIUNIT"
IF (obj%refelemDomain .EQ. "U") refTet = "UNIT"

CALL Reallocate(obj%temp, nips, tdof, 3, isExpand=.TRUE., expandFactor=2_I4B)

CALL HeirarchicalBasis_Tetrahedron_( &
  order=obj%cellOrder(1), pe1=obj%edgeOrder(1), pe2=obj%edgeOrder(2), &
  pe3=obj%edgeOrder(3), pe4=obj%edgeOrder(4), pe5=obj%edgeOrder(5), &
  pe6=obj%edgeOrder(6), ps1=obj%faceOrder(1, 1), &
  ps2=obj%faceOrder(1, 2), ps3=obj%faceOrder(1, 3), &
  ps4=obj%faceOrder(1, 4), xij=GetPoints(quad), &
  refTetrahedron=refTet, ans=obj%temp(:, :, 1), &
  nrow=indx(1), ncol=indx(2), faceOrient=obj%faceOrient, &
  edgeOrient=obj%edgeOrient)

DO CONCURRENT(ii=1:indx(2), jj=1:indx(1))
  elemsd%N(ii, jj) = obj%temp(jj, ii, 1)
END DO

CALL HeirarchicalBasisGradient_Tetrahedron_( &
  order=obj%cellOrder(1), pe1=obj%edgeOrder(1), pe2=obj%edgeOrder(2), &
  pe3=obj%edgeOrder(3), pe4=obj%edgeOrder(4), pe5=obj%edgeOrder(5), &
  pe6=obj%edgeOrder(6), ps1=obj%faceOrder(1, 1), &
  ps2=obj%faceOrder(1, 2), ps3=obj%faceOrder(1, 3), &
  ps4=obj%faceOrder(1, 4), xij=GetPoints(quad), &
  refTetrahedron=refTet, ans=obj%temp, dim1=indx(3), &
  dim2=indx(4), dim3=indx(5), faceOrient=obj%faceOrient, &
  edgeOrient=obj%edgeOrient)

CALL SWAP_(a=elemsd%dNdXi, b=obj%temp(1:indx(3), 1:indx(4), 1:indx(5)), &
           i1=2, i2=3, i3=1)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE TetrahedronH1HieFE_GetLocalElemShapeData

!----------------------------------------------------------------------------
!                                   TetrahedronH1HieFE_GetGlobalElemShapeData
!----------------------------------------------------------------------------

MODULE PROCEDURE TetrahedronH1HieFE_GetGlobalElemShapeData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = &
                           "TetrahedronH1HieFE_GetGlobalElemShapeData()"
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
END PROCEDURE TetrahedronH1HieFE_GetGlobalElemShapeData

!----------------------------------------------------------------------------
!                               TetrahedronH1HieFE_GetLocalFacetElemShapeData
!----------------------------------------------------------------------------

MODULE PROCEDURE TetrahedronH1HieFE_GetLocalFacetElemShapeData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = &
                           "TetrahedronH1HieFE_GetLocalFacetElemShapeData()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: nips, tdof, indx(5), ii, jj, kk, p, n1, n2, n0, ord(3), &
                orient(3)
INTEGER(I4B), ALLOCATABLE :: col(:)
REAL(DFP), ALLOCATABLE :: sgn(:)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = (localFaceNumber .GE. 1) .AND. (localFaceNumber .LE. 4)
CALL AssertError1(isok, myName, &
                  "localFaceNumber should be from 1 to 4, but it is "// &
                  ToString(localFaceNumber))
#endif

CALL obj%TetrahedronH1HieFE_GetLocalElemShapeData(elemsd=elemsd, quad=quad)

p = obj%faceOrder(1, localFaceNumber)

! Orders of the face edges, and their orientation along the face
DO ii = 1, 3
  jj = faceEdge(ii, localFaceNumber)
  ord(ii) = obj%edgeOrder(ABS(jj))
  orient(ii) = SIGN(1_I4B, jj) * obj%edgeOrient(ABS(jj))
END DO

nips = GetTotalQuadraturePoints(obj=facetQuad)
n0 = 3 + SUM(ord - 1)
tdof = n0 + (p - 1) * (p - 2) / 2

CALL Elemsd_Allocate(obj=facetElemsd, nsd=obj%nsd, xidim=obj%xidim - 1, &
                     nns=tdof, nips=nips)

CALL GetQuadratureWeights_(obj=facetQuad, weights=facetElemsd%ws, &
                           tsize=nips)

! Function ii of the face is sgn(ii) times triangle function col(ii).
! Let a, b, c be the vertices of the face in global order, l the
! barycentric coordinates and K the kernels. Interior function (n1, n2)
! of the tetrahedron face has K(n1-1, l_b-l_a) * K(n2-1, l_c-l_a), but
! triangle function (k1, k2) has K(k1-1, l_a-l_c) * K(k2-1, l_b-l_a).
! So k1 = n2, k2 = n1, and the sign is (-1)**(n2-1).
ALLOCATE (col(tdof), sgn(tdof))
col(1:n0) = [(ii, ii=1, n0)]
sgn = 1.0_DFP
ii = n0
DO n1 = 1, p - 2
  DO n2 = 1, p - 1 - n1
    ii = ii + 1
    col(ii) = n0 + (n2 - 1) * (p - 1) - n2 * (n2 - 1) / 2 + n1
    IF (MOD(n2, 2_I4B) .EQ. 0) sgn(ii) = -1.0_DFP
  END DO
END DO

CALL Reallocate(obj%temp, nips, tdof, 3, isExpand=.TRUE., expandFactor=2_I4B)

CALL HeirarchicalBasis_Triangle_( &
  order=p, pe1=ord(1), pe2=ord(2), pe3=ord(3), &
  xij=GetPoints(facetQuad), refTriangle=obj%refelemDomain, &
  edgeOrient1=orient(1), edgeOrient2=orient(2), edgeOrient3=orient(3), &
  faceOrient=obj%faceOrient(1:2, localFaceNumber), &
  ans=obj%temp(:, :, 1), nrow=indx(1), ncol=indx(2))

DO CONCURRENT(ii=1:tdof, jj=1:nips)
  facetElemsd%N(ii, jj) = sgn(ii) * obj%temp(jj, col(ii), 1)
END DO

CALL HeirarchicalBasisGradient_Triangle_( &
  order=p, pe1=ord(1), pe2=ord(2), pe3=ord(3), &
  xij=GetPoints(facetQuad), edgeOrient1=orient(1), &
  edgeOrient2=orient(2), edgeOrient3=orient(3), &
  faceOrient=obj%faceOrient(1:2, localFaceNumber), &
  refTriangle=obj%refelemDomain, ans=obj%temp, tsize1=indx(3), &
  tsize2=indx(4), tsize3=indx(5))

DO CONCURRENT(ii=1:tdof, kk=1:2, jj=1:nips)
  facetElemsd%dNdXi(ii, kk, jj) = sgn(ii) * obj%temp(jj, col(ii), kk)
END DO

DEALLOCATE (col, sgn)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE TetrahedronH1HieFE_GetLocalFacetElemShapeData

!----------------------------------------------------------------------------
!                              TetrahedronH1HieFE_GetGlobalFacetElemShapeData
!----------------------------------------------------------------------------

MODULE PROCEDURE TetrahedronH1HieFE_GetGlobalFacetElemShapeData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = &
                           "TetrahedronH1HieFE_GetGlobalFacetElemShapeData()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: faceCon(3, 4), nns, nips, nsd, xidim
REAL(DFP) :: face_xij(3, 3)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%TetrahedronH1HieFE_GetGlobalElemShapeData( &
  elemsd=elemsd, geoElemsd=geoElemsd, xij=xij)

faceCon = FacetConnectivity_Tetrahedron(baseInterpol="HIERARCHY", &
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

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE TetrahedronH1HieFE_GetGlobalFacetElemShapeData

!----------------------------------------------------------------------------
!                                     TetrahedronH1HieFE_GetEdgeElemShapeData
!----------------------------------------------------------------------------

MODULE PROCEDURE TetrahedronH1HieFE_GetEdgeElemShapeData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = &
                           "TetrahedronH1HieFE_GetEdgeElemShapeData()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: order, tdof, nips, nsd, ii, jj, indx(3)
REAL(DFP) :: xi1, side, t, js
REAL(DFP), ALLOCATABLE :: x(:)
CHARACTER(6) :: refLine

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = (localEdgeNumber .GE. 1) .AND. (localEdgeNumber .LE. 6)
CALL AssertError1(isok, myName, &
                  "localEdgeNumber should be from 1 to 6, but it is "// &
                  ToString(localEdgeNumber))
#endif

order = obj%edgeOrder(localEdgeNumber)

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

! The quadrature points lie on the first edge of the reference cell,
! which runs along the first coordinate.
refLine = "BIUNIT"
IF (obj%refelemDomain .EQ. "U") refLine = "UNIT"
xi1 = obj%refelemCoord(1, 1)
side = obj%refelemCoord(1, 2) - xi1

CALL Reallocate(obj%temp, nips, tdof, 3, isExpand=.TRUE., expandFactor=2_I4B)

CALL HeirarchicalBasis_Line_( &
  order=order, xij=GetPoints(quad), refLine=refLine, &
  orient=obj%edgeOrient(localEdgeNumber), ans=obj%temp(:, :, 1), &
  nrow=indx(1), ncol=indx(2))

DO CONCURRENT(ii=1:tdof, jj=1:nips)
  elemsd%N(ii, jj) = obj%temp(jj, ii, 1)
END DO

CALL HeirarchicalBasisGradient_Line_( &
  order=order, xij=GetPoints(quad), refLine=refLine, &
  orient=obj%edgeOrient(localEdgeNumber), ans=obj%temp, &
  dim1=indx(1), dim2=indx(2), dim3=indx(3))

DO CONCURRENT(ii=1:tdof, jj=1:nips)
  elemsd%dNdXi(ii, 1, jj) = obj%temp(jj, ii, 1)
END DO

! Map the points to the physical edge
js = NORM2(xij(1:nsd, 2) - xij(1:nsd, 1)) / side
x = GetPoints(quad, dim=1)
DO jj = 1, nips
  t = (x(jj) - xi1) / side
  elemsd%coord(1:nsd, jj) = (1.0_DFP - t) * xij(1:nsd, 1) + t * xij(1:nsd, 2)
  elemsd%js(jj) = js
END DO
elemsd%thickness(1:nips) = 1.0_DFP

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE TetrahedronH1HieFE_GetEdgeElemShapeData

!----------------------------------------------------------------------------
!                                                                       Error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE TetrahedronH1HierarchicalFEMethods

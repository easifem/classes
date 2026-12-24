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

SUBMODULE(BasisOpt_Class) HexahedronH1LagrangeFEMethods
USE Display_Method, ONLY: ToString
USE ElemshapeData_Method, ONLY: Elemsd_Allocate => ALLOCATE
USE ElemshapeData_Method, ONLY: Elemsd_Set => Set
USE ElemshapeData_Method, ONLY: Elemsd_SetNormal => SetNormal
USE HexahedronInterpolationUtility, ONLY: FacetConnectivity_Hexahedron
USE HexahedronInterpolationUtility, ONLY: IJK2VEFC_Hexahedron
USE InputUtility, ONLY: Input
USE LineInterpolationUtility, ONLY: InterpolationPoint_Line_
USE LineInterpolationUtility, ONLY: LagrangeEvalAll_Line_
USE LineInterpolationUtility, ONLY: LagrangeGradientEvalAll_Line_
USE LineInterpolationUtility, ONLY: QuadratureNumber_Line
USE LineInterpolationUtility, ONLY: QuadraturePoint_Line_
USE QuadrangleInterpolationUtility, ONLY: IJ2VEFC_Quadrangle_AntiClockwise
USE QuadraturePoint_Method, ONLY: GetPoints
USE QuadraturePoint_Method, ONLY: GetQuadratureWeights_
USE QuadraturePoint_Method, ONLY: GetTotalQuadraturePoints
USE QuadraturePoint_Method, ONLY: QuadPoint_Initiate => Initiate
USE ReallocateUtility, ONLY: Reallocate
USE ReverseUtility, ONLY: Reverse
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "BasisOpt_Class@HexahedronH1LagrangeFEMethods.F90"
#endif

! Cell direction of each edge. The edges are 1-2, 1-4, 1-5, 2-3, 2-6,
! 3-4, 3-7, 4-8, 5-6, 5-8, 6-7 and 7-8.
INTEGER(I4B), PARAMETER :: edgeAxis(12) = [1, 2, 3, 2, 3, 1, 3, 3, 1, 2, &
                                           2, 1]

! Cell direction of face directions 1 and 2, for each face. Face
! direction 1 runs from face vertex 1 to 2, direction 2 from 1 to 4.
INTEGER(I4B), PARAMETER :: faceAxis(2, 6) = RESHAPE( &
                           [2, 1, 1, 2, 3, 2, 2, 3, 1, 3, 1, 3], [2, 6])

! Cell edge of each facet edge, for each face of
! FacetConnectivity_Hexahedron. Facet edge ii runs from face vertex ii
! to ii + 1. The sign is negative when it runs against the cell edge.
INTEGER(I4B), PARAMETER :: faceEdge(4, 6) = RESHAPE( &
                           [2, -6, -4, -1, 9, 11, 12, -10, 3, 10, -8, -2, &
                            4, 7, -11, -5, 1, 5, -9, -3, 6, 8, -12, -7], &
                           [4, 6])

CONTAINS

!----------------------------------------------------------------------------
!                                     HexahedronH1LagFE_GetLocalElemShapeData
!----------------------------------------------------------------------------

MODULE PROCEDURE HexahedronH1LagFE_GetLocalElemShapeData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = &
                           "HexahedronH1LagFE_GetLocalElemShapeData()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: nips, tdof, ord(3)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

nips = GetTotalQuadraturePoints(obj=quad)
tdof = obj%GetTotalDOF()
ord = GetOrders(obj)

#ifdef DEBUG_VER
isok = tdof .EQ. PRODUCT(ord + 1)
CALL AssertError1(isok, myName, &
                  "obj%GetTotalDOF() is "//ToString(tdof)// &
                  ", but the orders give "//ToString(PRODUCT(ord + 1)))
#endif

CALL Elemsd_Allocate(obj=elemsd, nsd=obj%nsd, xidim=obj%xidim, &
                     nns=tdof, nips=nips)

CALL GetQuadratureWeights_(obj=quad, weights=elemsd%ws, tsize=nips)

! A degree-zero cell has one constant basis and no lattice vertices.
IF (ALL(ord .EQ. 0)) THEN
  elemsd%N(1, 1:nips) = 1.0_DFP
  elemsd%dNdXi(1, 1:obj%xidim, 1:nips) = 0.0_DFP
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

CALL GetCellShapes(obj=obj, x=GetPoints(quad), p=ord(1), &
                   q=ord(2), r=ord(3), nips=nips, elemsd=elemsd)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE HexahedronH1LagFE_GetLocalElemShapeData

!----------------------------------------------------------------------------
!                                HexahedronH1LagFE_GetLocalFacetElemShapeData
!----------------------------------------------------------------------------

MODULE PROCEDURE HexahedronH1LagFE_GetLocalFacetElemShapeData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = &
                           "HexahedronH1LagFE_GetLocalFacetElemShapeData()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: nips, tdof, xidim, ord(3), a, b, ii, jj, kk, ips
REAL(DFP) :: lo, hi
REAL(DFP), ALLOCATABLE :: na(:, :), nb(:, :), dna(:, :), dnb(:, :), &
                          lattice(:, :)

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

CALL obj%HexahedronH1LagFE_GetLocalElemShapeData(elemsd=elemsd, quad=quad)

nips = GetTotalQuadraturePoints(obj=facetQuad)
ord = GetOrders(obj)
a = ord(faceAxis(1, localFaceNumber))
b = ord(faceAxis(2, localFaceNumber))
tdof = (a + 1) * (b + 1)

xidim = obj%xidim - 1
CALL Elemsd_Allocate(obj=facetElemsd, nsd=obj%nsd, xidim=xidim, &
                     nns=tdof, nips=nips)

CALL GetQuadratureWeights_(obj=facetQuad, weights=facetElemsd%ws, &
                           tsize=nips)

! A degree-zero facet has one constant basis.
IF (MAX(a, b) .EQ. 0) THEN
  facetElemsd%N(1, 1:nips) = 1.0_DFP
  facetElemsd%dNdXi(1, 1:xidim, 1:nips) = 0.0_DFP
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

! The reference quadrangle has the side length of the reference cube
lo = obj%refelemCoord(1, 1)
hi = obj%refelemCoord(1, 2)

ALLOCATE (na(nips, a + 1), dna(nips, a + 1), nb(nips, b + 1), &
          dnb(nips, b + 1), lattice(2, tdof))

CALL GetLineShapes(obj=obj, order=a, idir=faceAxis(1, localFaceNumber), &
                   x=GetPoints(facetQuad, dim=1), lo=lo, hi=hi, n=na, dn=dna)
CALL GetLineShapes(obj=obj, order=b, idir=faceAxis(2, localFaceNumber), &
                   x=GetPoints(facetQuad, dim=2), lo=lo, hi=hi, n=nb, dn=dnb)

CALL GetFaceLattice(p=a, q=b, lattice=lattice)

DO ips = 1, nips
  DO kk = 1, tdof
    ii = NINT(lattice(1, kk), I4B)
    jj = NINT(lattice(2, kk), I4B)
    facetElemsd%N(kk, ips) = na(ips, ii) * nb(ips, jj)
    facetElemsd%dNdXi(kk, 1, ips) = dna(ips, ii) * nb(ips, jj)
    facetElemsd%dNdXi(kk, 2, ips) = na(ips, ii) * dnb(ips, jj)
  END DO
END DO

DEALLOCATE (na, dna, nb, dnb, lattice)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE HexahedronH1LagFE_GetLocalFacetElemShapeData

!----------------------------------------------------------------------------
!                                    HexahedronH1LagFE_GetGlobalElemShapeData
!----------------------------------------------------------------------------

MODULE PROCEDURE HexahedronH1LagFE_GetGlobalElemShapeData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = &
                           "HexahedronH1LagFE_GetGlobalElemShapeData()"
#endif

INTEGER(I4B) :: nns, nips, nsd, xidim, n1, n2, ord(3), iedge, iface, nIn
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

ord = GetOrders(obj)

! Edges and faces have interior functions only if every order is
! positive. An edge or a face has two of them only if an order is above 2.
isok = (nns .NE. elemsd%nns) .AND. (MAXVAL(ord) .GT. 2_I4B) .AND. &
       (MINVAL(ord) .GT. 0_I4B)

IF (.NOT. isok) THEN
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

! Each edge has ord(edgeAxis) - 1 interior functions after the eight
! vertex functions.
IF (obj%isEdgeOrient) THEN
  n2 = 8
  DO iedge = 1, 12
    n1 = n2 + 1
    n2 = n2 + ord(edgeAxis(iedge)) - 1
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
IF (obj%isFaceOrient) THEN
  ALLOCATE (perm((MAXVAL(ord) - 1)**2))
  n2 = 8 + 4 * (SUM(ord) - 3)
  DO iface = 1, 6
    CALL obj%HexahedronH1LagFE_GetFacePermutation( &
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
END PROCEDURE HexahedronH1LagFE_GetGlobalElemShapeData

!----------------------------------------------------------------------------
!                               HexahedronH1LagFE_GetGlobalFacetElemShapeData
!----------------------------------------------------------------------------

MODULE PROCEDURE HexahedronH1LagFE_GetGlobalFacetElemShapeData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = &
                           "HexahedronH1LagFE_GetGlobalFacetElemShapeData()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: faceCon(4, 6), nns, nips, nsd, xidim, ord(3), nEdge(4), &
                ii, jj, n1, n2, nIn
INTEGER(I4B), ALLOCATABLE :: perm(:)
REAL(DFP) :: face_xij(3, 4)
INTEGER(I4B) :: orient(4)
LOGICAL(LGT) :: isOrient

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%HexahedronH1LagFE_GetGlobalElemShapeData( &
  elemsd=elemsd, geoElemsd=geoElemsd, xij=xij)

faceCon = FacetConnectivity_Hexahedron(baseInterpol="LAGRANGE", &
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

! The facet functions follow the global DOFs of the facet, as the cell
! functions do (see HexahedronH1LagFE_GetGlobalElemShapeData).
ord = GetOrders(obj)
isOrient = (nns .NE. facetElemsd%nns) .AND. (MAXVAL(ord) .GT. 2_I4B) .AND. &
           (MINVAL(ord) .GT. 0_I4B)

! Facet edge ii runs from face vertex ii to ii + 1. Edges 1 and 3 run
! along face direction 1, edges 2 and 4 along face direction 2.
nEdge(1) = ord(faceAxis(1, localFaceNumber)) - 1
nEdge(2) = ord(faceAxis(2, localFaceNumber)) - 1
nEdge(3) = nEdge(1)
nEdge(4) = nEdge(2)

! Reverse the functions of an edge that runs against its global direction
IF (isOrient .AND. obj%isEdgeOrient) THEN
  CALL obj%HexahedronH1LagFE_GetFacetEdgeOrient( &
    localFaceNumber=localFaceNumber, ans=orient, tsize=jj)
  n2 = 4
  DO ii = 1, 4
    n1 = n2 + 1
    n2 = n2 + nEdge(ii)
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
IF (isOrient .AND. obj%isFaceOrient) THEN
  ALLOCATE (perm((MAXVAL(ord) - 1)**2))
  CALL obj%HexahedronH1LagFE_GetFacePermutation( &
    localFaceNumber=localFaceNumber, ans=perm, tsize=nIn)
  n1 = 4 + SUM(nEdge)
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
END PROCEDURE HexahedronH1LagFE_GetGlobalFacetElemShapeData

!----------------------------------------------------------------------------
!                                      HexahedronH1LagFE_GetEdgeElemShapeData
!----------------------------------------------------------------------------

MODULE PROCEDURE HexahedronH1LagFE_GetEdgeElemShapeData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = &
                           "HexahedronH1LagFE_GetEdgeElemShapeData()"
#endif

INTEGER(I4B) :: ax, ord(3), order, tdof, nips, nsd, jj, nrow, ncol, &
                qorder(3), qtype(3), qnips(3)
REAL(DFP) :: lo, hi, t, js, lineCoord(1, 2), qalpha(3), qbeta(3), &
             qlambda(3)
REAL(DFP), ALLOCATABLE :: n(:, :), dn(:, :), x(:)
LOGICAL(LGT) :: isok, isOrder

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
IF (PRESENT(localEdgeNumber)) THEN
  isok = (localEdgeNumber .GE. 1) .AND. (localEdgeNumber .LE. 12)
  CALL AssertError1(isok, myName, &
                    "localEdgeNumber should be from 1 to 12, but it is "// &
                    ToString(localEdgeNumber))
END IF
#endif

IF (PRESENT(localEdgeNumber)) THEN
  ax = edgeAxis(localEdgeNumber)
ELSE
  ax = Input(default=1_I4B, option=idir)
END IF

ord = GetOrders(obj)
order = ord(ax)

#ifdef DEBUG_VER
isok = (ax .GE. 1) .AND. (ax .LE. 3)
CALL AssertError1(isok, myName, &
                  "idir should be from 1 to 3, but it is "//ToString(ax))

isok = order .GE. 1
CALL AssertError1(isok, myName, &
                  "The order should be at least 1, but it is "// &
                  ToString(order))
#endif

! The line is the side of the reference cube along x. It takes the
! quadrature rule of direction ax.
CALL obj%quadOpt%GetParam( &
  isOrder=isOrder, order=qorder, nips=qnips, quadratureType=qtype, &
  alpha=qalpha, beta=qbeta, lambda=qlambda)

nips = qnips(ax)
IF (isOrder) nips = QuadratureNumber_Line(order=qorder(ax), &
                                          quadType=qtype(ax))

lo = obj%refelemCoord(1, 1)
hi = obj%refelemCoord(1, 2)
lineCoord(1, 1:2) = [lo, hi]

CALL QuadPoint_Initiate(obj=quad, tXi=1_I4B, tpoints=nips)
CALL QuadraturePoint_Line_( &
  nips=[nips], quadType=qtype(ax), layout="INCREASING", xij=lineCoord, &
  alpha=qalpha(ax), beta=qbeta(ax), lambda=qlambda(ax), ans=quad%points, &
  nrow=nrow, ncol=ncol)

tdof = order + 1
nsd = obj%nsd

CALL Elemsd_Allocate(obj=elemsd, nsd=nsd, xidim=1_I4B, nns=tdof, nips=nips)
CALL GetQuadratureWeights_(obj=quad, weights=elemsd%ws, tsize=nips)

ALLOCATE (n(nips, tdof), dn(nips, tdof))
x = GetPoints(quad, dim=1)
CALL GetLineShapes(obj=obj, order=order, idir=ax, x=x, &
                   lo=lo, hi=hi, n=n, dn=dn)

! The line nodes are in increasing order. VEFC puts the two ends first.
DO jj = 1, nips
  elemsd%N(1, jj) = n(jj, 1)
  elemsd%N(2, jj) = n(jj, tdof)
  elemsd%N(3:tdof, jj) = n(jj, 2:tdof - 1)
  elemsd%dNdXi(1, 1, jj) = dn(jj, 1)
  elemsd%dNdXi(2, 1, jj) = dn(jj, tdof)
  elemsd%dNdXi(3:tdof, 1, jj) = dn(jj, 2:tdof - 1)
END DO

! The interior functions follow the global DOFs of the edge
isok = PRESENT(localEdgeNumber) .AND. (order .GT. 2) .AND. obj%isEdgeOrient
IF (isok) isok = obj%edgeOrient(localEdgeNumber) .EQ. math%minus_one_i
IF (isok) THEN
  CALL Reverse(ans=elemsd%N, r1=3, r2=tdof, c1=1, c2=nips, dim=1)
  CALL Reverse(ans=elemsd%dNdXi, r1=3, r2=tdof, c1=1, c2=1, d1=1, &
               d2=nips, dim=1)
END IF

! Map the points to the physical edge
js = NORM2(xij(1:nsd, 2) - xij(1:nsd, 1)) / (hi - lo)
DO jj = 1, nips
  t = (x(jj) - lo) / (hi - lo)
  elemsd%coord(1:nsd, jj) = (1.0_DFP - t) * xij(1:nsd, 1) + t * xij(1:nsd, 2)
  elemsd%js(jj) = js
END DO
elemsd%thickness(1:nips) = 1.0_DFP

DEALLOCATE (n, dn)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE HexahedronH1LagFE_GetEdgeElemShapeData

!----------------------------------------------------------------------------
!                                      HexahedronH1LagFE_GetFacetEdgeOrient
!----------------------------------------------------------------------------

MODULE PROCEDURE HexahedronH1LagFE_GetFacetEdgeOrient
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "HexahedronH1LagFE_GetFacetEdgeOrient()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: ii, jj

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

tsize = 4

#ifdef DEBUG_VER
isok = (localFaceNumber .GE. 1) .AND. (localFaceNumber .LE. 6)
CALL AssertError1(isok, myName, &
                  "localFaceNumber should be from 1 to 6, but it is "// &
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
END PROCEDURE HexahedronH1LagFE_GetFacetEdgeOrient

!----------------------------------------------------------------------------
!                                        HexahedronH1LagFE_GetFacePermutation
!----------------------------------------------------------------------------

MODULE PROCEDURE HexahedronH1LagFE_GetFacePermutation
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "HexahedronH1LagFE_GetFacePermutation()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: ord(3), a, b, p, q, n0, kk, ii, jj, st(2), orient(3)
INTEGER(I4B), ALLOCATABLE :: indx(:, :)
REAL(DFP), ALLOCATABLE :: loc(:, :), glb(:, :)
LOGICAL(LGT) :: isSwap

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

! Orders along the two directions of the face quadrangle
ord = GetOrders(obj)
a = ord(faceAxis(1, localFaceNumber))
b = ord(faceAxis(2, localFaceNumber))

tsize = MAX(a - 1, 0) * MAX(b - 1, 0)
IF (MINVAL(ord) .LT. 1) tsize = 0

#ifdef DEBUG_VER
isok = SIZE(ans) .GE. tsize
CALL AssertError1(isok, myName, &
                  "SIZE(ans) should be at least "//ToString(tsize)// &
                  ", but it is "//ToString(SIZE(ans)))
#endif

DO ii = 1, tsize
  ans(ii) = ii
END DO

orient = 1
IF (obj%isFaceOrient) orient = obj%faceOrient(1:3, localFaceNumber)

IF ((tsize .LT. 2) .OR. ALL(orient .EQ. 1)) THEN
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

! Orders along the two global directions of the face
isSwap = orient(3) .EQ. math%minus_one_i
p = MERGE(b, a, isSwap)
q = MERGE(a, b, isSwap)

! The interior nodes come after the 4 vertices and the 2 (a + b) - 4
! edge nodes
n0 = 2 * (a + b)

ALLOCATE (loc(2, (a + 1) * (b + 1)), glb(2, (a + 1) * (b + 1)), &
          indx(a + 1, b + 1))
CALL GetFaceLattice(p=a, q=b, lattice=loc)
CALL GetFaceLattice(p=p, q=q, lattice=glb)

! indx(i, j) is the interior node of the face quadrangle at (i, j)
indx = 0
DO kk = 1, tsize
  indx(NINT(loc(1, n0 + kk), I4B), NINT(loc(2, n0 + kk), I4B)) = kk
END DO

DO kk = 1, tsize
  st = NINT(glb(1:2, n0 + kk), I4B)
  ii = MERGE(st(2), st(1), isSwap)
  jj = MERGE(st(1), st(2), isSwap)
  IF (orient(1) .EQ. math%minus_one_i) ii = a + 2 - ii
  IF (orient(2) .EQ. math%minus_one_i) jj = b + 2 - jj
  ans(kk) = indx(ii, jj)
END DO

DEALLOCATE (loc, glb, indx)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE HexahedronH1LagFE_GetFacePermutation

!----------------------------------------------------------------------------
!                                                                   GetOrders
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-18
! summary: Orders of the hexahedron in the x, y and z directions

PURE FUNCTION GetOrders(obj) RESULT(ans)
  CLASS(BasisOpt_), INTENT(IN) :: obj
  !! Basis options object.
  INTEGER(I4B) :: ans(3)
  !! Orders in the x, y and z directions.

  IF (obj%isAnisotropicOrder) THEN
    ans = obj%anisoOrder(1:3)
  ELSE
    ans = obj%order
  END IF
END FUNCTION GetOrders

!----------------------------------------------------------------------------
!                                                               GetLineShapes
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-18
! summary: Line Lagrange functions and derivatives at the points `x`
!
! The nodes are the interpolation points of order `order` on `[lo, hi]`,
! in increasing order. Order zero gives one constant function.

SUBROUTINE GetLineShapes(obj, order, idir, x, lo, hi, n, dn)
  CLASS(BasisOpt_), INTENT(IN) :: obj
  !! Basis options object.
  INTEGER(I4B), INTENT(IN) :: order
  !! Order of the line functions.
  INTEGER(I4B), INTENT(IN) :: idir
  !! Cell direction; it selects the basis type and Jacobi parameters.
  REAL(DFP), INTENT(IN) :: x(:)
  !! Coordinates of the points.
  REAL(DFP), INTENT(IN) :: lo, hi
  !! Ends of the line.
  REAL(DFP), INTENT(INOUT) :: n(:, :)
  !! Values, n(point, function), at least (SIZE(x), order + 1).
  REAL(DFP), INTENT(INOUT) :: dn(:, :)
  !! Derivatives, dn(point, function), at least (SIZE(x), order + 1).

  REAL(DFP) :: xnode(1, order + 1), xpt(1, SIZE(x)), lineCoord(1, 2)
  REAL(DFP) :: dtemp(SIZE(x), order + 1, 1)
  INTEGER(I4B) :: dims(3), npt

  npt = SIZE(x)

  IF (order .EQ. 0) THEN
    n(1:npt, 1) = 1.0_DFP
    dn(1:npt, 1) = 0.0_DFP
    RETURN
  END IF

  lineCoord(1, 1:2) = [lo, hi]
  xpt(1, 1:npt) = x

  CALL InterpolationPoint_Line_( &
    order=order, ipType=obj%ipType, layout="INCREASING", xij=lineCoord, &
    alpha=obj%alpha(idir), beta=obj%beta(idir), lambda=obj%lambda(idir), &
    ans=xnode, nrow=dims(1), ncol=dims(2))

  CALL LagrangeEvalAll_Line_( &
    order=order, x=xpt, xij=xnode, basisType=obj%basisType(idir), &
    alpha=obj%alpha(idir), beta=obj%beta(idir), lambda=obj%lambda(idir), &
    ans=n, nrow=dims(1), ncol=dims(2))

  CALL LagrangeGradientEvalAll_Line_( &
    order=order, x=xpt, xij=xnode, basisType=obj%basisType(idir), &
    alpha=obj%alpha(idir), beta=obj%beta(idir), lambda=obj%lambda(idir), &
    ans=dtemp, dim1=dims(1), dim2=dims(2), dim3=dims(3))

  dn(1:npt, 1:order + 1) = dtemp(1:npt, 1:order + 1, 1)
END SUBROUTINE GetLineShapes

!----------------------------------------------------------------------------
!                                                               GetCellShapes
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-18
! summary: Hexahedron shapes of orders `p`, `q` and `r` at the points `x`
!
! Each function is the product of a line function in x, one in y and one
! in z. The functions have the VEFC layout of
! `InterpolationPoint_Hexahedron_`, which orders the tensor grid with
! `IJK2VEFC_Hexahedron`. The reference hexahedron has its sides along the
! axes.

SUBROUTINE GetCellShapes(obj, x, p, q, r, nips, elemsd)
  CLASS(BasisOpt_), INTENT(IN) :: obj
  !! Basis options object.
  REAL(DFP), INTENT(IN) :: x(:, :)
  !! Points on the reference hexahedron, shape (3, nips).
  INTEGER(I4B), INTENT(IN) :: p, q, r
  !! Orders in x, y and z.
  INTEGER(I4B), INTENT(IN) :: nips
  !! Number of points.
  TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
  !! Shape data, already allocated. The routine sets `N` and `dNdXi`.

  REAL(DFP) :: nx(nips, p + 1), ny(nips, q + 1), nz(nips, r + 1)
  REAL(DFP) :: dnx(nips, p + 1), dny(nips, q + 1), dnz(nips, r + 1)
  REAL(DFP), ALLOCATABLE :: lattice(:, :)
  INTEGER(I4B) :: ii, jj, kk, ll, ips, tdof

  tdof = (p + 1) * (q + 1) * (r + 1)

  ! The sides start at vertex 1 and end at vertices 2, 4 and 5
  CALL GetLineShapes(obj=obj, order=p, idir=1, x=x(1, 1:nips), &
                     lo=obj%refelemCoord(1, 1), hi=obj%refelemCoord(1, 2), &
                     n=nx, dn=dnx)
  CALL GetLineShapes(obj=obj, order=q, idir=2, x=x(2, 1:nips), &
                     lo=obj%refelemCoord(2, 1), hi=obj%refelemCoord(2, 4), &
                     n=ny, dn=dny)
  CALL GetLineShapes(obj=obj, order=r, idir=3, x=x(3, 1:nips), &
                     lo=obj%refelemCoord(3, 1), hi=obj%refelemCoord(3, 5), &
                     n=nz, dn=dnz)

  CALL GetCellLattice(p=p, q=q, r=r, lattice=lattice)

  DO ips = 1, nips
    DO ll = 1, tdof
      ii = NINT(lattice(1, ll), I4B)
      jj = NINT(lattice(2, ll), I4B)
      kk = NINT(lattice(3, ll), I4B)
      elemsd%N(ll, ips) = nx(ips, ii) * ny(ips, jj) * nz(ips, kk)
      elemsd%dNdXi(ll, 1, ips) = dnx(ips, ii) * ny(ips, jj) * nz(ips, kk)
      elemsd%dNdXi(ll, 2, ips) = nx(ips, ii) * dny(ips, jj) * nz(ips, kk)
      elemsd%dNdXi(ll, 3, ips) = nx(ips, ii) * ny(ips, jj) * dnz(ips, kk)
    END DO
  END DO

  DEALLOCATE (lattice)
END SUBROUTINE GetCellShapes

!----------------------------------------------------------------------------
!                                                              GetCellLattice
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Lattice indices of the hexahedron nodes in VEFC order
!
! Column `j` of `lattice` holds the indices `(i, j, k)` of local node `j`
! in the tensor grid of orders `p`, `q` and `r`. Each index starts at 1.
! The order is the one of `IJK2VEFC_Hexahedron`. The entries are whole
! numbers stored as reals.

SUBROUTINE GetCellLattice(p, q, r, lattice)
  INTEGER(I4B), INTENT(IN) :: p, q, r
  !! Orders in x, y and z.
  REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: lattice(:, :)
  !! Lattice indices, shape (3, (p + 1)(q + 1)(r + 1)).

  REAL(DFP), ALLOCATABLE :: xindx(:, :, :), yindx(:, :, :), zindx(:, :, :)
  INTEGER(I4B) :: ii, jj, kk

  ALLOCATE (xindx(p + 1, q + 1, r + 1), yindx(p + 1, q + 1, r + 1), &
            zindx(p + 1, q + 1, r + 1))
  CALL Reallocate(lattice, 3, (p + 1) * (q + 1) * (r + 1))

  DO kk = 1, r + 1
    DO jj = 1, q + 1
      DO ii = 1, p + 1
        xindx(ii, jj, kk) = REAL(ii, DFP)
        yindx(ii, jj, kk) = REAL(jj, DFP)
        zindx(ii, jj, kk) = REAL(kk, DFP)
      END DO
    END DO
  END DO

  CALL IJK2VEFC_Hexahedron(xi=xindx, eta=yindx, zeta=zindx, temp=lattice, &
                           p=p, q=q, r=r)

  DEALLOCATE (xindx, yindx, zindx)
END SUBROUTINE GetCellLattice

!----------------------------------------------------------------------------
!                                                              GetFaceLattice
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Lattice indices of the nodes of a face quadrangle in VEFC order
!
! Column `k` of `lattice` holds the indices `(i, j)` of node `k` in the
! tensor grid of orders `p` and `q`. Each index starts at 1. The order is
! the one of `IJ2VEFC_Quadrangle_AntiClockwise` from vertex 1. If an
! order is zero, the first index runs fastest. The entries are whole
! numbers stored as reals.

SUBROUTINE GetFaceLattice(p, q, lattice)
  INTEGER(I4B), INTENT(IN) :: p, q
  !! Orders along the two directions of the quadrangle.
  REAL(DFP), INTENT(INOUT) :: lattice(:, :)
  !! Lattice indices, shape (2, (p + 1)(q + 1)).

  REAL(DFP) :: xindx(p + 1, q + 1), yindx(p + 1, q + 1)
  INTEGER(I4B) :: ii, jj, tsize

  DO jj = 1, q + 1
    DO ii = 1, p + 1
      xindx(ii, jj) = REAL(ii, DFP)
      yindx(ii, jj) = REAL(jj, DFP)
    END DO
  END DO

  IF (MIN(p, q) .GT. 0) THEN
    CALL IJ2VEFC_Quadrangle_AntiClockwise( &
      xi=xindx, eta=yindx, temp=lattice, p=p, q=q, startNode=1_I4B)
  ELSE
    tsize = (p + 1) * (q + 1)
    lattice(1, 1:tsize) = RESHAPE(xindx, [tsize])
    lattice(2, 1:tsize) = RESHAPE(yindx, [tsize])
  END IF
END SUBROUTINE GetFaceLattice

!----------------------------------------------------------------------------
!                                                                      Error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE HexahedronH1LagrangeFEMethods

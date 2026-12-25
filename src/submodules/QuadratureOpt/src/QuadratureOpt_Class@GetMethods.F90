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

SUBMODULE(QuadratureOpt_Class) GetMethods
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeElemNameOpt
USE Display_Method, ONLY: ToString
USE HexahedronInterpolationUtility, ONLY: FacetConnectivity_Hexahedron
USE HexahedronInterpolationUtility, ONLY: QuadratureNumber_Hexahedron
USE HexahedronInterpolationUtility, ONLY: QuadraturePoint_Hexahedron_
USE LineInterpolationUtility, ONLY: QuadratureNumber_Line
USE LineInterpolationUtility, ONLY: QuadraturePoint_Line_
USE MappingUtility, ONLY: BarycentricCoordTriangle_
USE MappingUtility, ONLY: FromBiUnitLine2Segment_
USE MappingUtility, ONLY: FromBiUnitQuadrangle2Quadrangle_
USE QuadrangleInterpolationUtility, ONLY: FacetConnectivity_Quadrangle
USE QuadrangleInterpolationUtility, ONLY: QuadratureNumber_Quadrangle
USE QuadrangleInterpolationUtility, ONLY: QuadraturePoint_Quadrangle_
USE QuadraturePoint_Method, ONLY: GetPoints
USE QuadraturePoint_Method, ONLY: GetQuadraturePoints_
USE QuadraturePoint_Method, ONLY: GetQuadratureWeights_
USE QuadraturePoint_Method, ONLY: GetTotalQuadraturePoints
USE QuadraturePoint_Method, ONLY: QuadPoint_Initiate => Initiate
USE QuadraturePoint_Method, ONLY: QuadPoint_Set => Set
USE ReferenceElement_Method, ONLY: RefCoord_
USE TetrahedronInterpolationUtility, ONLY: FacetConnectivity_Tetrahedron
USE TetrahedronInterpolationUtility, ONLY: QuadratureNumber_Tetrahedron
USE TetrahedronInterpolationUtility, ONLY: QuadraturePoint_Tetrahedron_
USE TriangleInterpolationUtility, ONLY: FacetConnectivity_Triangle
USE TriangleInterpolationUtility, ONLY: QuadratureNumber_Triangle
USE TriangleInterpolationUtility, ONLY: QuadraturePoint_Triangle_

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "QuadratureOpt_Class@GetMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                            GetVertexCoord
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Get the vertices of the element that holds the points
!
! Returns `refelemCoord` if the caller set it.
! Otherwise returns the vertices of the reference element of type
! `topoType` in the domain `refelemDomain`. Unused entries are zero.

PURE FUNCTION GetVertexCoord(obj, topoType) RESULT(ans)
  CLASS(QuadratureOpt_), INTENT(IN) :: obj
  !! the quadrature options
  INTEGER(I4B), INTENT(IN) :: topoType
  !! topology of the element
  REAL(DFP) :: ans(3, 8)
  !! coordinates, one column per vertex

  INTEGER(I4B) :: nrow, ncol

  ans = obj%refelemCoord
  IF (obj%isRefelemCoord) RETURN

  CALL RefCoord_(elemType=topoType, refElem=obj%refelemDomain, ans=ans, &
                 nrow=nrow, ncol=ncol)
END FUNCTION GetVertexCoord

!----------------------------------------------------------------------------
!                                                                   GetParam
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetParam
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetParam()"
#endif

INTEGER(I4B) :: nrow, ncol

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (PRESENT(isHomogeneous)) isHomogeneous = obj%isHomogeneous
IF (PRESENT(nsd)) nsd = obj%nsd
IF (PRESENT(topoType)) topoType = obj%topoType
IF (PRESENT(isOrder)) isOrder = obj%isOrder
IF (PRESENT(isNips)) isNips = obj%isNips

IF (PRESENT(quadratureType)) quadratureType(1:3) = obj%quadratureType
IF (PRESENT(quadratureType1)) quadratureType1 = obj%quadratureType(1)
IF (PRESENT(quadratureType2)) quadratureType2 = obj%quadratureType(2)
IF (PRESENT(quadratureType3)) quadratureType3 = obj%quadratureType(3)

IF (PRESENT(order)) order(1:3) = obj%order
IF (PRESENT(order1)) order1 = obj%order(1)
IF (PRESENT(order2)) order2 = obj%order(2)
IF (PRESENT(order3)) order3 = obj%order(3)

IF (PRESENT(nips)) nips(1:3) = obj%nips(1:3)
IF (PRESENT(nips1)) nips1 = obj%nips(1)
IF (PRESENT(nips2)) nips2 = obj%nips(2)
IF (PRESENT(nips3)) nips3 = obj%nips(3)

IF (PRESENT(alpha)) alpha(1:3) = obj%alpha
IF (PRESENT(alpha1)) alpha1 = obj%alpha(1)
IF (PRESENT(alpha2)) alpha2 = obj%alpha(2)
IF (PRESENT(alpha3)) alpha3 = obj%alpha(3)

IF (PRESENT(beta)) beta(1:3) = obj%beta
IF (PRESENT(beta1)) beta1 = obj%beta(1)
IF (PRESENT(beta2)) beta2 = obj%beta(2)
IF (PRESENT(beta3)) beta3 = obj%beta(3)

IF (PRESENT(lambda)) lambda(1:3) = obj%lambda
IF (PRESENT(lambda1)) lambda1 = obj%lambda(1)
IF (PRESENT(lambda2)) lambda2 = obj%lambda(2)
IF (PRESENT(lambda3)) lambda3 = obj%lambda(3)

IF (PRESENT(xidim)) xidim = obj%xidim
IF (PRESENT(refelemDomain)) refelemDomain = obj%refelemDomain

IF (PRESENT(refelemCoord)) THEN
  nrow = MIN(SIZE(refelemCoord, 1), 3)
  ncol = MIN(SIZE(refelemCoord, 2), 8)
  refelemCoord(1:nrow, 1:ncol) = obj%refelemCoord(1:nrow, 1:ncol)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_GetParam

!----------------------------------------------------------------------------
!                                                     Line_GetQuadraturePoint
!----------------------------------------------------------------------------

MODULE PROCEDURE Line_GetQuadraturePoints
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "Line_GetQuadraturePoints()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: nips(1), nrow, ncol
REAL(DFP) :: xij(3, 8)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = obj%isOrder .AND. obj%isNips
IF (isok) THEN
  CALL AssertError1(math%no, myName, &
                    "Both isOrder and isNips is set.")
END IF
#endif

IF (obj%isOrder) THEN
  nips(1) = QuadratureNumber_Line(order=obj%order(1), &
                                  quadtype=obj%quadratureType(1))
ELSE
  nips(1) = obj%nips(1)
END IF

#ifdef DEBUG_VER
isok = obj%xidim .NE. 0
CALL AssertError1(isok, myName, &
                  "obj%xidim is zero.")
#endif

CALL QuadPoint_Initiate(obj=quad, txi=obj%xidim, tpoints=nips(1))

xij = GetVertexCoord(obj, TypeElemNameOpt%line)

CALL QuadraturePoint_Line_( &
  nips=nips, quadType=obj%quadratureType(1), layout="INCREASING", &
  xij=xij(1:obj%xidim, 1:2), alpha=obj%alpha(1), &
  beta=obj%beta(1), lambda=obj%lambda(1), ans=quad%points, &
  nrow=nrow, ncol=ncol)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE Line_GetQuadraturePoints

!----------------------------------------------------------------------------
!                                                Line_GetFacetQuadraturePoint
!----------------------------------------------------------------------------

MODULE PROCEDURE Line_GetFacetQuadraturePoints
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "Line_GetFacetQuadraturePoints()"
LOGICAL(LGT) :: isok
#endif

REAL(DFP), PARAMETER :: origin(1, 1) = 0.0_DFP
REAL(DFP) :: xij(3, 8)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = obj%xidim .NE. 0
CALL AssertError1(isok, myName, &
                  "obj%xidim is zero.")

isok = (localFaceNumber .EQ. 1) .OR. (localFaceNumber .EQ. 2)
CALL AssertError1(isok, myName, &
                  "localFaceNumber should be 1 or 2.")
#endif

! The facet is an end point of the line, so the rule has one point
xij = GetVertexCoord(obj, TypeElemNameOpt%line)
CALL QuadPoint_Set( &
  obj=quad, weights=[1.0_DFP], &
  points=xij(1:obj%xidim, localFaceNumber:localFaceNumber))
CALL QuadPoint_Set(obj=facetQuad, weights=[1.0_DFP], points=origin)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE Line_GetFacetQuadraturePoints

!----------------------------------------------------------------------------
!                                                 Triangle_GetQuadraturePoint
!----------------------------------------------------------------------------

MODULE PROCEDURE Triangle_GetQuadraturePoints
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "Triangle_GetQuadraturePoints()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: nips(1), nrow, ncol
REAL(DFP) :: xij(3, 8)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = obj%isOrder .AND. obj%isNips
IF (isok) THEN
  CALL AssertError1(math%no, myName, &
                    "Both isOrder and isNips is set.")
END IF
#endif

IF (obj%isOrder) THEN
  nips(1) = QuadratureNumber_Triangle(order=obj%order(1), &
                                      quadtype=obj%quadratureType(1))
ELSE
  nips(1) = obj%nips(1)
END IF

#ifdef DEBUG_VER
isok = obj%xidim .NE. 0
CALL AssertError1(isok, myName, &
                  "obj%xidim is zero")
#endif

CALL QuadPoint_Initiate(obj=quad, tXi=obj%xidim, tpoints=nips(1))

xij = GetVertexCoord(obj, TypeElemNameOpt%triangle)

! nips, quadType, refTriangle, xij, ans, nrow, ncol
CALL QuadraturePoint_Triangle_( &
  nips=nips, quadType=obj%quadratureType(1), refTriangle=obj%refelemDomain, &
  xij=xij(1:obj%xidim, 1:3), ans=quad%points, nrow=nrow, ncol=ncol)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE Triangle_GetQuadraturePoints

!----------------------------------------------------------------------------
!                                            Triangle_GetFacetQuadraturePoint
!----------------------------------------------------------------------------

MODULE PROCEDURE Triangle_GetFacetQuadraturePoints
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "Triangle_GetFacetQuadraturePoints()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: nips(1), nrow, ncol, faceCon(2, 3)
REAL(DFP) :: x1(3), x2(3), xij(3, 8)
REAL(DFP), PARAMETER :: reflineCoord(1, 2) = &
                        RESHAPE([-1.0_DFP, 1.0_DFP], [1, 2])

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = obj%isOrder .AND. obj%isNips
IF (isok) THEN
  CALL AssertError1(math%no, myName, &
                    "Both isOrder and isNips is set.")
END IF
#endif

nips(1) = obj%nips(1)
IF (obj%isOrder) THEN
  nips(1) = QuadratureNumber_Line(order=obj%order(1), &
                                  quadtype=obj%quadratureType(1))
END IF

#ifdef DEBUG_VER
isok = obj%xidim .NE. 0
CALL AssertError1(isok, myName, &
                  "obj%xidim is zero.")
#endif

CALL QuadPoint_Initiate(obj=quad, tXi=obj%xidim, tpoints=nips(1))
CALL QuadPoint_Initiate(obj=facetQuad, tXi=1_I4B, tpoints=nips(1))

!! Get quadrature points on [-1, 1]
CALL QuadraturePoint_Line_( &
  nips=nips, quadType=obj%quadratureType(1), layout="INCREASING", &
  xij=reflineCoord, alpha=obj%alpha(1), beta=obj%beta(1), &
  lambda=obj%lambda(1), ans=facetQuad%points, nrow=nrow, ncol=ncol)

xij = GetVertexCoord(obj, TypeElemNameOpt%triangle)
facecon(1:2, 1:3) = FacetConnectivity_Triangle()
x1(1:obj%xidim) = xij(1:obj%xidim, facecon(1, localFaceNumber))
x2(1:obj%xidim) = xij(1:obj%xidim, facecon(2, localFaceNumber))

! Map quadrature points from[-1, 1] to the face of quadrangle
CALL FromBiUnitLine2Segment_( &
  xin=GetPoints(facetQuad, dim=1), x1=x1(1:obj%xidim), &
  x2=x2(1:obj%xidim), ans=quad%points, nrow=nrow, ncol=ncol)

! Get weights from faceQuad to quad
CALL GetQuadratureWeights_( &
  obj=facetQuad, weights=quad%points(obj%xidim + 1, :), tsize=ncol)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE Triangle_GetFacetQuadraturePoints

!----------------------------------------------------------------------------
!                                            Tetrahedron_GetQuadraturePoints
!----------------------------------------------------------------------------

MODULE PROCEDURE Tetrahedron_GetQuadraturePoints
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "Tetrahedron_GetQuadraturePoints()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B), PARAMETER :: nsd = 3
INTEGER(I4B) :: nrow, ncol
REAL(DFP) :: xij(3, 8)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = .NOT. (obj%isOrder .AND. obj%isNips)
CALL AssertError1(isok, myName, "Both isOrder and isNips are set.")

isok = obj%xidim .EQ. nsd
CALL AssertError1(isok, myName, &
                  "obj%xidim should be 3, but it is "//ToString(obj%xidim))
#endif

xij = GetVertexCoord(obj, TypeElemNameOpt%tetrahedron)

IF (obj%isOrder) THEN
  ! The tensor product rule above degree 21 needs more columns
  ncol = QuadratureNumber_Tetrahedron(order=obj%order(1), &
                                      quadType=obj%quadratureType(1))
  CALL QuadPoint_Initiate(obj=quad, tXi=nsd, tpoints=ncol)

  CALL QuadraturePoint_Tetrahedron_( &
    order=obj%order(1), quadType=obj%quadratureType(1), &
    refTetrahedron=obj%refelemDomain, xij=xij(1:nsd, 1:4), &
    ans=quad%points, nrow=nrow, ncol=ncol)
ELSE
  CALL QuadPoint_Initiate(obj=quad, tXi=nsd, tpoints=obj%nips(1))

  CALL QuadraturePoint_Tetrahedron_( &
    nips=obj%nips(1:1), quadType=obj%quadratureType(1), &
    refTetrahedron=obj%refelemDomain, xij=xij(1:nsd, 1:4), &
    ans=quad%points, nrow=nrow, ncol=ncol)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE Tetrahedron_GetQuadraturePoints

!----------------------------------------------------------------------------
!                                       Tetrahedron_GetFacetQuadraturePoints
!----------------------------------------------------------------------------

MODULE PROCEDURE Tetrahedron_GetFacetQuadraturePoints
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "Tetrahedron_GetFacetQuadraturePoints()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B), PARAMETER :: nsd = 3
INTEGER(I4B) :: nips(1), nrow, ncol, faceCon(3, 4), tsize
REAL(DFP) :: xij(3, 8), faceXij(3, 3)
REAL(DFP), ALLOCATABLE :: lambda(:, :), xi(:, :), ws(:)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = .NOT. (obj%isOrder .AND. obj%isNips)
CALL AssertError1(isok, myName, "Both isOrder and isNips are set.")

isok = obj%xidim .EQ. nsd
CALL AssertError1(isok, myName, &
                  "obj%xidim should be 3, but it is "//ToString(obj%xidim))

isok = (localFaceNumber .GE. 1) .AND. (localFaceNumber .LE. 4)
CALL AssertError1(isok, myName, &
                  "localFaceNumber should be from 1 to 4, but it is "// &
                  ToString(localFaceNumber))
#endif

nips(1) = obj%nips(1)
IF (obj%isOrder) THEN
  nips(1) = QuadratureNumber_Triangle(order=obj%order(1), &
                                      quadType=obj%quadratureType(1))
END IF

! Points and weights on the reference triangle
CALL QuadPoint_Initiate(obj=facetQuad, tXi=2_I4B, tpoints=nips(1))
CALL QuadraturePoint_Triangle_( &
  nips=nips, quadType=obj%quadratureType(1), &
  refTriangle=obj%refelemDomain, ans=facetQuad%points, nrow=nrow, &
  ncol=ncol)

! Vertices of the face, in the order of the Lagrange basis
xij = GetVertexCoord(obj, TypeElemNameOpt%tetrahedron)
faceCon = FacetConnectivity_Tetrahedron(baseInterpol="LAGRANGE", &
                                        baseContinuity="H1")
faceXij = xij(1:nsd, faceCon(1:3, localFaceNumber))

! Map the points with the barycentric coordinates of the triangle
! The rule sets the first ncol points. It can set fewer than nips.
ALLOCATE (lambda(3, ncol), xi(2, nips(1)), ws(nips(1)))
CALL GetQuadraturePoints_(obj=facetQuad, points=xi, nrow=nrow, ncol=tsize)
CALL GetQuadratureWeights_(obj=facetQuad, weights=ws, tsize=tsize)
CALL BarycentricCoordTriangle_( &
  xin=xi(1:2, 1:ncol), refTriangle=obj%refelemDomain, ans=lambda)

CALL QuadPoint_Set(obj=quad, points=MATMUL(faceXij, lambda), &
                   weights=ws(1:ncol))

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE Tetrahedron_GetFacetQuadraturePoints

!----------------------------------------------------------------------------
!                                         Quadrangle_GetFacetQuadraturePoints
!----------------------------------------------------------------------------

MODULE PROCEDURE Quadrangle_GetFacetQuadraturePoints
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "Quadrangle_GetFacetQuadraturePoints()"
LOGICAL(LGT) :: isok
#endif

REAL(DFP), PARAMETER :: reflineCoord(1, 2) = &
                        RESHAPE([-1.0_DFP, 1.0_DFP], [1, 2])
INTEGER(I4B) :: nips(1), nrow, ncol, faceCon(2, 4)
REAL(DFP) :: x1(3), x2(3), xij(3, 8)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = obj%isOrder .AND. obj%isNips
IF (isok) THEN
  CALL AssertError1(math%no, myName, &
                    "Both isOrder and isNips is set.")
END IF
#endif

nips(1) = obj%nips(1)
IF (obj%isOrder) THEN
  nips(1) = QuadratureNumber_Line(order=obj%order(1), &
                                  quadType=obj%quadratureType(1))
END IF

#ifdef DEBUG_VER
isok = obj%xidim .NE. 0
CALL AssertError1(isok, myName, &
                  "obj%xidim is zero.")
#endif

CALL QuadPoint_Initiate(obj=quad, tXi=obj%xidim, tpoints=nips(1))
CALL QuadPoint_Initiate(obj=facetQuad, tXi=1_I4B, tpoints=nips(1))

!! Get quadrature points on [-1, 1]
CALL QuadraturePoint_Line_( &
  nips=nips, quadType=obj%quadratureType(1), layout="INCREASING", &
  xij=reflineCoord, alpha=obj%alpha(1), beta=obj%beta(1), &
  lambda=obj%lambda(1), ans=facetQuad%points, nrow=nrow, ncol=ncol)

xij = GetVertexCoord(obj, TypeElemNameOpt%quadrangle)
facecon(1:2, 1:4) = FacetConnectivity_Quadrangle()
x1(1:obj%xidim) = xij(1:obj%xidim, facecon(1, localFaceNumber))
x2(1:obj%xidim) = xij(1:obj%xidim, facecon(2, localFaceNumber))

! Map quadrature points from[-1, 1] to the face of quadrangle
CALL FromBiUnitLine2Segment_( &
  xin=GetPoints(facetQuad, dim=1), x1=x1(1:obj%xidim), &
  x2=x2(1:obj%xidim), ans=quad%points, nrow=nrow, ncol=ncol)

! Get weights from faceQuad to quad
CALL GetQuadratureWeights_( &
  obj=facetQuad, weights=quad%points(obj%xidim + 1, :), tsize=ncol)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE Quadrangle_GetFacetQuadraturePoints

!----------------------------------------------------------------------------
!                                               Quadrangle_GetQuadraturePoint
!----------------------------------------------------------------------------

MODULE PROCEDURE Quadrangle_GetQuadraturePoints
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "Quadrangle_GetQuadraturePoints()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: nips(2), nrow, ncol
REAL(DFP) :: xij(3, 8)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = obj%isOrder .AND. obj%isNips
IF (isok) THEN
  CALL AssertError1(math%no, myName, &
                    "Both isOrder and isNips is set.")
END IF
#endif

nips = obj%nips(1:2)
IF (obj%isOrder) THEN
  nips = QuadratureNumber_Quadrangle( &
         p=obj%order(1), q=obj%order(2), quadType1=obj%quadratureType(1), &
         quadType2=obj%quadratureType(2))

END IF

#ifdef DEBUG_VER
isok = obj%xidim .NE. 0
CALL AssertError1(isok, myName, &
                  "obj%xidim is zero.")
#endif

CALL QuadPoint_Initiate(obj=quad, tXi=obj%xidim, &
                        tpoints=nips(1) * nips(2))

xij = GetVertexCoord(obj, TypeElemNameOpt%quadrangle)

! nipsx, nipsy, quadType1, quadType2, refQuadrangle, xij, alpha1, beta1, &
! lambda1, alpha2, beta2, lambda2, ans, nrow, ncol)
CALL QuadraturePoint_Quadrangle_( &
  nipsx=nips(1:1), nipsy=nips(2:2), quadType1=obj%quadratureType(1), &
  quadType2=obj%quadratureType(2), refQuadrangle=obj%refelemDomain, &
  xij=xij(1:obj%xidim, 1:4), alpha1=obj%alpha(1), &
  beta1=obj%beta(1), lambda1=obj%lambda(1), alpha2=obj%alpha(2), &
  beta2=obj%beta(2), lambda2=obj%lambda(2), ans=quad%points, &
  nrow=nrow, ncol=ncol)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE Quadrangle_GetQuadraturePoints

!----------------------------------------------------------------------------
!                                              Hexahedron_GetQuadraturePoints
!----------------------------------------------------------------------------

MODULE PROCEDURE Hexahedron_GetQuadraturePoints
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "Hexahedron_GetQuadraturePoints()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B), PARAMETER :: nsd = 3
INTEGER(I4B) :: nips(3), nrow, ncol
REAL(DFP) :: xij(3, 8)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = .NOT. (obj%isOrder .AND. obj%isNips)
CALL AssertError1(isok, myName, "Both isOrder and isNips are set.")

isok = obj%xidim .EQ. nsd
CALL AssertError1(isok, myName, &
                  "obj%xidim should be 3, but it is "//ToString(obj%xidim))
#endif

nips = obj%nips(1:3)
IF (obj%isOrder) THEN
  nips = QuadratureNumber_Hexahedron( &
         p=obj%order(1), q=obj%order(2), r=obj%order(3), &
         quadType1=obj%quadratureType(1), quadType2=obj%quadratureType(2), &
         quadType3=obj%quadratureType(3))
END IF

CALL QuadPoint_Initiate(obj=quad, tXi=nsd, tpoints=PRODUCT(nips))

xij = GetVertexCoord(obj, TypeElemNameOpt%hexahedron)

CALL QuadraturePoint_Hexahedron_( &
  nipsx=nips(1:1), nipsy=nips(2:2), nipsz=nips(3:3), &
  quadType1=obj%quadratureType(1), quadType2=obj%quadratureType(2), &
  quadType3=obj%quadratureType(3), refHexahedron=obj%refelemDomain, &
  xij=xij(1:nsd, 1:8), alpha1=obj%alpha(1), beta1=obj%beta(1), &
  lambda1=obj%lambda(1), alpha2=obj%alpha(2), beta2=obj%beta(2), &
  lambda2=obj%lambda(2), alpha3=obj%alpha(3), beta3=obj%beta(3), &
  lambda3=obj%lambda(3), ans=quad%points, nrow=nrow, ncol=ncol)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE Hexahedron_GetQuadraturePoints

!----------------------------------------------------------------------------
!                                         Hexahedron_GetFacetQuadraturePoints
!----------------------------------------------------------------------------

MODULE PROCEDURE Hexahedron_GetFacetQuadraturePoints
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "Hexahedron_GetFacetQuadraturePoints()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B), PARAMETER :: nsd = 3
! Cell direction of face directions 1 and 2, for each face. Face
! direction 1 runs from face vertex 1 to 2, direction 2 from 1 to 4.
INTEGER(I4B), PARAMETER :: faceAxis(2, 6) = RESHAPE( &
                           [2, 1, 1, 2, 3, 2, 2, 3, 1, 3, 1, 3], [2, 6])
INTEGER(I4B) :: nips(2), ax(2), nrow, ncol, faceCon(4, 6), ii
REAL(DFP) :: xij(3, 8), faceXij(3, 4)
REAL(DFP), ALLOCATABLE :: xi(:, :)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = .NOT. (obj%isOrder .AND. obj%isNips)
CALL AssertError1(isok, myName, "Both isOrder and isNips are set.")

isok = obj%xidim .EQ. nsd
CALL AssertError1(isok, myName, &
                  "obj%xidim should be 3, but it is "//ToString(obj%xidim))

isok = (localFaceNumber .GE. 1) .AND. (localFaceNumber .LE. 6)
CALL AssertError1(isok, myName, &
                  "localFaceNumber should be from 1 to 6, but it is "// &
                  ToString(localFaceNumber))
#endif

ax = faceAxis(1:2, localFaceNumber)

nips = obj%nips(ax)
IF (obj%isOrder) THEN
  DO ii = 1, 2
    nips(ii) = QuadratureNumber_Line(order=obj%order(ax(ii)), &
                                     quadType=obj%quadratureType(ax(ii)))
  END DO
END IF

! Points and weights on the reference quadrangle
CALL QuadPoint_Initiate(obj=facetQuad, tXi=2_I4B, &
                        tpoints=nips(1) * nips(2))
CALL QuadraturePoint_Quadrangle_( &
  nipsx=nips(1:1), nipsy=nips(2:2), quadType1=obj%quadratureType(ax(1)), &
  quadType2=obj%quadratureType(ax(2)), refQuadrangle=obj%refelemDomain, &
  alpha1=obj%alpha(ax(1)), beta1=obj%beta(ax(1)), &
  lambda1=obj%lambda(ax(1)), alpha2=obj%alpha(ax(2)), &
  beta2=obj%beta(ax(2)), lambda2=obj%lambda(ax(2)), &
  ans=facetQuad%points, nrow=nrow, ncol=ncol)

! Vertices of the face, in the order of the Lagrange basis
xij = GetVertexCoord(obj, TypeElemNameOpt%hexahedron)
faceCon = FacetConnectivity_Hexahedron(baseInterpol="LAGRANGE", &
                                       baseContinuity="H1")
faceXij = xij(1:nsd, faceCon(1:4, localFaceNumber))

! The bilinear map starts from the biunit square
ALLOCATE (xi(2, ncol))
xi = GetPoints(facetQuad)
IF ((obj%refelemDomain .EQ. "U") .OR. (obj%refelemDomain .EQ. "u")) THEN
  xi = 2.0_DFP * xi - 1.0_DFP
END IF

CALL QuadPoint_Initiate(obj=quad, tXi=nsd, tpoints=ncol)
CALL FromBiUnitQuadrangle2Quadrangle_( &
  xin=xi, x1=faceXij(1:nsd, 1), x2=faceXij(1:nsd, 2), &
  x3=faceXij(1:nsd, 3), x4=faceXij(1:nsd, 4), ans=quad%points, &
  nrow=nrow, ncol=ncol)
CALL GetQuadratureWeights_( &
  obj=facetQuad, weights=quad%points(nsd + 1, :), tsize=ncol)

DEALLOCATE (xi)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE Hexahedron_GetFacetQuadraturePoints

!----------------------------------------------------------------------------
!                                                    GetTotalQuadraturePoints
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalQuadraturePoints
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetTotalQuadraturePoints()"
#endif

LOGICAL(LGT) :: abool

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
abool = obj%isOrder .AND. obj%isNips
IF (abool) THEN
  CALL AssertError1(math%no, myName, &
                    "Both isOrder and isNips is set.")
END IF
#endif

abool = obj%isHomogeneous .AND. obj%isNips
IF (abool) THEN

  SELECT CASE (obj%topoType)
  CASE (TypeElemNameOpt%quadrangle)
    ans = obj%nips(1) * obj%nips(1)
  CASE (TypeElemNameOpt%hexahedron)
    ans = obj%nips(1) * obj%nips(1) * obj%nips(1)
  CASE DEFAULT
    ans = obj%nips(1)
  END SELECT

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

  RETURN
END IF

abool = .NOT. obj%isHomogeneous .AND. obj%isNips
IF (abool) THEN
  SELECT CASE (obj%topoType)
  CASE (TypeElemNameOpt%quadrangle)
    ans = PRODUCT(obj%nips(1:2))
  CASE (TypeElemNameOpt%hexahedron)
    ans = PRODUCT(obj%nips(1:3))
  CASE DEFAULT
    ans = obj%nips(1)
  END SELECT

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

abool = obj%isHomogeneous .AND. obj%isOrder
IF (abool) THEN
  ans = GetTotalQuadraturePoints( &
        elemType=obj%topoType, &
        p=obj%order(1), &
        q=obj%order(1), &
        r=obj%order(1), &
        quadratureType1=obj%quadratureType(1), &
        quadratureType2=obj%quadratureType(1), &
        quadratureType3=obj%quadratureType(1))

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

  RETURN
END IF

abool = .NOT. obj%isHomogeneous .AND. obj%isOrder
IF (abool) THEN
  ans = GetTotalQuadraturePoints( &
        elemType=obj%topoType, &
        p=obj%order(1), &
        q=obj%order(2), &
        r=obj%order(3), &
        quadratureType1=obj%quadratureType(1), &
        quadratureType2=obj%quadratureType(2), &
        quadratureType3=obj%quadratureType(3))

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

#ifdef DEBUG_VER
CALL e%RaiseError(modName//'::'//myName//' - '// &
                  'No valid case found')
#endif
END PROCEDURE obj_GetTotalQuadraturePoints

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE GetMethods

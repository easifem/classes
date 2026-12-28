! This program is a part of EASIFEM library
! Copyright (C) 2020-2021 Vikas Sharma, Ph.D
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
! along with this program.  If not, see <https://www.gnu.org/licenses/>

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-26
! summary: Inverse geometry map of a cell

SUBMODULE(AbstractFE_Class) GeometryMethods
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeElemNameOpt
USE InvUtility, ONLY: INV
USE QuadraturePoint_Method, ONLY: GetQuadraturePoints_
USE QuadraturePoint_Method, ONLY: GetTotalQuadraturePoints
USE QuadraturePoint_Method, ONLY: QuadraturePointInitiate => Initiate
USE ReferenceElement_Method, ONLY: FaceCanonicalToLocal_
USE ReferenceElement_Method, ONLY: FaceLocalToCanonical_
USE ReferenceElement_Method, ONLY: FaceToCellCoord_
USE ReferenceElement_Method, ONLY: XiDimension
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "AbstractFE_Class@GeometryMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                               GetLocalCoordFromGlobalCoord
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetLocalCoordFromGlobalCoord
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetLocalCoordFromGlobalCoord()"
LOGICAL(LGT) :: isConverged
#endif

INTEGER(I4B), PARAMETER :: defaultMaxIter = 20
REAL(DFP), PARAMETER :: defaultTol = 1.0E-10_DFP

INTEGER(I4B) :: elemType, xidim, nsd, nns, np, nv, ii, jj, kk, qq, &
                iter, maxIter0, refRow
REAL(DFP) :: refCoord(3, 8), centroid(3), rr(3), jac(3, 3), aa(3, 3), &
             invA(3, 3), gg(3), hh, tol0, rmax

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

maxIter0 = defaultMaxIter
IF (PRESENT(maxIter)) maxIter0 = maxIter
tol0 = defaultTol
IF (PRESENT(tol)) tol0 = tol

CALL obj%GetParam(elemType=elemType)
xidim = XiDimension(elemType)

nsd = SIZE(xij, 1)
nns = SIZE(xij, 2)
np = SIZE(x, 2)
nrow = xidim
ncol = np

#ifdef DEBUG_VER
CALL AssertError2(nsd, SIZE(x, 1), myName, &
                  "a=rows of xij, b=rows of x")
#endif

#ifdef DEBUG_VER
CALL AssertError1(nsd .LE. 3_I4B, myName, &
                  "rows of xij must not be larger than 3")
#endif

#ifdef DEBUG_VER
CALL AssertError1(xidim .GE. 1_I4B .AND. xidim .LE. nsd, myName, &
                  "dimension of the cell must be in 1 to nsd")
#endif

#ifdef DEBUG_VER
CALL AssertError1(SIZE(xi, 1) .GT. xidim, myName, &
                  "rows of xi must be larger than the cell dimension")
#endif

#ifdef DEBUG_VER
CALL AssertError1(SIZE(xi, 2) .GE. np, myName, &
                  "columns of xi must be at least the number of points")
#endif

! The centroid of the reference cell is the start point
CALL obj%GetRefElemCoord(ans=refCoord, nrow=refRow, ncol=nv)

DO ii = 1, xidim
  centroid(ii) = SUM(refCoord(ii, 1:nv)) / REAL(nv, DFP)
END DO

DO qq = 1, np
  xi(1:xidim, qq) = centroid(1:xidim)
END DO

! The tolerance is relative to the size of the cell
hh = math%zero
DO ii = 1, nsd
  hh = MAX(hh, MAXVAL(xij(ii, 1:nns)) - MINVAL(xij(ii, 1:nns)))
END DO
IF (hh .LE. math%zero) hh = math%one
tol0 = tol0 * hh

! Row xidim + 1 of xi holds a unit weight, so xi can initiate quad
DO qq = 1, np
  xi(xidim + 1, qq) = math%one
END DO

#ifdef DEBUG_VER
isConverged = math%no
#endif

newtonLoop: DO iter = 1, maxIter0
  CALL QuadraturePointInitiate(obj=quad, points=xi(1:xidim + 1, 1:np))

  CALL obj%GetLocalElemShapeData(elemsd=elemsd, quad=quad)

  ! residual at every point, before any update
  rmax = math%zero
  DO qq = 1, np
    CALL GetResidual(qq)
    rmax = MAX(rmax, NORM2(rr(1:nsd)))
  END DO

  IF (rmax .LE. tol0) THEN
#ifdef DEBUG_VER
    isConverged = math%yes
#endif
    EXIT newtonLoop
  END IF

  ! Gauss-Newton step at every point
  DO qq = 1, np
    CALL GetResidual(qq)

    DO jj = 1, xidim
      gg(jj) = math%zero
      DO kk = 1, nsd
        gg(jj) = gg(jj) - jac(kk, jj) * rr(kk)
      END DO

      DO ii = 1, xidim
        aa(ii, jj) = math%zero
        DO kk = 1, nsd
          aa(ii, jj) = aa(ii, jj) + jac(kk, ii) * jac(kk, jj)
        END DO
      END DO
    END DO

    CALL INV(invA=invA, A=aa(1:xidim, 1:xidim))

    DO ii = 1, xidim
      DO jj = 1, xidim
        xi(ii, qq) = xi(ii, qq) + invA(ii, jj) * gg(jj)
      END DO
    END DO
  END DO
END DO newtonLoop

#ifdef DEBUG_VER
CALL AssertError1(isConverged, myName, &
                  "Newton's method did not converge, the points may "// &
                  "lie outside the cell")
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

CONTAINS

! Residual rr and Jacobian jac of the geometry map at point ip
SUBROUTINE GetResidual(ip)
  INTEGER(I4B), INTENT(IN) :: ip
  !! index of the point

  INTEGER(I4B) :: i1, j1, b1

  DO i1 = 1, nsd
    rr(i1) = -x(i1, ip)
    DO j1 = 1, xidim
      jac(i1, j1) = math%zero
    END DO
  END DO

  DO b1 = 1, nns
    DO i1 = 1, nsd
      rr(i1) = rr(i1) + xij(i1, b1) * elemsd%N(b1, ip)
      DO j1 = 1, xidim
        jac(i1, j1) = jac(i1, j1) + xij(i1, b1) * elemsd%dNdXi(b1, j1, ip)
      END DO
    END DO
  END DO
END SUBROUTINE GetResidual

END PROCEDURE obj_GetLocalCoordFromGlobalCoord

!----------------------------------------------------------------------------
!                                              GetSlaveFacetQuadraturePoints
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetSlaveFacetQuadraturePoints
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetSlaveFacetQuadraturePoints()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: topo, faceTopo, np, nrow, ncol, refRow, nv
REAL(DFP) :: refCoord(3, 8)
REAL(DFP), ALLOCATABLE :: pts(:, :), ws(:), eta(:, :), canon(:, :), &
                          xq(:, :)
CHARACTER(6) :: refDomain

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%GetParam(topoType=topo, refElemDomain=refDomain)

SELECT CASE (topo)
CASE (TypeElemNameOpt%triangle, TypeElemNameOpt%quadrangle)
  faceTopo = TypeElemNameOpt%line
CASE (TypeElemNameOpt%tetrahedron)
  faceTopo = TypeElemNameOpt%triangle
CASE (TypeElemNameOpt%hexahedron)
  faceTopo = TypeElemNameOpt%quadrangle
CASE DEFAULT
  faceTopo = 0
END SELECT

#ifdef DEBUG_VER
isok = (faceTopo .NE. 0) .OR. (topo .EQ. TypeElemNameOpt%line)
CALL AssertError1(isok, myName, &
                  "only line, triangle, quadrangle, tetrahedron and "// &
                  "hexahedron cells are supported")
#endif

np = GetTotalQuadraturePoints(facetQuad)
ALLOCATE (pts(3, np), ws(np), eta(3, np), canon(3, np), xq(4, np))

! Points and weights in the master local face coordinates
CALL GetQuadraturePoints_(obj=facetQuad, points=pts, weights=ws, &
                          nrow=nrow, ncol=ncol)

! Master local -> canonical -> slave local face coordinates
IF (faceTopo .NE. 0) THEN
  CALL FaceLocalToCanonical_( &
    faceTopo=faceTopo, faceOrient=masterFaceOrient, eta=pts(:, 1:np), &
    ans=canon, nrow=nrow, ncol=ncol, refTriangle=refDomain)
  CALL FaceCanonicalToLocal_( &
    faceTopo=faceTopo, faceOrient=slaveFaceOrient, &
    eta=canon(1:nrow, 1:np), ans=eta, nrow=nrow, ncol=ncol, &
    refTriangle=refDomain)
ELSE
  eta(:, 1:np) = pts(:, 1:np)
END IF

! Slave local face coordinates -> slave reference cell coordinates
CALL obj%GetRefElemCoord(ans=refCoord, nrow=refRow, ncol=nv)
CALL FaceToCellCoord_( &
  elemTopo=topo, localFaceNumber=localFaceNumber, &
  xij=refCoord(1:refRow, 1:nv), eta=eta(:, 1:np), ans=xq, nrow=nrow, &
  ncol=ncol, refTriangle=refDomain)

! The last row holds the weights
xq(nrow + 1, 1:np) = ws(1:np)
CALL QuadraturePointInitiate(obj=quad, points=xq(1:nrow + 1, 1:np))

DEALLOCATE (pts, ws, eta, canon, xq)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetSlaveFacetQuadraturePoints

!----------------------------------------------------------------------------
!                                                              Include error
!----------------------------------------------------------------------------

#ifdef DEBUG_VER
#include "../../include/errors.F90"
#endif

END SUBMODULE GeometryMethods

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

SUBMODULE(TetrahedronH1FE_Class) Methods
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: interpolOpt => TypeInterpolationOpt
USE Display_Method, ONLY: ToString
USE TetrahedronInterpolationUtility, ONLY: GetTotalDOF_Tetrahedron
USE TetrahedronInterpolationUtility, ONLY: InterpolationPoint_Tetrahedron_
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "TetrahedronH1FE_Class@Methods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                         GetQuadraturePoints
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetQuadraturePoints
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetQuadraturePoints()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%opt%Tetrahedron_GetQuadraturePoints(quad=quad)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetQuadraturePoints

!----------------------------------------------------------------------------
!                                                    GetFacetQuadraturePoints
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetFacetQuadraturePoints
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetFacetQuadraturePoints()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%opt%Tetrahedron_GetFacetQuadraturePoints( &
  quad=quad, facetQuad=facetQuad, localFaceNumber=localFaceNumber)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetFacetQuadraturePoints

!----------------------------------------------------------------------------
!                                                          SetQuadratureOrder
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetQuadratureOrder
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetQuadratureOrder()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: order0

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = PRESENT(order) .OR. PRESENT(order1) .OR. &
       PRESENT(order2) .OR. PRESENT(order3)
CALL AssertError1(isok, myName, &
                  'order, order1, order2, or order3 must be provided')
#endif

! The tetrahedron rules have one order for all directions
IF (PRESENT(order)) THEN
  order0 = order(1)
ELSE IF (PRESENT(order1)) THEN
  order0 = order1
ELSE IF (PRESENT(order2)) THEN
  order0 = order2
ELSE
  order0 = order3
END IF

CALL obj%opt%Tetrahedron_SetQuadratureOrder(order=order0)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetQuadratureOrder

!----------------------------------------------------------------------------
!                                                           SetQuadratureType
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetQuadratureType
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetQuadratureType()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: quadratureType0

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = PRESENT(quadratureType) .OR. PRESENT(quadratureType1) .OR. &
       PRESENT(quadratureType2) .OR. PRESENT(quadratureType3)
CALL AssertError1(isok, myName, &
                  'quadratureType, quadratureType1, quadratureType2, '// &
                  'or quadratureType3 must be provided')
#endif

! The tetrahedron rules have one type for all directions
IF (PRESENT(quadratureType)) THEN
  quadratureType0 = quadratureType(1)
ELSE IF (PRESENT(quadratureType1)) THEN
  quadratureType0 = quadratureType1
ELSE IF (PRESENT(quadratureType2)) THEN
  quadratureType0 = quadratureType2
ELSE
  quadratureType0 = quadratureType3
END IF

CALL obj%opt%Tetrahedron_SetQuadratureType(quadratureType=quadratureType0)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetQuadratureType

!----------------------------------------------------------------------------
!                                                 GetTotalInterpolationPoints
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalInterpolationPoints
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetTotalInterpolationPoints()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (ipType(1) .EQ. interpolOpt%Center) THEN
  ans = math%one_i
ELSE
  ans = GetTotalDOF_Tetrahedron(order=order(1), baseContinuity="H1", &
                                baseInterpolation="LAGRANGE")
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetTotalInterpolationPoints

!----------------------------------------------------------------------------
!                                                      GetInterpolationPoints
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInterpolationPoints
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetInterpolationPoints()"
LOGICAL(LGT) :: isok
#endif

REAL(DFP) :: alpha0, beta0, lambda0

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = (SIZE(xij, 1) .GE. 3) .AND. (SIZE(xij, 2) .GE. 4)
CALL AssertError1(isok, myName, &
                  "xij needs at least 3 rows and 4 columns, but its "// &
                  "shape is "//ToString(SIZE(xij, 1))//" x "// &
                  ToString(SIZE(xij, 2)))
#endif

! If order is zero then return the centroid of the vertices
IF (order(1) .EQ. 0) THEN
  nrow = SIZE(xij, 1)
  ncol = 1
  ans(1:nrow, 1) = SUM(xij(1:nrow, 1:4), DIM=2) / 4.0_DFP

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

alpha0 = math%zero
beta0 = math%zero
lambda0 = math%half
IF (PRESENT(alpha)) alpha0 = alpha(1)
IF (PRESENT(beta)) beta0 = beta(1)
IF (PRESENT(lambda)) lambda0 = lambda(1)

CALL InterpolationPoint_Tetrahedron_( &
  order=order(1), ipType=ipType(1), ans=ans, nrow=nrow, ncol=ncol, &
  layout="VEFC", xij=xij(1:3, 1:4), alpha=alpha0, beta=beta0, &
  lambda=lambda0)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetInterpolationPoints

!----------------------------------------------------------------------------
!                                                           FixOrientOfNptrs
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_FixOrientOfNptrs
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_FixOrientOfNptrs()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%opt%Tetrahedron_FixOrientOfNptrs(nptrs=nptrs, tsize=tsize)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_FixOrientOfNptrs

!----------------------------------------------------------------------------
!                                                             SetOrientation
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetOrientation
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetOrientation()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%opt%SetCellOrientation(cellOrient=cellOrient, tCell=tCell, &
                                errCheck=errCheck)

CALL obj%opt%SetFaceOrientation(faceOrient=faceOrient, tFace=tFace, &
                                errCheck=errCheck)

CALL obj%opt%SetEdgeOrientation(edgeOrient=edgeOrient, tEdge=tEdge, &
                                errCheck=errCheck)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetOrientation

!----------------------------------------------------------------------------
!                                                             Include Errors
!----------------------------------------------------------------------------

#include "../../../include/errors.F90"

END SUBMODULE Methods

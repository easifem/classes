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

SUBMODULE(HexahedronH1FE_Class) Methods
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: interpolOpt => TypeInterpolationOpt
USE Display_Method, ONLY: ToString
USE HexahedronInterpolationUtility, ONLY: InterpolationPoint_Hexahedron_
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "HexahedronH1FE_Class@Methods.F90"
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

CALL obj%opt%Hexahedron_GetQuadraturePoints(quad=quad)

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

CALL obj%opt%Hexahedron_GetFacetQuadraturePoints( &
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
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%opt%Hexahedron_SetQuadratureOrder( &
  order=order, order1=order1, order2=order2, order3=order3)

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
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%opt%Hexahedron_SetQuadratureType( &
  quadratureType=quadratureType, quadratureType1=quadratureType1, &
  quadratureType2=quadratureType2, quadratureType3=quadratureType3)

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

INTEGER(I4B) :: ii

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (ipType(1) .EQ. interpolOpt%Center) THEN
  ans = math%one_i
ELSE
  ans = 1
  DO ii = 1, 3
    ans = ans * (order(MIN(ii, SIZE(order))) + 1)
  END DO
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

REAL(DFP) :: alpha0(3), beta0(3), lambda0(3)
INTEGER(I4B) :: order0(3), ipType0(3), ii

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = (SIZE(xij, 1) .GE. 3) .AND. (SIZE(xij, 2) .GE. 8)
CALL AssertError1(isok, myName, &
                  "xij needs at least 3 rows and 8 columns, but its "// &
                  "shape is "//ToString(SIZE(xij, 1))//" x "// &
                  ToString(SIZE(xij, 2)))
#endif

! A shorter argument repeats its last entry in the remaining directions
DO ii = 1, 3
  order0(ii) = order(MIN(ii, SIZE(order)))
  ipType0(ii) = ipType(MIN(ii, SIZE(ipType)))
END DO

! If all orders are zero then return the centroid of the vertices
IF (ALL(order0 .EQ. 0)) THEN
  nrow = 3
  ncol = 1
  ans(1:nrow, 1) = SUM(xij(1:nrow, 1:8), DIM=2) / 8.0_DFP

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

alpha0 = math%zero
beta0 = math%zero
lambda0 = math%half
DO ii = 1, 3
  IF (PRESENT(alpha)) alpha0(ii) = alpha(MIN(ii, SIZE(alpha)))
  IF (PRESENT(beta)) beta0(ii) = beta(MIN(ii, SIZE(beta)))
  IF (PRESENT(lambda)) lambda0(ii) = lambda(MIN(ii, SIZE(lambda)))
END DO

CALL InterpolationPoint_Hexahedron_( &
  p=order0(1), q=order0(2), r=order0(3), ipType1=ipType0(1), &
  ipType2=ipType0(2), ipType3=ipType0(3), ans=ans, nrow=nrow, &
  ncol=ncol, layout="VEFC", xij=xij(1:3, 1:8), alpha1=alpha0(1), &
  beta1=beta0(1), lambda1=lambda0(1), alpha2=alpha0(2), beta2=beta0(2), &
  lambda2=lambda0(2), alpha3=alpha0(3), beta3=beta0(3), lambda3=lambda0(3))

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

CALL obj%opt%Hexahedron_FixOrientOfNptrs(nptrs=nptrs, tsize=tsize)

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

#include "../../include/errors.F90"

END SUBMODULE Methods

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

SUBMODULE(HexahedronH1HierarchicalFE_Class) Methods
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeFEVariableOpt
USE Display_Method, ONLY: ToString
USE HierarchicalPolynomialUtility, ONLY: HierarchicalDOF
USE InputUtility, ONLY: Input

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "HexahedronH1HierarchicalFE_Class@Methods.F90"
#endif

! Cell direction of each edge. The edges are 1-2, 1-4, 1-5, 2-3, 2-6,
! 3-4, 3-7, 4-8, 5-6, 5-8, 6-7 and 7-8.
INTEGER(I4B), PARAMETER :: edgeAxis(12) = [1, 2, 3, 2, 3, 1, 3, 3, 1, 2, &
                                           2, 1]

! Cell direction of face directions 1 and 2, for each face. Face
! direction 1 runs from face vertex 1 to 2, direction 2 from 1 to 4.
INTEGER(I4B), PARAMETER :: faceAxis(2, 6) = RESHAPE( &
                           [2, 1, 1, 2, 3, 2, 2, 3, 1, 3, 1, 3], [2, 6])

CONTAINS

!----------------------------------------------------------------------------
!                                          HexahedronH1HierarchicalFEPointer
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_HexahedronH1HierarchicalFEPointer1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_HexahedronH1HierarchicalFEPointer1()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ALLOCATE (ans)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_HexahedronH1HierarchicalFEPointer1

!----------------------------------------------------------------------------
!                                          HexahedronH1HierarchicalFEPointer
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_HexahedronH1HierarchicalFEPointer2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_HexahedronH1HierarchicalFEPointer2()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ALLOCATE (ans)
! tFace and tEdge repeat the one order on all faces and edges
CALL ans%Initiate( &
  elemType=TypeElemNameOpt%Hexahedron, nsd=nsd, baseContinuity="H1", &
  baseInterpolation="Hierarchical", fetype=TypeFEVariableOpt%scalar, &
  cellOrder=[order], tCell=3_I4B, &
  faceOrder=RESHAPE([order], [1, 1]), tFace=6_I4B, &
  edgeOrder=[order], tEdge=12_I4B, cellOrient=cellOrient, &
  quadratureIsHomogeneous=.TRUE., quadratureIsOrder=.TRUE., &
  quadratureOrder=quadratureOrder, quadratureType=quadratureType, &
  quadratureAlpha=quadratureAlpha, quadratureBeta=quadratureBeta, &
  quadratureLambda=quadratureLambda)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_HexahedronH1HierarchicalFEPointer2

!----------------------------------------------------------------------------
!                                                                 Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE Deallocate_Vector
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "Deallocate_Vector()"
#endif

#include "../../include/deallocate_vector.F90"

END PROCEDURE Deallocate_Vector

!----------------------------------------------------------------------------
!                                                                 Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE Deallocate_Ptr_Vector
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "Deallocate_Ptr_Vector()"
#endif

#include "../../include/deallocate_vector_ptr.F90"

END PROCEDURE Deallocate_Ptr_Vector

!----------------------------------------------------------------------------
!                                                                    SetOrder
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetOrder
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetOrder()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: ord(3), cellOrder0(3), faceOrder0(3, 6), edgeOrder0(12), &
                ii, jj, tsize, tdof

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = PRESENT(order) .OR. PRESENT(anisoOrder) .OR. PRESENT(cellOrder)
CALL AssertError1(isok, myName, &
                  "order, anisoOrder, or cellOrder must be provided")
#endif

! Cell orders, the most specific argument wins. A shorter argument repeats
! its last entry in the remaining directions.
IF (PRESENT(cellOrder)) THEN
  tsize = MIN(SIZE(cellOrder), Input(default=3_I4B, option=tCell))
  DO ii = 1, 3
    cellOrder0(ii) = cellOrder(MIN(ii, tsize))
  END DO
END IF

! Orders of the cell directions, for the faces and edges without their own
IF (PRESENT(anisoOrder)) THEN
  DO ii = 1, 3
    ord(ii) = anisoOrder(MIN(ii, SIZE(anisoOrder)))
  END DO
ELSE IF (PRESENT(order)) THEN
  ord = order
ELSE
  ord = cellOrder0
END IF

IF (.NOT. PRESENT(cellOrder)) cellOrder0 = ord
CALL obj%opt%SetCellOrder(cellOrder=cellOrder0, tCell=3_I4B)

IF (PRESENT(faceOrder)) THEN
  CALL obj%opt%SetFaceOrder(faceOrder=faceOrder, errCheck=errCheck, &
                            tFace=Input(default=6_I4B, option=tFace))
ELSE
  faceOrder0(1, :) = ord(faceAxis(1, :))
  faceOrder0(2, :) = ord(faceAxis(2, :))
  faceOrder0(3, :) = faceOrder0(1, :)
  CALL obj%opt%SetFaceOrder(faceOrder=faceOrder0, tFace=6_I4B)
END IF

IF (PRESENT(edgeOrder)) THEN
  CALL obj%opt%SetEdgeOrder(edgeOrder=edgeOrder, errCheck=errCheck, &
                            tEdge=Input(default=12_I4B, option=tEdge))
ELSE
  CALL obj%opt%SetEdgeOrder(edgeOrder=ord(edgeAxis), tEdge=12_I4B)
END IF

CALL obj%opt%GetFaceOrder(ans=faceOrder0, nrow=ii, ncol=jj)
CALL obj%opt%GetEdgeOrder(ans=edgeOrder0, tsize=ii)

tdof = HierarchicalDOF(elemType=TypeElemNameOpt%Hexahedron, &
                       cellOrder=cellOrder0, faceOrder=faceOrder0, &
                       edgeOrder=edgeOrder0)
CALL obj%opt%SetTotalDOF(tdof)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetOrder

!----------------------------------------------------------------------------
!                                                       GetLocalElemShapeData
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetLocalElemShapeData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetLocalElemShapeData()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%opt%HexahedronH1HieFE_GetLocalElemShapeData(elemsd=elemsd, &
                                                    quad=quad)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetLocalElemShapeData

!----------------------------------------------------------------------------
!                                                  GetLocalFacetElemShapeData
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetLocalFacetElemShapeData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetLocalFacetElemShapeData()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%opt%HexahedronH1HieFE_GetLocalFacetElemShapeData( &
  elemsd=elemsd, facetElemsd=facetElemsd, quad=quad, facetQuad=facetQuad, &
  localFaceNumber=localFaceNumber)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetLocalFacetElemShapeData

!----------------------------------------------------------------------------
!                                                      GetGlobalElemShapeData
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetGlobalElemShapeData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetGlobalElemShapeData()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%opt%HexahedronH1HieFE_GetGlobalElemShapeData( &
  elemsd=elemsd, xij=xij, geoelemsd=geoelemsd)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetGlobalElemShapeData

!----------------------------------------------------------------------------
!                                                 GetGlobalFacetElemShapeData
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetGlobalFacetElemShapeData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetGlobalFacetElemShapeData()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%opt%HexahedronH1HieFE_GetGlobalFacetElemShapeData( &
  elemsd=elemsd, facetElemsd=facetElemsd, localFaceNumber=localFaceNumber, &
  geoElemsd=geoElemsd, geoFacetElemsd=geoFacetElemsd, xij=xij)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetGlobalFacetElemShapeData

!----------------------------------------------------------------------------
!                                                              Include Error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE Methods

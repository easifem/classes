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
USE BaseType, ONLY: math => TypeMathOpt
USE Display_Method, ONLY: ToString
USE ElemShapeData_Method, ONLY: ElemShapeData_Deallocate => DEALLOCATE
USE HexahedronInterpolationUtility, ONLY: EdgeConnectivity_Hexahedron
USE HexahedronInterpolationUtility, ONLY: FacetConnectivity_Hexahedron
USE HierarchicalPolynomialUtility, ONLY: HierarchicalDOF
USE InputUtility, ONLY: Input
USE Projection_Method, ONLY: GetL2ProjectionDOFValueFromQuadrature
USE QuadraturePoint_Method, ONLY: QuadraturePoint_Deallocate => DEALLOCATE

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

! Cell edge on the edges 1-2, 2-3, 3-4 and 4-1 of each face
INTEGER(I4B), PARAMETER :: faceEdge(4, 6) = RESHAPE( &
                           [2, 6, 4, 1, 9, 11, 12, 10, 3, 10, 8, 2, &
                            4, 7, 11, 5, 1, 5, 9, 3, 6, 8, 12, 7], [4, 6])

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
!                                                            GetFacetDOFValue
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetFacetDOFValueFromSTFunc
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetFacetDOFValueFromSTFunc()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL FacetValue( &
  obj=obj, facetElemsd=facetElemsd, xij=xij, &
  localFaceNumber=localFaceNumber, ans=ans, tsize=tsize, massMat=massMat, &
  ipiv=ipiv, funcValue=funcValue, onlyFaceBubble=onlyFaceBubble, &
  times=times, icompo=Input(default=1_I4B, option=icompo), func=func)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetFacetDOFValueFromSTFunc

!----------------------------------------------------------------------------
!                                                            GetFacetDOFValue
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetFacetDOFValueFromConstant
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetFacetDOFValueFromConstant()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL FacetValue( &
  obj=obj, facetElemsd=facetElemsd, xij=xij, &
  localFaceNumber=localFaceNumber, ans=ans, tsize=tsize, massMat=massMat, &
  ipiv=ipiv, funcValue=funcValue, onlyFaceBubble=onlyFaceBubble, &
  times=math%zero, icompo=1_I4B)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetFacetDOFValueFromConstant

!----------------------------------------------------------------------------
!                                                             GetEdgeDOFValue
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetEdgeDOFValueFromSTFunc
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetEdgeDOFValueFromSTFunc()"
#endif

INTEGER(I4B) :: edgeCon(2, 12)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

edgeCon = EdgeConnectivity_Hexahedron(baseInterpol="HIERARCHY", &
                                      baseContinuity="H1")

CALL EdgeValue( &
  obj=obj, xe=xij(:, edgeCon(1:2, localEdgeNumber)), &
  localEdgeNumber=localEdgeNumber, ans=ans, tsize=tsize, &
  massMat=massMat, ipiv=ipiv, funcValue=funcValue, &
  times=times, icompo=Input(default=1_I4B, option=icompo), func=func)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetEdgeDOFValueFromSTFunc

!----------------------------------------------------------------------------
!                                                             GetEdgeDOFValue
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetEdgeDOFValueFromConstant
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetEdgeDOFValueFromConstant()"
#endif

INTEGER(I4B) :: edgeCon(2, 12)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

edgeCon = EdgeConnectivity_Hexahedron(baseInterpol="HIERARCHY", &
                                      baseContinuity="H1")

CALL EdgeValue( &
  obj=obj, xe=xij(:, edgeCon(1:2, localEdgeNumber)), &
  localEdgeNumber=localEdgeNumber, ans=ans, tsize=tsize, &
  massMat=massMat, ipiv=ipiv, funcValue=funcValue, &
  times=math%zero, icompo=1_I4B)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetEdgeDOFValueFromConstant

!----------------------------------------------------------------------------
!                                                                 FacetValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Project a function or the unit constant on a face
!
! If `func` is absent, the function is the constant one.
! See [[obj_GetFacetDOFValueFromSTFunc]] for the steps.

SUBROUTINE FacetValue(obj, facetElemsd, xij, localFaceNumber, ans, tsize, &
                      massMat, ipiv, funcValue, onlyFaceBubble, times, &
                      icompo, func)
  CLASS(HexahedronH1HierarchicalFE_), INTENT(INOUT) :: obj
  !! Finite element object
  TYPE(ElemShapeData_), INTENT(IN) :: facetElemsd
  !! Global shape data of the face
  REAL(DFP), INTENT(IN) :: xij(:, :)
  !! Vertex coordinates of the cell
  INTEGER(I4B), INTENT(IN) :: localFaceNumber
  !! Local face number
  REAL(DFP), INTENT(INOUT) :: ans(:)
  !! Coefficients
  INTEGER(I4B), INTENT(OUT) :: tsize
  !! Number of coefficients in ans
  REAL(DFP), INTENT(INOUT) :: massMat(:, :)
  !! Work array for the mass matrix
  INTEGER(I4B), INTENT(INOUT) :: ipiv(:)
  !! Work array for the LU pivots
  REAL(DFP), INTENT(INOUT) :: funcValue(:)
  !! Work array for values at quadrature points
  LOGICAL(LGT), INTENT(IN) :: onlyFaceBubble
  !! If true, return only the DOFs inside the face
  REAL(DFP), INTENT(IN) :: times
  !! Time at which func is evaluated
  INTEGER(I4B), INTENT(IN) :: icompo
  !! Component of a vector function
  TYPE(UserFunction_), OPTIONAL, INTENT(INOUT) :: func
  !! User function; if absent, the constant one

  INTEGER(I4B) :: faceOrder(3, 6), edgeOrder(12), nsd, nips, ii, jj, ip, &
                  n1, tVertices, faceCon(4, 6), edgeCon(2, 12), edges(4)
  REAL(DFP) :: vertexVal(4)
  REAL(DFP), ALLOCATABLE :: edgeVal(:)

  nsd = facetElemsd%nsd
  nips = facetElemsd%nips

  IF (.NOT. onlyFaceBubble) THEN
    DO ip = 1, nips
      funcValue(ip) = FuncAt(x=facetElemsd%coord(1:nsd, ip), times=times, &
                             icompo=icompo, func=func)
    END DO

    CALL GetL2ProjectionDOFValueFromQuadrature( &
      elemsd=facetElemsd, func=funcValue, ans=ans, tsize=tsize, &
      massMat=massMat, ipiv=ipiv, skipVertices=math%no, tVertices=0_I4B)
    RETURN
  END IF

  CALL obj%opt%GetFaceOrder(ans=faceOrder, nrow=ii, ncol=jj)
  CALL obj%opt%GetEdgeOrder(ans=edgeOrder, tsize=ii)

  ! A face has interior DOFs only if both of its orders are above 1
  IF (MINVAL(faceOrder(1:2, localFaceNumber)) .LT. 2) THEN
    tsize = 0
    RETURN
  END IF

  faceCon = FacetConnectivity_Hexahedron(baseInterpol="HIERARCHY", &
                                         baseContinuity="H1")
  edgeCon = EdgeConnectivity_Hexahedron(baseInterpol="HIERARCHY", &
                                        baseContinuity="H1")

  DO ii = 1, 4
    vertexVal(ii) = FuncAt(x=xij(1:nsd, faceCon(ii, localFaceNumber)), &
                           times=times, icompo=icompo, func=func)
  END DO

  ! The edge functions of the face are the traces of the cell functions,
  ! so they take the DOFs of the cell edges
  edges = faceEdge(1:4, localFaceNumber)
  tVertices = 4 + SUM(edgeOrder(edges) - 1)
  ALLOCATE (edgeVal(tVertices - 4))
  n1 = 1
  DO ii = 1, 4
    CALL EdgeValue( &
      obj=obj, xe=xij(:, edgeCon(1:2, edges(ii))), &
      localEdgeNumber=edges(ii), ans=edgeVal(n1:), tsize=jj, &
      massMat=massMat, ipiv=ipiv, funcValue=funcValue, times=times, &
      icompo=icompo, func=func)
    n1 = n1 + jj
  END DO

  DO ip = 1, nips
    funcValue(ip) = FuncAt(x=facetElemsd%coord(1:nsd, ip), times=times, &
                           icompo=icompo, func=func) &
                    - DOT_PRODUCT(facetElemsd%N(1:4, ip), vertexVal) &
                    - DOT_PRODUCT(facetElemsd%N(5:tVertices, ip), edgeVal)
  END DO

  CALL GetL2ProjectionDOFValueFromQuadrature( &
    elemsd=facetElemsd, func=funcValue, ans=ans, tsize=tsize, &
    massMat=massMat, ipiv=ipiv, skipVertices=math%yes, tVertices=tVertices)

  DEALLOCATE (edgeVal)
END SUBROUTINE FacetValue

!----------------------------------------------------------------------------
!                                                                  EdgeValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Project a function or the unit constant on an edge
!
! Returns the DOFs inside the straight edge `localEdgeNumber` of the
! cell, which runs from `xe(:, 1)` to `xe(:, 2)`. The DOFs follow the
! orientation of the edge. If `func` is absent, the function is the
! constant one.

SUBROUTINE EdgeValue(obj, xe, localEdgeNumber, ans, tsize, massMat, ipiv, &
                     funcValue, times, icompo, func)
  CLASS(HexahedronH1HierarchicalFE_), INTENT(INOUT) :: obj
  !! Finite element object
  REAL(DFP), INTENT(IN) :: xe(:, :)
  !! Coordinates of the start and the end of the edge
  INTEGER(I4B), INTENT(IN) :: localEdgeNumber
  !! Local edge number in the cell
  REAL(DFP), INTENT(INOUT) :: ans(:)
  !! DOF values inside the edge
  INTEGER(I4B), INTENT(OUT) :: tsize
  !! Number of values in ans
  REAL(DFP), INTENT(INOUT) :: massMat(:, :)
  !! Work array for the mass matrix
  INTEGER(I4B), INTENT(INOUT) :: ipiv(:)
  !! Work array for the LU pivots
  REAL(DFP), INTENT(INOUT) :: funcValue(:)
  !! Work array for values at quadrature points
  REAL(DFP), INTENT(IN) :: times
  !! Time at which func is evaluated
  INTEGER(I4B), INTENT(IN) :: icompo
  !! Component of a vector function
  TYPE(UserFunction_), OPTIONAL, INTENT(INOUT) :: func
  !! User function; if absent, the constant one

  INTEGER(I4B) :: edgeOrder(12), nsd, ip, ii
  REAL(DFP) :: vertexVal(2)
  TYPE(ElemShapeData_) :: edgeElemsd
  TYPE(QuadraturePoint_) :: edgeQuad

  CALL obj%opt%GetEdgeOrder(ans=edgeOrder, tsize=ii)

  ! An edge of order below 2 has no interior DOF
  IF (edgeOrder(localEdgeNumber) .LT. 2) THEN
    tsize = 0
    RETURN
  END IF

  CALL obj%opt%HexahedronH1HieFE_GetEdgeElemShapeData( &
    elemsd=edgeElemsd, quad=edgeQuad, xij=xe, &
    localEdgeNumber=localEdgeNumber)

  nsd = edgeElemsd%nsd

  DO ii = 1, 2
    vertexVal(ii) = FuncAt(x=xe(1:nsd, ii), times=times, icompo=icompo, &
                           func=func)
  END DO

  DO ip = 1, edgeElemsd%nips
    funcValue(ip) = FuncAt(x=edgeElemsd%coord(1:nsd, ip), times=times, &
                           icompo=icompo, func=func) &
                    - DOT_PRODUCT(edgeElemsd%N(1:2, ip), vertexVal)
  END DO

  CALL GetL2ProjectionDOFValueFromQuadrature( &
    elemsd=edgeElemsd, func=funcValue, ans=ans, tsize=tsize, &
    massMat=massMat, ipiv=ipiv, skipVertices=math%yes, tVertices=2_I4B)

  CALL ElemShapeData_Deallocate(edgeElemsd)
  CALL QuadraturePoint_Deallocate(edgeQuad)
END SUBROUTINE EdgeValue

!----------------------------------------------------------------------------
!                                                                     FuncAt
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Value of a user function, or one if it is absent
!
! For a vector function the result is component `icompo`.

FUNCTION FuncAt(x, times, icompo, func) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x(:)
  !! Spatial coordinates
  REAL(DFP), INTENT(IN) :: times
  !! Time
  INTEGER(I4B), INTENT(IN) :: icompo
  !! Component of a vector function
  TYPE(UserFunction_), OPTIONAL, INTENT(INOUT) :: func
  !! User function; if absent, the result is one
  REAL(DFP) :: ans

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "FuncAt()"
  LOGICAL(LGT) :: isok
#endif

  INTEGER(I4B) :: tReturns
  REAL(DFP) :: args(4)
  REAL(DFP), ALLOCATABLE :: temp(:)

  ans = 1.0_DFP
  IF (.NOT. PRESENT(func)) RETURN

  args = 0.0_DFP
  args(1:SIZE(x)) = x
  args(4) = times
  tReturns = func%GetNumReturns()

  SELECT CASE (func%GetReturnType())
  CASE (TypeFEVariableOpt%scalar)

#ifdef DEBUG_VER
    isok = tReturns .EQ. 1
    CALL AssertError1(isok, myName, &
                      "WIP: the user function must return a single value")
#endif

    CALL func%Get(args=args, val=ans)

  CASE (TypeFEVariableOpt%vector)

#ifdef DEBUG_VER
    isok = tReturns .GE. icompo
    CALL AssertError1(isok, myName, &
                      "The user function must return at least "// &
                      ToString(icompo)//" values")
#endif

    ALLOCATE (temp(tReturns))
    CALL func%Get_(args=args, val=temp, tsize=tReturns)
    ans = temp(icompo)
    DEALLOCATE (temp)

  CASE DEFAULT

#ifdef DEBUG_VER
    CALL AssertError1(math%no, myName, &
                      "The user function must return a scalar or a vector")
#endif

  END SELECT
END FUNCTION FuncAt

!----------------------------------------------------------------------------
!                                                              Include Error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE Methods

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

SUBMODULE(HexahedronH1LagrangeFE_Class) Methods
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE Display_Method, ONLY: ToString
USE ElemShapeData_Method, ONLY: ElemShapeData_Deallocate => DEALLOCATE
USE HexahedronInterpolationUtility, ONLY: EdgeConnectivity_Hexahedron
USE HexahedronInterpolationUtility, ONLY: FacetConnectivity_Hexahedron
USE InputUtility, ONLY: Input
USE Projection_Method, ONLY: GetL2ProjectionDOFValueFromQuadrature
USE QuadraturePoint_Method, ONLY: QuadraturePoint_Deallocate => DEALLOCATE

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "HexahedronH1LagrangeFE_Class@Methods.F90"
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
!                                              HexahedronH1LagrangeFEPointer
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_HexahedronH1LagrangeFEPointer1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_HexahedronH1LagrangeFEPointer1()"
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

END PROCEDURE obj_HexahedronH1LagrangeFEPointer1

!----------------------------------------------------------------------------
!                                              HexahedronH1LagrangeFEPointer
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_HexahedronH1LagrangeFEPointer2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_HexahedronH1LagrangeFEPointer2()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ALLOCATE (ans)
CALL ans%Initiate( &
  elemType=TypeElemNameOpt%Hexahedron, nsd=nsd, baseContinuity="H1", &
  baseInterpolation="Lagrange", fetype=TypeFEVariableOpt%scalar, &
  ipType=ipType, basisType=basisType, alpha=alpha, beta=beta, &
  lambda=lambda, order=order, cellOrient=cellOrient, tCell=3_I4B, &
  quadratureIsHomogeneous=.TRUE., quadratureIsOrder=.TRUE., &
  quadratureOrder=quadratureOrder, quadratureType=quadratureType, &
  quadratureAlpha=quadratureAlpha, quadratureBeta=quadratureBeta, &
  quadratureLambda=quadratureLambda)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_HexahedronH1LagrangeFEPointer2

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

INTEGER(I4B) :: ord(3), ii

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = PRESENT(order) .OR. PRESENT(anisoOrder) .OR. PRESENT(cellOrder)
CALL AssertError1(isok, myName, &
                  "order, anisoOrder, or cellOrder must be provided")
#endif

! A shorter argument repeats its last entry in the remaining directions
IF (PRESENT(order)) THEN
  ord = order
ELSE IF (PRESENT(anisoOrder)) THEN
  DO ii = 1, 3
    ord(ii) = anisoOrder(MIN(ii, SIZE(anisoOrder)))
  END DO
ELSE
  DO ii = 1, 3
    ord(ii) = cellOrder(MIN(ii, SIZE(cellOrder)))
  END DO
END IF

! Both setters also update the total number of DOFs
IF (ALL(ord .EQ. ord(1))) THEN
  CALL obj%opt%SetIsotropicOrder(order=ord(1))
ELSE
  CALL obj%opt%SetAnisotropicOrder(anisoOrder=ord)
END IF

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

CALL obj%opt%HexahedronH1LagFE_GetLocalElemShapeData(elemsd=elemsd, &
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

CALL obj%opt%HexahedronH1LagFE_GetLocalFacetElemShapeData( &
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

CALL obj%opt%HexahedronH1LagFE_GetGlobalElemShapeData( &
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

CALL obj%opt%HexahedronH1LagFE_GetGlobalFacetElemShapeData( &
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

edgeCon = EdgeConnectivity_Hexahedron(baseInterpol="LAGRANGE", &
                                      baseContinuity="H1")

CALL EdgeValue( &
  obj=obj, xe=xij(:, edgeCon(1:2, localEdgeNumber)), &
  idir=edgeAxis(localEdgeNumber), localEdgeNumber=localEdgeNumber, &
  ans=ans, tsize=tsize, massMat=massMat, ipiv=ipiv, funcValue=funcValue, &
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

edgeCon = EdgeConnectivity_Hexahedron(baseInterpol="LAGRANGE", &
                                      baseContinuity="H1")

CALL EdgeValue( &
  obj=obj, xe=xij(:, edgeCon(1:2, localEdgeNumber)), &
  idir=edgeAxis(localEdgeNumber), localEdgeNumber=localEdgeNumber, &
  ans=ans, tsize=tsize, massMat=massMat, ipiv=ipiv, funcValue=funcValue, &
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
  CLASS(HexahedronH1LagrangeFE_), INTENT(INOUT) :: obj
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

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "FacetValue()"
  LOGICAL(LGT) :: isok
#endif

  INTEGER(I4B) :: ord(3), order, nsd, nips, ii, jj, ip, n1, tVertices, &
                  faceCon(4, 6), edgeDir(4)
  INTEGER(I4B), ALLOCATABLE :: perm(:)
  REAL(DFP) :: xf(3, 4), vertexVal(4)
  REAL(DFP), ALLOCATABLE :: edgeVal(:)
  LOGICAL(LGT) :: isAniso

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

  CALL obj%opt%GetParam(order=order, anisoOrder=ord, &
                        isAnisotropicOrder=isAniso)
  IF (.NOT. isAniso) ord = order

  ! Edges 1 and 3 of the face follow face direction 1, edges 2 and 4
  ! face direction 2
  edgeDir = faceAxis([1, 2, 1, 2], localFaceNumber)

  ! A face has interior DOFs only if both of its orders are above 1
  IF (MINVAL(ord(edgeDir)) .LT. 2) THEN
    tsize = 0
    RETURN
  END IF

  faceCon = FacetConnectivity_Hexahedron(baseInterpol="LAGRANGE", &
                                         baseContinuity="H1")
  xf = 0.0_DFP
  xf(1:nsd, 1:4) = xij(1:nsd, faceCon(1:4, localFaceNumber))

  DO ii = 1, 4
    vertexVal(ii) = FuncAt(x=xf(1:nsd, ii), times=times, icompo=icompo, &
                           func=func)
  END DO

  ! The edges of the face are (1,2), (2,3), (3,4) and (4,1). Their
  ! interior functions run from the first to the second vertex.
  tVertices = 4 + SUM(ord(edgeDir) - 1)
  ALLOCATE (edgeVal(tVertices - 4))
  n1 = 1
  DO ii = 1, 4
    CALL EdgeValue( &
      obj=obj, xe=xf(:, [ii, MOD(ii, 4) + 1]), idir=edgeDir(ii), &
      ans=edgeVal(n1:), tsize=jj, massMat=massMat, ipiv=ipiv, &
      funcValue=funcValue, times=times, icompo=icompo, func=func)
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

  ! The values follow the face quadrangle; put them in global order
  ALLOCATE (perm(tsize))
  CALL obj%opt%HexahedronH1LagFE_GetFacePermutation( &
    localFaceNumber=localFaceNumber, ans=perm, tsize=jj)

#ifdef DEBUG_VER
  isok = jj .EQ. tsize
  CALL AssertError1(isok, myName, &
                    "The face has "//ToString(jj)//" interior nodes, "// &
                    "but the projection gives "//ToString(tsize))
#endif

  ans(1:tsize) = ans(perm(1:tsize))

  DEALLOCATE (edgeVal, perm)
END SUBROUTINE FacetValue

!----------------------------------------------------------------------------
!                                                                  EdgeValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Project a function or the unit constant on an edge
!
! Returns the DOFs inside the straight edge from `xe(:, 1)` to
! `xe(:, 2)`. The edge has the order of cell direction `idir`. If
! `localEdgeNumber` is present, the DOFs follow the orientation of this
! edge of the cell. If `func` is absent, the function is the constant
! one.

SUBROUTINE EdgeValue(obj, xe, idir, ans, tsize, massMat, ipiv, funcValue, &
                     times, icompo, localEdgeNumber, func)
  CLASS(HexahedronH1LagrangeFE_), INTENT(INOUT) :: obj
  !! Finite element object
  REAL(DFP), INTENT(IN) :: xe(:, :)
  !! Coordinates of the start and the end of the edge
  INTEGER(I4B), INTENT(IN) :: idir
  !! Cell direction of the edge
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
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: localEdgeNumber
  !! Local edge number in the cell
  TYPE(UserFunction_), OPTIONAL, INTENT(INOUT) :: func
  !! User function; if absent, the constant one

  INTEGER(I4B) :: ord(3), order, nsd, ip, ii
  REAL(DFP) :: vertexVal(2)
  TYPE(ElemShapeData_) :: edgeElemsd
  TYPE(QuadraturePoint_) :: edgeQuad
  LOGICAL(LGT) :: isAniso

  CALL obj%opt%GetParam(order=order, anisoOrder=ord, &
                        isAnisotropicOrder=isAniso)
  IF (isAniso) order = ord(idir)

  ! An edge of order below 2 has no interior DOF
  IF (order .LT. 2) THEN
    tsize = 0
    RETURN
  END IF

  CALL obj%opt%HexahedronH1LagFE_GetEdgeElemShapeData( &
    elemsd=edgeElemsd, quad=edgeQuad, xij=xe, &
    localEdgeNumber=localEdgeNumber, idir=idir)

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

! This program is a part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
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

SUBMODULE(AbstractOneDimFE_Class) GetMethods
USE ElemshapeData_Method, ONLY: LagrangeElemShapeData
USE ElemshapeData_Method, ONLY: HierarchicalElemShapeData
USE ElemshapeData_Method, ONLY: Elemsd_Set => Set
USE BaseType, ONLY: elemNameOpt => TypeElemNameOpt
USE BaseType, ONLY: math => TypeMathOpt
USE QuadraturePoint_Method, ONLY: GetPoints
USE QuadraturePoint_Method, ONLY: GetQuadratureWeights_
USE QuadraturePoint_Method, ONLY: GetTotalQuadraturePoints
USE QuadraturePoint_Method, ONLY: QuadraturePoint_Set => Set
USE QuadraturePoint_Method, ONLY: QuadraturePoint_Initiate => Initiate
USE QuadraturePoint_Method, ONLY: QuadraturePoint_Deallocate => DEALLOCATE
USE Projection_Method, ONLY: GetL2ProjectionDOFValueFromQuadrature
USE InputUtility, ONLY: Input
USE Display_Method, ONLY: Display

IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                                GetParam
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetParam
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetParam()"
#endif

! INTEGER(I4B) :: ii

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%opt%GetParam( &
  order=order, fetype=fetype, ipType=ipType, basisType=basisType, &
  alpha=alpha, beta=beta, lambda=lambda, refElemDomain=refElemDomain, &
  baseContinuity=baseContinuity, baseInterpolation=baseInterpolation, &
  firstCall=firstCall, dofType=dofType, transformType=transformType, &
  quadratureType=quadratureType, quadratureOrder=quadratureOrder, &
  quadratureAlpha=quadratureAlpha, quadratureBeta=quadratureBeta, &
  quadratureLambda=quadratureLambda)

IF (PRESENT(isInitiated)) isInitiated = obj%isInit

! The number stored in opt is not set when the order defines the rule
IF (PRESENT(quadratureNips)) quadratureNips = obj%GetTotalQuadraturePoints()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_GetParam

!----------------------------------------------------------------------------
!                                                     GetLocalElemShapeData
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetLocalElemShapeData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetLocalElemShapeData()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
CALL e%RaiseError(modName//'::'//myName//' - '// &
                  '[WIP ERROR] :: This routine is under development')
#endif

#ifdef DEBUG_VER
CALL e%RaiseError(modName//'::'//myName//' - '// &
        '[IMPLEMENTATION ERROR] :: This routine should be implemented by '// &
                  'child classes')
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetLocalElemShapeData

!----------------------------------------------------------------------------
!                                                     GetLocalElemShapeData
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetLocalFacetElemShapeData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetLocalFacetElemShapeData()"
#endif

REAL(DFP) :: refelemCoord(1, 2), points(2, 2)
INTEGER(I4B) :: i1, i2
TYPE(QuadraturePoint_) :: quad

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%opt%GetRefElemCoord(ans=refelemCoord, nrow=i1, ncol=i2)

! The last row of points holds the weights, which are zero here
points(1, 1:2) = refelemCoord(1, 1:2)
points(2, 1:2) = math%zero
CALL QuadraturePoint_Initiate(obj=quad, points=points)

CALL obj%GetLocalElemShapeData(elemsd=elemsd, quad=quad)
CALL QuadraturePoint_Deallocate(quad)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetLocalFacetElemShapeData

!----------------------------------------------------------------------------
!                                                     GetGlobalElemShapeData
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetGlobalElemShapeData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetGlobalElemShapeData()"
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

CALL Elemsd_Set( &
  obj=elemsd, val=xij(1:nsd, 1:nns), N=geoelemsd%N(1:nns, 1:nips), &
  dNdXi=geoelemsd%dNdXi(1:nns, 1:xidim, 1:nips))

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetGlobalElemShapeData

!----------------------------------------------------------------------------
!                                                     GetGlobalElemShapeData2
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetGlobalElemShapeData2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetGlobalElemShapeData2()"
#endif

INTEGER(I4B) :: order
LOGICAL(LGT) :: doNotInitQuad0

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

doNotInitQuad0 = Input(option=doNotInitQuad, default=math%no)

IF (.NOT. doNotInitQuad0) THEN
  CALL obj%GetQuadraturePoints(quad=quad)
END IF

order = obj%GetOrder()

CALL obj%SetOrder(order=math%one_i)
CALL obj%GetLocalElemShapeData(elemsd=geoelemsd, quad=quad)

CALL obj%SetOrder(order=order)

CALL obj%GetLocalElemShapeData(elemsd=elemsd, quad=quad)
CALL obj%GetGlobalElemShapeData(geoelemsd=geoelemsd, xij=xij, elemsd=elemsd)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetGlobalElemShapeData2

!----------------------------------------------------------------------------
!                                                  GetGlobalTimeElemShapeData
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetGlobalTimeElemShapeData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetGlobalTimeElemShapeData()"
#endif

INTEGER(I4B) :: order
REAL(DFP) :: xij(1, 2)
LOGICAL(LGT) :: doNotInitQuad0

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

doNotInitQuad0 = Input(option=doNotInitQuad, default=math%no)

IF (.NOT. doNotInitQuad0) THEN
  CALL obj%GetQuadraturePoints(quad=quad)
END IF

order = obj%GetOrder()

CALL obj%SetOrder(order=math%one_i)
CALL obj%GetLocalElemShapeData(elemsd=geoelemsd, quad=quad)

CALL obj%SetOrder(order=order)
xij(1, 1:2) = times(1:2)

CALL obj%GetLocalElemShapeData(elemsd=elemsd, quad=quad)
CALL obj%GetGlobalElemShapeData(geoelemsd=geoelemsd, xij=xij, elemsd=elemsd)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetGlobalTimeElemShapeData

!----------------------------------------------------------------------------
!                                            GetGlobalTimeFacetElemShapeData
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetGlobalTimeFacetElemShapeData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetGlobalTimeFacetElemShapeData()"
#endif

INTEGER(I4B) :: order, i1, i2
REAL(DFP) :: xij(1, 2), refelemCoord(1, 2), points(2, 2)
TYPE(QuadraturePoint_) :: quad

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%opt%GetRefElemCoord(ans=refelemCoord, nrow=i1, ncol=i2)

! The last row of points holds the weights, which are zero here
points(1, 1:2) = refelemCoord(1, 1:2)
points(2, 1:2) = math%zero
CALL QuadraturePoint_Initiate(obj=quad, points=points)

order = obj%GetOrder()

CALL obj%SetOrder(order=math%one_i)
CALL obj%GetLocalElemShapeData(elemsd=geoelemsd, quad=quad)

CALL obj%SetOrder(order=order)
xij(1, 1:2) = times(1:2)

CALL obj%GetLocalElemShapeData(elemsd=elemsd, quad=quad)
CALL obj%GetGlobalElemShapeData(geoelemsd=geoelemsd, xij=xij, elemsd=elemsd)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetGlobalTimeFacetElemShapeData

!----------------------------------------------------------------------------
!                                                     GetLocalShapeIntegral_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetLocalShapeIntegral_
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetLocalShapeIntegral_()"
LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
CALL AssertError1(obj%isInit, myName, &
                  'the element is not initiated, call Initiate first')
isok = ALL(ABS(xi) .LE. math%one + 1.0E-10_DFP)
CALL AssertError1(isok, myName, 'xi must be in [-1, 1]')
isok = SIZE(ans, 2) .GE. SIZE(xi)
CALL AssertError1(isok, myName, 'ans needs at least SIZE(xi) columns')
#endif

! the points are already on the reference element
CALL ShapeIntegral(obj=obj, x=xi, a=math%one, b=math%zero, &
                   scale=math%one, ans=ans, nrow=nrow, ncol=ncol)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetLocalShapeIntegral_

!----------------------------------------------------------------------------
!                                                    GetGlobalShapeIntegral_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetGlobalShapeIntegral_
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetGlobalShapeIntegral_()"
LOGICAL(LGT) :: isok
#endif

LOGICAL(LGT) :: isMapped0
REAL(DFP) :: x1, x2, a, b

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

isMapped0 = Input(option=isMapped, default=math%no)
x1 = xij(1, 1)
x2 = xij(1, 2)

! xi = a x + b maps the physical element to [-1, 1]
IF (isMapped0) THEN
  a = math%one
  b = math%zero
ELSE
  a = math%two / (x2 - x1)
  b = -(x1 + x2) / (x2 - x1)
END IF

#ifdef DEBUG_VER
CALL AssertError1(obj%isInit, myName, &
                  'the element is not initiated, call Initiate first')
isok = ABS(x2 - x1) .GT. math%zero
CALL AssertError1(isok, myName, 'the element has zero length')
isok = ALL(ABS(a * x + b) .LE. math%one + 1.0E-10_DFP)
CALL AssertError1(isok, myName, 'x must lie in the element')
isok = SIZE(ans, 2) .GE. SIZE(x)
CALL AssertError1(isok, myName, 'ans needs at least SIZE(x) columns')
#endif

! the Jacobian (x2 - x1)/2 maps the reference integral to the element
CALL ShapeIntegral(obj=obj, x=x, a=a, b=b, scale=math%half * (x2 - x1), &
                   ans=ans, nrow=nrow, ncol=ncol)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetGlobalShapeIntegral_

!----------------------------------------------------------------------------
!                                                              ShapeIntegral
!----------------------------------------------------------------------------

! ans(j, i) = scale INT_{-1}^{xi_i} N_j d eta with xi_i = a x(i) + b.
! For each point, the quadrature of the element is mapped from [-1, 1]
! to [-1, xi_i] in quad. The points and weights on [-1, 1] are in xi0 and
! ws0, the mapped ones in xi and ws.
SUBROUTINE ShapeIntegral(obj, x, a, b, scale, ans, nrow, ncol)
  CLASS(AbstractOneDimFE_), INTENT(INOUT) :: obj
  REAL(DFP), INTENT(IN) :: x(:), a, b, scale
  REAL(DFP), INTENT(INOUT) :: ans(:, :)
  INTEGER(I4B), INTENT(OUT) :: nrow, ncol

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ShapeIntegral()"
  LOGICAL(LGT) :: isok
#endif

  INTEGER(I4B) :: ii, nq
  REAL(DFP) :: half
  REAL(DFP), ALLOCATABLE :: xi0(:, :), xi(:, :), ws0(:), ws(:)
  TYPE(QuadraturePoint_) :: quad
  TYPE(ElemShapeData_) :: elemsd

  nrow = 0
  ncol = SIZE(x)

  CALL obj%GetQuadraturePoints(quad=quad)
  nq = GetTotalQuadraturePoints(obj=quad)
  ALLOCATE (xi0(1, nq), xi(1, nq), ws0(nq), ws(nq))
  xi0 = GetPoints(quad)
  CALL GetQuadratureWeights_(obj=quad, weights=ws0, tsize=nq)

  DO ii = 1, ncol
    ! the Jacobian (1 + xi_i)/2 of the map to [-1, xi_i] scales the
    ! weights
    half = math%half * (math%one + a * x(ii) + b)
    xi = -math%one + half * (math%one + xi0)
    ws = half * ws0
    CALL QuadraturePoint_Set(obj=quad, points=xi, weights=ws)
    CALL obj%GetLocalElemShapeData(elemsd=elemsd, quad=quad)
    nrow = elemsd%nns

#ifdef DEBUG_VER
    isok = SIZE(ans, 1) .GE. nrow
    CALL AssertError1(isok, myName, &
                      'ans needs at least as many rows as shape functions')
#endif

    ans(1:nrow, ii) = scale * MATMUL(elemsd%N(1:nrow, 1:nq), ws)
  END DO
END SUBROUTINE ShapeIntegral

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetQuadraturePoints
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetQuadraturePoints()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%opt%GetQuadraturePoints(quad=quad)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetQuadraturePoints

!----------------------------------------------------------------------------
!                                                         GetQuadratureOrder
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetQuadratureOrder
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetQuadratureOrder()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = obj%opt%GetQuadratureOrder()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetQuadratureOrder

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInterpolationPoints
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetInterpolationPoints()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%opt%GetInterpolationPoints(xij, nrow, ncol)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetInterpolationPoints

!----------------------------------------------------------------------------
!                                                       GetBaseInterpolation
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetBaseInterpolation
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetBaseInterpolation()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = obj%opt%GetBaseInterpolation()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetBaseInterpolation

!----------------------------------------------------------------------------
!                                                          GetBaseContinuity
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetBaseContinuity
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetBaseContinuity()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = obj%opt%GetBaseContinuity()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetBaseContinuity

!----------------------------------------------------------------------------
!                                                                  GetOrder
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetOrder
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetOrder()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = obj%opt%GetOrder()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetOrder

!----------------------------------------------------------------------------
!                                                    GetTotalQuadraturePoints
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalQuadraturePoints
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetTotalQuadraturePoints()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = obj%opt%GetTotalQuadraturePoints()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetTotalQuadraturePoints

!----------------------------------------------------------------------------
!                                              GetTimeDOFValueFromSTFunction
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTimeDOFValueFromSTFunction
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetTimeDOFValueFromSTFunction()"
#endif

INTEGER(I4B) :: ipt, nipt, ii
REAL(DFP) :: args(4), scale, vertexInterpol, vertexValue(2)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

args = 0.0_DFP
args(1:nsd) = x(1:nsd)
nipt = elemsd%nips

IF (onlyFaceBubble) THEN
  scale = 1.0_DFP
ELSE
  scale = 0.0_DFP
END IF

! make vertex values
DO ii = 1, 2
  args(4) = times(ii)
  CALL func%Get(args=args, val=vertexValue(ii))
END DO

DO ipt = 1, nipt
  args(4) = elemsd%coord(1, ipt)
  CALL func%Get(args=args, val=funcValue(ipt))
  vertexInterpol = DOT_PRODUCT(elemsd%N(1:2, ipt), vertexValue(1:2))
  funcValue(ipt) = funcValue(ipt) - scale * vertexInterpol
END DO

CALL GetL2ProjectionDOFValueFromQuadrature( &
  elemsd=elemsd, func=funcValue, ans=ans, tsize=tsize, massMat=massMat, &
  ipiv=ipiv, skipVertices=onlyFaceBubble, tVertices=2)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetTimeDOFValueFromSTFunction

!----------------------------------------------------------------------------
!                                                GetTimeDOFValueFromConstant
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTimeDOFValueFromConstant
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetTimeDOFValueFromConstant()"
#endif

INTEGER(I4B) :: ipt
REAL(DFP) :: scale, vertexInterpol, vertexValue(2)
LOGICAL(LGT) :: onlyFaceBubble0

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

onlyFaceBubble0 = Input(option=onlyFaceBubble, default=math%no)

! make vertex values
vertexValue = 1.0_DFP

scale = 0.0_DFP
IF (onlyFaceBubble0) scale = 1.0_DFP

DO ipt = 1, elemsd%nips
  funcValue(ipt) = 1.0_DFP
  vertexInterpol = DOT_PRODUCT(elemsd%N(1:2, ipt), vertexValue(1:2))
  funcValue(ipt) = funcValue(ipt) - scale * vertexInterpol
END DO

CALL GetL2ProjectionDOFValueFromQuadrature( &
  elemsd=elemsd, func=funcValue, ans=ans, tsize=tsize, massMat=massMat, &
  ipiv=ipiv, skipVertices=onlyFaceBubble0, tVertices=math%two_i)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetTimeDOFValueFromConstant

!----------------------------------------------------------------------------
!                                                  GetDOFValueFromSTFunction
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetDOFValueFromConstant
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetDOFValueFromConstant()"
#endif

INTEGER(I4B) :: ipt
REAL(DFP) :: scale, vertexInterpol, vertexValue(2)
LOGICAL(LGT) :: onlyFaceBubble0

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

onlyFaceBubble0 = Input(option=onlyFaceBubble, default=math%no)

! make vertex values
vertexValue = math%one

scale = math%zero
IF (onlyFaceBubble0) scale = math%one

DO ipt = 1, elemsd%nips
  funcValue(ipt) = math%one
  vertexInterpol = DOT_PRODUCT(elemsd%N(1:2, ipt), vertexValue(1:2))
  funcValue(ipt) = funcValue(ipt) - scale * vertexInterpol
END DO

CALL GetL2ProjectionDOFValueFromQuadrature( &
  elemsd=elemsd, func=funcValue, ans=ans, tsize=tsize, massMat=massMat, &
  ipiv=ipiv, skipVertices=onlyFaceBubble0, tVertices=math%two_i)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetDOFValueFromConstant

!----------------------------------------------------------------------------
!                                               GetDOFValueFromSpaceFunction
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetDOFValueFromSpaceFunction
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetDOFValueFromSpaceFunction()"
#endif

INTEGER(I4B) :: ii
REAL(DFP) :: args(1), vertexInterpol, vertexValue(2)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

! make vertex values
DO ii = 1, 2
  args(1) = x(ii)
  CALL func%Get(args=args, val=vertexValue(ii))
END DO

! The bubble functions represent what the vertex functions leave over,
! so the vertex part is subtracted whether or not ans holds the vertices
DO ii = 1, elemsd%nips
  args(1) = elemsd%coord(1, ii)
  CALL func%Get(args=args, val=funcValue(ii))
  vertexInterpol = DOT_PRODUCT(elemsd%N(1:2, ii), vertexValue(1:2))
  funcValue(ii) = funcValue(ii) - vertexInterpol
END DO

IF (onlyFaceBubble) THEN

  CALL GetL2ProjectionDOFValueFromQuadrature( &
    elemsd=elemsd, func=funcValue, ans=ans, tsize=tsize, massMat=massMat, &
    ipiv=ipiv, skipVertices=onlyFaceBubble, tVertices=math%two_i)

ELSE

  IF (elemsd%nns .EQ. math%two_i) THEN
    tsize = math%two_i
    ans(1:tsize) = vertexValue(1:tsize)

  ELSE

    CALL GetL2ProjectionDOFValueFromQuadrature( &
      elemsd=elemsd, func=funcValue, ans=ans(3:), &
      tsize=tsize, massMat=massMat, &
      ipiv=ipiv, skipVertices=math%yes, tVertices=math%two_i)

    tsize = tsize + math%two_i
    ans(1:2) = vertexValue(1:2)
  END IF

END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetDOFValueFromSpaceFunction

!----------------------------------------------------------------------------
!                                               GetDOFValueFromTimeFunction
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetDOFValueFromTimeFunction
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetDOFValueFromTimeFunction()"
#endif

INTEGER(I4B), PARAMETER :: tVertices = math%two_i
INTEGER(I4B) :: ii
REAL(DFP) :: args(1), vertexInterpol, vertexValue(2)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

! make vertex values
DO ii = 1, tVertices
  args(1) = times(ii)
  CALL func%Get(args=args, val=vertexValue(ii))
END DO

! The bubble functions represent what the vertex functions leave over,
! so the vertex part is subtracted whether or not ans holds the vertices
DO ii = 1, elemsd%nips
  args(1) = elemsd%coord(1, ii)
  CALL func%Get(args=args, val=funcValue(ii))
  vertexInterpol = DOT_PRODUCT(elemsd%N(1:2, ii), vertexValue(1:2))
  funcValue(ii) = funcValue(ii) - vertexInterpol
END DO

IF (onlyFaceBubble) THEN
  CALL GetL2ProjectionDOFValueFromQuadrature( &
    elemsd=elemsd, func=funcValue, ans=ans, &
    tsize=tsize, massMat=massMat, ipiv=ipiv, &
    skipVertices=onlyFaceBubble, tVertices=math%two_i)
ELSE

  IF (elemsd%nns .EQ. math%two_i) THEN
    tsize = math%two_i
    ans(1:tsize) = vertexValue(1:tsize)
  ELSE
    CALL GetL2ProjectionDOFValueFromQuadrature( &
      elemsd=elemsd, func=funcValue, ans=ans(3:), &
      tsize=tsize, massMat=massMat, ipiv=ipiv, &
      skipVertices=math%yes, tVertices=math%two_i)
    ans(1:2) = vertexValue(1:2)
    tsize = tsize + 2
  END IF
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetDOFValueFromTimeFunction

!----------------------------------------------------------------------------
!                                                              Include error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE GetMethods

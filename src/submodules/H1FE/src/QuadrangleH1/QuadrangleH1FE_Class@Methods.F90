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

SUBMODULE(QuadrangleH1FE_Class) Methods
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypePolynomialOpt
USE BaseType, ONLY: TypeFEVariableOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE Display_Method, ONLY: Display, ToString
USE InputUtility, ONLY: Input
USE LineInterpolationUtility, ONLY: GetTotalDOF_Line
USE LineInterpolationUtility, ONLY: InterpolationPoint_Line_
USE Projection_Method, ONLY: GetL2ProjectionDOFValueFromQuadrature
USE QuadrangleInterpolationUtility, ONLY: GetTotalDOF_Quadrangle
USE QuadrangleInterpolationUtility, ONLY: InterpolationPoint_Quadrangle_
USE QuadrangleInterpolationUtility, ONLY: FacetConnectivity_Quadrangle
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "QuadrangleH1FE_Class@Methods.F90"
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

CALL obj%opt%Quadrangle_GetQuadraturePoints(quad=quad)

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

CALL obj%opt%Quadrangle_GetFacetQuadraturePoints( &
  quad=quad, facetQuad=facetQuad, localFaceNumber=localFaceNumber)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetFacetQuadraturePoints

!----------------------------------------------------------------------------
!                                                         SetQuadratureOrder
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetQuadratureOrder
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetQuadratureOrder()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%opt%Quadrangle_SetQuadratureOrder(order=order, order1=order1, &
                                           order2=order2)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetQuadratureOrder

!----------------------------------------------------------------------------
!                                                         SetQuadratureType
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetQuadratureType
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetQuadratureType()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%opt%Quadrangle_SetQuadratureType( &
  quadratureType=quadratureType, quadratureType1=quadratureType1, &
  quadratureType2=quadratureType2)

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

INTEGER(I4B) :: p, q, tsize
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

p = order(1)
q = p

tsize = SIZE(order)
isok = tsize .GT. 1
IF (isok) q = order(2)

ans = GetTotalDOF_Line(order=p, baseContinuity="H1", &
                       baseInterpolation="")

tsize = GetTotalDOF_Line(order=q, baseContinuity="H1", &
                         baseInterpolation="")

ans = ans * tsize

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
#endif

REAL(DFP) :: alpha1, beta1, lambda1, alpha2, beta2, lambda2
INTEGER(I4B) :: ipType1, ipType2, order1, order2, tsize
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (ALL(order .EQ. 0)) THEN
  nrow = SIZE(xij, 1)
  ncol = 1
  ans(1:nrow, 1) = SUM(xij, DIM=2) / REAL(SIZE(xij, 2), KIND=DFP)
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - [END] ')
#endif
  RETURN
END IF

alpha1 = 0.0_DFP
beta1 = 0.0_DFP
lambda1 = 0.5_DFP
alpha2 = 0.0_DFP
beta2 = 0.0_DFP
lambda2 = 0.5_DFP

order1 = order(1)
order2 = order1
tsize = SIZE(order)
isok = tsize .GT. 1
IF (isok) order2 = order(2)

ipType1 = ipType(1)
ipType2 = ipType1
tsize = SIZE(ipType)
isok = tsize .GT. 1
IF (isok) ipType2 = ipType(2)

IF (PRESENT(alpha)) THEN
  alpha1 = alpha(1)
  alpha2 = alpha1
  tsize = SIZE(alpha)
  isok = tsize .GT. 1
  IF (isok) alpha2 = alpha(2)
END IF

IF (PRESENT(beta)) THEN
  beta1 = beta(1)
  beta2 = beta1
  tsize = SIZE(beta)
  isok = tsize .GT. 1
  IF (isok) beta2 = beta(2)
END IF

IF (PRESENT(lambda)) THEN
  lambda1 = lambda(1)
  lambda2 = lambda1
  tsize = SIZE(lambda)
  isok = tsize .GT. 1
  IF (isok) lambda2 = lambda(2)
END IF

CALL InterpolationPoint_Quadrangle_( &
  p=order1, q=order2, ipType1=ipType1, ipType2=ipType2, ans=ans, &
  nrow=nrow, ncol=ncol, layout="VEFC", xij=xij, alpha1=alpha1, beta1=beta1, &
  lambda1=lambda1, alpha2=alpha2, beta2=beta2, lambda2=lambda2)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetInterpolationPoints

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
                                errCheck=.FALSE.)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetOrientation

!----------------------------------------------------------------------------
!                                                            GetFacetDOFValue
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetFacetDOFValueFromConstant
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetFacetDOFValueFromConstant()"
#endif

INTEGER(I4B), PARAMETER :: tVertices = 2
INTEGER(I4B) :: ii, nips

REAL(DFP) :: scale, vertexVal(tVertices), vertexInterpol

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

nips = facetElemsd%nips
scale = math%zero
vertexVal = math%zero

IF (onlyFaceBubble) THEN
  vertexVal = math%one
  scale = 1.0_DFP
END IF

DO ii = 1, nips
  funcValue(ii) = math%one
  vertexInterpol = DOT_PRODUCT(facetElemsd%N(1:tVertices, ii), &
                               vertexVal(1:tVertices))
  funcValue(ii) = funcValue(ii) - scale * vertexInterpol
END DO

CALL GetL2ProjectionDOFValueFromQuadrature( &
  elemsd=facetElemsd, func=funcValue, ans=ans, tsize=tsize, &
  massMat=massMat, ipiv=ipiv, skipVertices=onlyFaceBubble, &
  tVertices=tVertices)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetFacetDOFValueFromConstant

!----------------------------------------------------------------------------
!                                                            GetFacetDOFValue
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetFacetDOFValueFromSTFunc
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetFacetDOFValueFromSTFunc()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B), PARAMETER :: tVertices = 2
INTEGER(I4B) :: ii, nips, nns, nsd, faceCon(tVertices, 4), &
                returnType, icompo0, tReturns, tArgs
REAL(DFP) :: args(4), scale, vertexVal(tVertices), xijLine(3, tVertices), &
             vertexInterpol
REAL(DFP), ALLOCATABLE :: temp_ans(:)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
tArgs = func%GetNumArgs()
isok = tArgs .GE. 4_I4B
CALL AssertError1(isok, myName, &
                  "func must have at least 4 arguments, (x,y,z,t)")
#endif

nips = facetElemsd%nips
nns = facetElemsd%nns
nsd = obj%opt%GetNSD()

scale = math%zero
vertexVal = math%zero
args(1:3) = math%zero
args(4) = times

tReturns = func%GetNumReturns()
returnType = func%GetReturnType()

SELECT CASE (returnType)
CASE (TypeFEVariableOpt%scalar)

#ifdef DEBUG_VER
  isok = tReturns .EQ. 1
  CALL AssertError1(isok, myName, &
                    "user function must return a single value")
#endif

  IF (onlyFaceBubble) THEN
    faceCon = FacetConnectivity_Quadrangle()
    xijLine(1:nsd, 1:tVertices) = xij(1:nsd, &
                                      faceCon(1:tVertices, localFaceNumber))

    DO ii = 1, tVertices
      args(1:nsd) = xijLine(1:nsd, ii)
      CALL func%Get(args=args, val=vertexVal(ii))
    END DO

    scale = 1.0_DFP
  END IF

  DO ii = 1, nips
    args(1:nsd) = facetElemsd%coord(1:nsd, ii)
    CALL func%Get(args=args, val=funcValue(ii))

    vertexInterpol = DOT_PRODUCT(facetElemsd%N(1:tVertices, ii), &
                                 vertexVal(1:tVertices))

    funcValue(ii) = funcValue(ii) - scale * vertexInterpol
  END DO

CASE (TypeFEVariableOpt%vector)
  icompo0 = Input(default=1_I4B, option=icompo)

#ifdef DEBUG_VER
  isok = tReturns .GE. icompo0
  CALL AssertError1(isok, myName, &
                    "The user function must return at least "// &
                    ToString(icompo0)//" values")
#endif

  ALLOCATE (temp_ans(tReturns))

  IF (onlyFaceBubble) THEN
    faceCon = FacetConnectivity_Quadrangle()
    xijLine(1:nsd, 1:tVertices) = xij(1:nsd, &
                                      faceCon(1:tVertices, localFaceNumber))

    DO ii = 1, tVertices
      args(1:nsd) = xijLine(1:nsd, ii)
      CALL func%Get_(args=args, val=temp_ans, tsize=tReturns)
      vertexVal(ii) = temp_ans(icompo0)
    END DO

    scale = math%one
  END IF

  DO ii = 1, nips
    args(1:nsd) = facetElemsd%coord(1:nsd, ii)
    CALL func%Get_(args=args, val=temp_ans, tsize=tReturns)
    funcValue(ii) = temp_ans(icompo0)

    vertexInterpol = DOT_PRODUCT(facetElemsd%N(1:tVertices, ii), &
                                 vertexVal(1:tVertices))

    funcValue(ii) = funcValue(ii) - scale * vertexInterpol
  END DO

CASE DEFAULT

#ifdef DEBUG_VER
  CALL AssertError1(math%no, myName, &
                    "The user function must return a scalar or a vector")
#endif

END SELECT

CALL GetL2ProjectionDOFValueFromQuadrature( &
  elemsd=facetElemsd, func=funcValue, ans=ans, tsize=tsize, &
  massMat=massMat, ipiv=ipiv, skipVertices=onlyFaceBubble, &
  tVertices=tVertices)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetFacetDOFValueFromSTFunc

!----------------------------------------------------------------------------
!                                                            GetFacetDOFValue
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetSTFacetDOFValueFromSTFunc
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetSTFacetDOFValueFromSTFunc()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B), PARAMETER :: tSpaceVertices = 2, tTimeVertices = 2
INTEGER(I4B) :: ii, jj, kk, nips, nns, nsd, faceCon(tSpaceVertices, 4), &
                ips, ipt, nipt, in_nns, in_nnt, tsize, nnt, tReturns, tArgs
REAL(DFP) :: args(4), xijLine(3, tSpaceVertices), vertexInterpol, areal

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
tArgs = func%GetNumArgs()
isok = tArgs .GE. 4_I4B
CALL AssertError1( &
  isok, myName, "User function must have at least 4 arguments, (x,y,z,t)")
#endif

nnt = timeElemsd%nns
nipt = timeElemsd%nips
nips = facetElemsd%nips
nns = facetElemsd%nns

nrowStart = 1
nrowEnd = nns
ncolStart = 1
ncolEnd = nnt
nsd = obj%opt%GetNSD()
args = math%zero

#ifdef DEBUG_VER
tReturns = func%GetNumReturns()
isok = tReturns .EQ. 1
CALL AssertError2( &
  tReturns, math%one_i, myName, &
  "The user function must return a single value, "// &
  "a=tReturns, b=1")
#endif

! faceCon contains the facet connectivity of quadrangle element
faceCon = FacetConnectivity_Quadrangle()

! xijLine contains the x1 and x2 coordinates of the line (end points)
xijLine(1:nsd, 1:tSpaceVertices) = xij(1:nsd, &
                                       faceCon(1:tSpaceVertices, &
                                               localFaceNumber))

! Now we form space-time vertex values of func
DO jj = 1, tTimeVertices
  args(4) = times(jj)
  DO ii = 1, tSpaceVertices
    args(1:nsd) = xijLine(1:nsd, ii)
    CALL func%Get(args=args, val=ans(ii, jj))
  END DO
END DO

! The vertex part is always subtracted, because the projections below skip
! the vertex functions. onlyFaceBubble only selects the active rows.

! (jj = 1) : Making Col 1 by projecting at bottom space-time slab, tn
! this projection is on line space elements
!
! (jj = 2) : Making Col 2 by projecting at bottom space-time slab, tn+1
! this projection is on line space elements
DO jj = 1, tTimeVertices
  args(4) = times(jj)
  DO ips = 1, nips
    args(1:nsd) = facetElemsd%coord(1:nsd, ips)
    CALL func%Get(args=args, val=funcValue(ips, 1))

    vertexInterpol = DOT_PRODUCT(facetElemsd%N(1:tSpaceVertices, ips), &
                                 ans(1:tSpaceVertices, jj))

    funcValue(ips, 1) = funcValue(ips, 1) - vertexInterpol
  END DO

  CALL GetL2ProjectionDOFValueFromQuadrature( &
    elemsd=facetElemsd, func=funcValue(:, 1), ans=temp, tsize=tsize, &
    massMat=massMat, ipiv=ipiv, skipVertices=math%yes, &
    tVertices=tSpaceVertices)

  DO ii = 1, tsize
    ans(tSpaceVertices + ii, jj) = temp(ii)
  END DO
END DO

! Making Row 1 by projecting at left space-time slab, xn
! this projection is on time elements (line)
DO jj = 1, tSpaceVertices
  args(1:nsd) = xijLine(1:nsd, jj)

  DO ipt = 1, nipt
    args(4) = timeElemsd%coord(1, ipt)
    CALL func%Get(args=args, val=funcValue(ipt, 1))

    vertexInterpol = DOT_PRODUCT(timeElemsd%N(1:tTimeVertices, ipt), &
                                 ans(jj, 1:tTimeVertices))

    funcValue(ipt, 1) = funcValue(ipt, 1) - vertexInterpol
  END DO

  CALL GetL2ProjectionDOFValueFromQuadrature( &
    elemsd=timeElemsd, func=funcValue(:, 1), ans=temp, &
    tsize=tsize, massMat=massMat, ipiv=ipiv, &
    skipVertices=math%yes, tVertices=tTimeVertices)

  DO ii = 1, tsize
    ans(jj, tTimeVertices + ii) = temp(ii)
  END DO
END DO

! Making data starting from Row 3 and Col 3 by projecting
! at interior space-time slab, here we will need space time projection
DO ipt = 1, nipt
  args(4) = timeElemsd%coord(1, ipt)

  DO ips = 1, nips
    args(1:nsd) = facetElemsd%coord(1:nsd, ips)
    CALL func%Get(args=args, val=funcValue(ips, ipt))

    vertexInterpol = math%zero

    ! Bottom ST-slab Projection, at time tn
    ! Top ST-slab Projection, at time tn+1
    DO jj = 1, tTimeVertices
      areal = DOT_PRODUCT(facetElemsd%N(1:nns, ips), ans(1:nns, jj))
      vertexInterpol = vertexInterpol + areal * timeElemsd%N(jj, ipt)
    END DO

    ! Left ST-slab Projection at x1
    ! Right ST-slab Projection at x2
    DO jj = 1, tSpaceVertices
      areal = DOT_PRODUCT(timeElemsd%N(1:nnt, ipt), ans(jj, 1:nnt))
      vertexInterpol = vertexInterpol + areal * facetElemsd%N(jj, ips)
    END DO

    ! The vertex-vertex terms ans(ii, jj) N_ii T_jj are in both sums
    ! above, so they are removed once here
    DO jj = 1, tTimeVertices
      DO ii = 1, tSpaceVertices
        vertexInterpol = vertexInterpol - ans(ii, jj) &
                         * facetElemsd%N(ii, ips) * timeElemsd%N(jj, ipt)
      END DO
    END DO

    funcValue(ips, ipt) = funcValue(ips, ipt) - vertexInterpol

  END DO
END DO

CALL GetL2ProjectionDOFValueFromQuadrature( &
  elemsd=facetElemsd, timeElemsd=timeElemsd, func=funcValue, ans=temp, &
  tsize=tsize, massMat=massMat, ipiv=ipiv, skipVertices=math%yes, &
  tSpaceVertices=tSpaceVertices, tTimeVertices=tTimeVertices)

in_nnt = nnt - tTimeVertices
in_nns = nns - tSpaceVertices

DO jj = 1, in_nnt
  DO ii = 1, in_nns
    kk = (jj - 1) * in_nns + ii
    ans(tSpaceVertices + ii, tTimeVertices + jj) = temp(kk)
  END DO
END DO

IF (onlyFaceBubble) THEN
  nrowStart = tSpaceVertices + 1
  nrowEnd = nns

  ncolStart = 1
  ncolEnd = nnt
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetSTFacetDOFValueFromSTFunc

!----------------------------------------------------------------------------
!                                                            GetFacetDOFValue
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetSTFacetDOFValueFromConstant
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetSTFacetDOFValueFromConstant()"
#endif

INTEGER(I4B), PARAMETER :: tSpaceVertices = 2, tTimeVertices = 2
INTEGER(I4B) :: ii, jj, kk, nips, nns, nsd, faceCon(tSpaceVertices, 4), &
                ips, ipt, nipt, in_nns, in_nnt, tsize, nnt
REAL(DFP) :: xijLine(3, tSpaceVertices), vertexInterpol, areal

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

nnt = timeElemsd%nns
nipt = timeElemsd%nips

nips = facetElemsd%nips
nns = facetElemsd%nns

nrowStart = 1
nrowEnd = nns

ncolStart = 1
ncolEnd = nnt

nsd = obj%opt%GetNSD()

! faceCon contains the facet connectivity of quadrangle element
faceCon = FacetConnectivity_Quadrangle()

! xijLine contains the x1 and x2 coordinates of the line (end points)
xijLine(1:nsd, 1:tSpaceVertices) = xij(1:nsd, &
                                       faceCon(1:tSpaceVertices, &
                                               localFaceNumber))

! Now we form space-time vertex values of func
ans(1:tSpaceVertices, 1:tTimeVertices) = math%one

! The vertex part is always subtracted, because the projections below skip
! the vertex functions. onlyFaceBubble only selects the active rows.

! (jj = 1) : Making Col 1 by projecting at bottom space-time slab, tn
! this projection is on line space elements
!
! (jj = 2) : Making Col 2 by projecting at bottom space-time slab, tn+1
! this projection is on line space elements
DO jj = 1, tTimeVertices

  DO ips = 1, nips
    funcValue(ips, 1) = math%one
    vertexInterpol = DOT_PRODUCT(facetElemsd%N(1:tSpaceVertices, ips), &
                                 ans(1:tSpaceVertices, jj))
    funcValue(ips, 1) = funcValue(ips, 1) - vertexInterpol
  END DO

  CALL GetL2ProjectionDOFValueFromQuadrature( &
    elemsd=facetElemsd, func=funcValue(:, 1), ans=temp, tsize=tsize, &
    massMat=massMat, ipiv=ipiv, skipVertices=math%yes, &
    tVertices=tSpaceVertices)

  DO ii = 1, tsize
    ans(tSpaceVertices + ii, jj) = temp(ii)
  END DO

END DO

! Making Row 1 by projecting at left space-time slab, xn
! this projection is on time elements (line)
DO jj = 1, tSpaceVertices

  DO ipt = 1, nipt
    funcValue(ipt, 1) = 1.0_DFP
    vertexInterpol = DOT_PRODUCT(timeElemsd%N(1:tTimeVertices, ipt), &
                                 ans(jj, 1:tTimeVertices))
    funcValue(ipt, 1) = funcValue(ipt, 1) - vertexInterpol
  END DO

  CALL GetL2ProjectionDOFValueFromQuadrature( &
    elemsd=timeElemsd, func=funcValue(:, 1), ans=temp, tsize=tsize, &
    massMat=massMat, ipiv=ipiv, skipVertices=math%yes, &
    tVertices=tTimeVertices)

  DO ii = 1, tsize
    ans(jj, tTimeVertices + ii) = temp(ii)
  END DO
END DO

! Making data starting from Row 3 and Col 3 by projecting
! at interior space-time slab, here we will need space time projection
DO ipt = 1, nipt

  DO ips = 1, nips

    funcValue(ips, ipt) = math%one

    vertexInterpol = math%zero

    ! Bottom ST-slab Projection, at time tn
    ! Top ST-slab Projection, at time tn+1
    DO jj = 1, tTimeVertices
      areal = DOT_PRODUCT(facetElemsd%N(1:nns, ips), ans(1:nns, jj))
      vertexInterpol = vertexInterpol + areal * timeElemsd%N(jj, ipt)
    END DO

    ! Left ST-slab Projection at x1
    ! Right ST-slab Projection at x2
    DO jj = 1, tSpaceVertices
      areal = DOT_PRODUCT(timeElemsd%N(1:nnt, ipt), ans(jj, 1:nnt))
      vertexInterpol = vertexInterpol + areal * facetElemsd%N(jj, ips)
    END DO

    ! The vertex-vertex terms ans(ii, jj) N_ii T_jj are in both sums
    ! above, so they are removed once here
    DO jj = 1, tTimeVertices
      DO ii = 1, tSpaceVertices
        vertexInterpol = vertexInterpol - ans(ii, jj) &
                         * facetElemsd%N(ii, ips) * timeElemsd%N(jj, ipt)
      END DO
    END DO

    funcValue(ips, ipt) = funcValue(ips, ipt) - vertexInterpol

  END DO
END DO

CALL GetL2ProjectionDOFValueFromQuadrature( &
  elemsd=facetElemsd, timeElemsd=timeElemsd, func=funcValue, ans=temp, &
  tsize=tsize, massMat=massMat, ipiv=ipiv, skipVertices=math%yes, &
  tSpaceVertices=tSpaceVertices, tTimeVertices=tTimeVertices)

in_nnt = nnt - tTimeVertices
in_nns = nns - tSpaceVertices

DO jj = 1, in_nnt
  DO ii = 1, in_nns
    kk = (jj - 1) * in_nns + ii
    ans(tSpaceVertices + ii, tTimeVertices + jj) = temp(kk)
  END DO
END DO

IF (onlyFaceBubble) THEN
  nrowStart = tSpaceVertices + 1
  nrowEnd = nns

  ncolStart = 1
  ncolEnd = nnt
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetSTFacetDOFValueFromConstant

!----------------------------------------------------------------------------
!                                                             FixOrientOfNptrs
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_FixOrientOfNptrs
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_FixOrientOfNptrs()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%opt%Quadrangle_FixOrientOfNptrs(nptrs=nptrs, tsize=tsize)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_FixOrientOfNptrs

!----------------------------------------------------------------------------
!                                                              Include Error
!----------------------------------------------------------------------------

#include "../../../include/errors.F90"

END SUBMODULE Methods

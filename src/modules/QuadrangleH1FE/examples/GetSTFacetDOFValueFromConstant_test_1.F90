!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: GetFacetDOFValue (space-time constant) of QuadrangleH1FE_
!
! Space and time are cubic Lagrange, so the facet has 4 x 4 DOFs. A
! Lagrange basis sums to one, so every DOF of the constant function 1 is
! one. onlyFaceBubble changes the active rows but not the DOF values.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE LineH1LagrangeFE_Class, ONLY: LineH1LagrangeFE_
USE QuadrangleH1LagrangeFE_Class, ONLY: QuadrangleH1LagrangeFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: times(2) = [1.0_DFP, 1.5_DFP]
TYPE(QuadrangleH1LagrangeFE_) :: obj, geometry
TYPE(LineH1LagrangeFE_) :: timeFE, timeGeometry
TYPE(ElemShapeData_) :: shapes, facets, geoShapes, geoFacets
TYPE(ElemShapeData_) :: timeShapes, geoTimeShapes
TYPE(QuadraturePoint_) :: quad, facetQuad, timeQuad
REAL(DFP) :: xij(2, 4), timeCoords(1, 2)
REAL(DFP) :: ans(4, 4), massMat(16, 16), samples(100, 100), temp(16)
INTEGER(I4B) :: ipiv(16), r1, r2, c1, c2

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Quadrangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, &
                  ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., &
                  quadratureIsOrder=.TRUE., &
                  quadratureOrder=[4_I4B])

xij(:, 1) = [0.0_DFP, 0.0_DFP]
xij(:, 2) = [1.0_DFP, 0.0_DFP]
xij(:, 3) = [1.0_DFP, 1.0_DFP]
xij(:, 4) = [0.0_DFP, 1.0_DFP]

CALL geometry%Copy(obj)
CALL obj%SetOrder(order=3_I4B)
CALL obj%SetQuadratureOrder(order1=8_I4B)
CALL obj%GetGlobalFacetElemShapeData2(geofeptr=geometry, &
                                      elemsd=shapes, facetElemsd=facets, &
                                      geoElemsd=geoShapes, &
                                      geoFacetElemsd=geoFacets, quad=quad, &
                                      facetQuad=facetQuad, &
                                      xij=xij, localFaceNumber=1_I4B)

CALL timeFE%Initiate(elemType=TypeElemNameOpt%Line, nsd=1_I4B, &
                     baseContinuity="H1", baseInterpolation="Lagrange", &
                     order=1_I4B, &
                     ipType=TypeInterpolationOpt%Equidistance, &
                     quadratureIsHomogeneous=.TRUE., &
                     quadratureIsOrder=.TRUE., &
                     quadratureOrder=[8_I4B])
CALL timeGeometry%Copy(timeFE)
CALL timeFE%SetOrder(order=3_I4B)
timeCoords(1, :) = times
CALL timeFE%GetQuadraturePoints(quad=timeQuad)
CALL timeFE%GetLocalElemShapeData(elemsd=timeShapes, quad=timeQuad)
CALL timeGeometry%GetLocalElemShapeData(elemsd=geoTimeShapes, &
                                        quad=timeQuad)
CALL timeFE%GetGlobalElemShapeData(elemsd=timeShapes, &
                                   geoelemsd=geoTimeShapes, xij=timeCoords)

! Test 1: onlyFaceBubble false, all rows are active
BLOCK
  CALL Check(onlyFaceBubble=.FALSE., firstRow=1_I4B, msg="all DOFs")
END BLOCK

! Test 2: onlyFaceBubble true, the rows start after the two vertices
BLOCK
  CALL Check(onlyFaceBubble=.TRUE., firstRow=3_I4B, msg="face bubble")
END BLOCK

CALL obj%DEALLOCATE()
CALL geometry%DEALLOCATE()
CALL timeFE%DEALLOCATE()
CALL timeGeometry%DEALLOCATE()

CONTAINS

SUBROUTINE Check(onlyFaceBubble, firstRow, msg)
  LOGICAL(LGT), INTENT(IN) :: onlyFaceBubble
  !! passed to GetFacetDOFValue
  INTEGER(I4B), INTENT(IN) :: firstRow
  !! expected first active row
  CHARACTER(*), INTENT(IN) :: msg
  !! name of the case in the test message

  ans = 0.0_DFP
  CALL obj%GetFacetDOFValue(elemsd=shapes, facetElemsd=facets, &
                            timeElemsd=timeShapes, xij=xij, times=times, &
                            localFaceNumber=1_I4B, ans=ans, &
                            nrowStart=r1, nrowEnd=r2, ncolStart=c1, &
                            ncolEnd=c2, massMat=massMat, ipiv=ipiv, &
                            funcValue=samples, temp=temp, &
                            onlyFaceBubble=onlyFaceBubble)

  CALL OK(r1 .EQ. firstRow .AND. r2 .EQ. 4_I4B .AND. c1 .EQ. 1_I4B .AND. &
          c2 .EQ. 4_I4B, msg//": active rows and columns")
  CALL OK(ALL(ABS(ans(r1:r2, c1:c2) - 1.0_DFP) .LT. tol), &
          msg//": all active DOF values are one")
END SUBROUTINE Check

END PROGRAM main

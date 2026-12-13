!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Prepare and map cell shape data in one call
!
! GetGlobalElemShapeData2 builds the quadrature, evaluates the local
! shape data of the element and of the geometry, and maps them to the
! physical cell. The cell is the right
! triangle with legs of length 2. Its area is 2 and the integral of x
! over it is 4/3. With doNotInitQuad=.TRUE. the given quad is reused.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TriangleH1LagrangeFE_Class, ONLY: TriangleH1LagrangeFE_
IMPLICIT NONE
TYPE(TriangleH1LagrangeFE_) :: obj
TYPE(TriangleH1LagrangeFE_) :: geometry
TYPE(ElemShapeData_) :: elemsd, geoElemsd
TYPE(QuadraturePoint_) :: quad
REAL(DFP) :: xij(2, 3)
INTEGER(I4B) :: nips
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., &
                  quadratureIsOrder=.TRUE., quadratureOrder=[4_I4B])
CALL geometry%Copy(obj)

xij(:, 1) = [0.0_DFP, 0.0_DFP]
xij(:, 2) = [2.0_DFP, 0.0_DFP]
xij(:, 3) = [0.0_DFP, 2.0_DFP]

CALL obj%GetGlobalElemShapeData2(geofeptr=geometry, elemsd=elemsd, &
                                 geoelemsd=geoElemsd, xij=xij, quad=quad)
nips = elemsd%nips

! Test 1: the quadrature is built from the stored options
BLOCK
  CALL OK(nips .EQ. obj%GetTotalQuadraturePoints(), "quadrature built")
END BLOCK

! Test 2: area of the cell
BLOCK
  CALL OK(ABS(SUM(elemsd%ws(1:nips) * elemsd%js(1:nips)) - 2.0_DFP) &
          .LT. tol, "area is 2")
END BLOCK

! Test 3: integral of x over the cell
BLOCK
  CALL OK(ABS(SUM(elemsd%ws(1:nips) * elemsd%js(1:nips) * &
                  elemsd%coord(1, 1:nips)) - 4.0_DFP / 3.0_DFP) &
          .LT. tol, "integral of x is 4/3")
END BLOCK

! Test 4: physical gradient of the linear shape functions
BLOCK
  ! N1 = 1 - (x + y) / 2, N2 = x / 2, N3 = y / 2
  CALL OK(ALL(ABS(elemsd%dNdXt(1, 1, 1:nips) + 0.5_DFP) .LT. tol), &
          "dN1/dx = -1/2")
  CALL OK(ALL(ABS(elemsd%dNdXt(2, 1, 1:nips) - 0.5_DFP) .LT. tol), &
          "dN2/dx = 1/2")
  CALL OK(ALL(ABS(elemsd%dNdXt(3, 2, 1:nips) - 0.5_DFP) .LT. tol), &
          "dN3/dy = 1/2")
END BLOCK

! Test 5: reuse quad with doNotInitQuad
BLOCK
  CALL obj%GetGlobalElemShapeData2(geofeptr=geometry, elemsd=elemsd, &
                                   geoelemsd=geoElemsd, xij=xij, &
                                   quad=quad, doNotInitQuad=.TRUE.)
  CALL OK(elemsd%nips .EQ. nips, "doNotInitQuad: same points")
  CALL OK(ABS(SUM(elemsd%ws(1:nips) * elemsd%js(1:nips)) - 2.0_DFP) &
          .LT. tol, "doNotInitQuad: area is 2")
END BLOCK

CALL obj%DEALLOCATE()
CALL geometry%DEALLOCATE()
END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Tetrahedron Lagrange shapes on the unit domain and with
! anisoOrder
!
! Test 1 uses the unit reference tetrahedron. The shapes must be one at
! their own node and zero at the other nodes.
! Test 2 sets the order with anisoOrder. A tetrahedron has one order, so
! anisoOrder(1) = 2 gives the same shapes as order 2.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: QuadPoint_Set => Set
USE Test_Method, ONLY: OK
USE TetrahedronInterpolationUtility, ONLY: InterpolationPoint_Tetrahedron_
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-9_DFP
TYPE(BasisOpt_) :: obj
TYPE(ElemShapeData_) :: shapes, isoShapes
TYPE(QuadraturePoint_) :: quad
REAL(DFP) :: unitCoord(3, 8)

CALL e%SetQuietMode(math%yes)

unitCoord = 0.0_DFP
unitCoord(1, 2) = 1.0_DFP
unitCoord(2, 3) = 1.0_DFP
unitCoord(3, 4) = 1.0_DFP

CALL obj%Initiate(elemType=TypeElemNameOpt%Tetrahedron, nsd=3_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=2_I4B, &
                  ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=math%yes, &
                  quadratureIsOrder=math%yes, quadratureOrder=[4_I4B])

! Test 1: unit domain, the shapes at the nodes form the identity matrix
BLOCK
  REAL(DFP) :: nodes(3, 10), eye(10, 10)
  INTEGER(I4B) :: nrow, ncol, ii

  CALL obj%SetParam(refElemDomain="U", refelemCoord=unitCoord)
  CALL InterpolationPoint_Tetrahedron_( &
    order=2_I4B, ipType=TypeInterpolationOpt%Equidistance, ans=nodes, &
    nrow=nrow, ncol=ncol, layout="VEFC", xij=unitCoord(1:3, 1:4))

  CALL QuadPoint_Set(obj=quad, points=nodes, &
                     weights=SPREAD(1.0_DFP, 1, 10))

  CALL obj%TetrahedronH1LagFE_GetLocalElemShapeData(elemsd=shapes, quad=quad)
  eye = 0.0_DFP
  DO ii = 1, 10
    eye(ii, ii) = 1.0_DFP
  END DO
  CALL OK(shapes%nns .EQ. 10_I4B .AND. shapes%nips .EQ. 10_I4B, &
          "unit domain: sizes")
  CALL OK(ALL(ABS(shapes%N(1:10, 1:10) - eye) .LT. tol), &
          "unit domain: N(i, j) is one at node i and zero elsewhere")
  CALL OK(ALL(ABS(SUM(shapes%dNdXi(1:10, 1:3, 1:10), DIM=1)) .LT. tol), &
          "unit domain: gradients add up to zero")
END BLOCK

! Test 2: anisoOrder(1) = 2 gives the same shapes as order 2
BLOCK
  INTEGER(I4B) :: n

  CALL obj%Tetrahedron_GetQuadraturePoints(quad)
  CALL obj%TetrahedronH1LagFE_GetLocalElemShapeData(elemsd=isoShapes, &
                                                    quad=quad)
  CALL obj%SetAnisotropicOrder(anisoOrder=[2_I4B])
  CALL obj%TetrahedronH1LagFE_GetLocalElemShapeData(elemsd=shapes, quad=quad)
  n = shapes%nips
  CALL OK(shapes%nns .EQ. 10_I4B, "anisoOrder: ten functions")
  CALL OK(ALL(ABS(shapes%N(1:10, 1:n) - isoShapes%N(1:10, 1:n)) .LT. tol), &
          "anisoOrder: same values as order 2")
  CALL OK(ALL(ABS(shapes%dNdXi(1:10, 1:3, 1:n) &
                  - isoShapes%dNdXi(1:10, 1:3, 1:n)) .LT. tol), &
          "anisoOrder: same gradients as order 2")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main

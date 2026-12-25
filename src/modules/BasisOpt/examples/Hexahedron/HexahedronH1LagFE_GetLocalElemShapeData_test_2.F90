!> author: Vikas Sharma, Ph. D.
! date: 2026-12-18
! summary: Hexahedron Lagrange shapes at their own nodes
!
! At the interpolation points, function i is 1 at node i and 0 at the
! other nodes, and the orders of the nodes and of the functions agree.
! The test uses the points themselves as quadrature points.
!
! - Test 1: order 2, equidistant points.
! - Test 2: orders (2, 1, 3), Gauss-Legendre-Lobatto points.
! - Test 3: order 0 gives one constant function.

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
USE HexahedronInterpolationUtility, ONLY: InterpolationPoint_Hexahedron_
USE QuadraturePoint_Method, ONLY: QuadPoint_Set => Set
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

CALL CheckNodes([2, 2, 2], TypeInterpolationOpt%Equidistance, &
                "order 2, equidistant: ")
CALL CheckNodes([2, 1, 3], TypeInterpolationOpt%GaussLegendreLobatto, &
                "orders 2, 1, 3, GLL: ")

! Test 3: order 0
BLOCK
  TYPE(BasisOpt_) :: obj
  TYPE(ElemShapeData_) :: shapes
  TYPE(QuadraturePoint_) :: quad
  INTEGER(I4B) :: n

  CALL obj%Initiate(elemType=TypeElemNameOpt%Hexahedron, nsd=3_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=0_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                    quadratureIsHomogeneous=math%yes, &
                    quadratureIsOrder=math%yes, quadratureOrder=[2_I4B])
  CALL obj%Hexahedron_GetQuadraturePoints(quad)
  CALL obj%HexahedronH1LagFE_GetLocalElemShapeData(elemsd=shapes, quad=quad)
  n = shapes%nips
  CALL OK(shapes%nns .EQ. 1_I4B, "order 0: one function")
  CALL OK(ALL(ABS(shapes%N(1, 1:n) - 1.0_DFP) .LT. 1.0E-12_DFP) .AND. &
          ALL(ABS(shapes%dNdXi(1, 1:3, 1:n)) .LT. 1.0E-12_DFP), &
          "order 0: constant function")
  CALL obj%DEALLOCATE()
END BLOCK

CONTAINS

SUBROUTINE CheckNodes(ord, ipType, msg)
  INTEGER(I4B), INTENT(IN) :: ord(3)
  INTEGER(I4B), INTENT(IN) :: ipType
  CHARACTER(*), INTENT(IN) :: msg
  REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
  TYPE(BasisOpt_) :: obj
  TYPE(ElemShapeData_) :: shapes
  TYPE(QuadraturePoint_) :: quad
  REAL(DFP) :: coord(3, 8), nodes(3, 64)
  REAL(DFP), ALLOCATABLE :: eye(:, :)
  INTEGER(I4B) :: nrow, ncol, n, ii

  CALL obj%Initiate(elemType=TypeElemNameOpt%Hexahedron, nsd=3_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange", &
                    anisoOrder=ord, ipType=ipType, &
                    quadratureIsHomogeneous=math%yes, &
                    quadratureIsOrder=math%yes, quadratureOrder=[2_I4B])

  CALL obj%GetRefElemCoord(ans=coord, nrow=nrow, ncol=ncol)
  CALL InterpolationPoint_Hexahedron_( &
    p=ord(1), q=ord(2), r=ord(3), ipType1=ipType, ipType2=ipType, &
    ipType3=ipType, ans=nodes, nrow=nrow, ncol=ncol, layout="VEFC", &
    xij=coord(1:3, 1:8))
  n = ncol

  CALL QuadPoint_Set(obj=quad, points=nodes(1:3, 1:n), &
                     weights=SPREAD(1.0_DFP, 1, n))

  CALL obj%HexahedronH1LagFE_GetLocalElemShapeData(elemsd=shapes, quad=quad)

  ALLOCATE (eye(n, n))
  eye = 0.0_DFP
  DO ii = 1, n
    eye(ii, ii) = 1.0_DFP
  END DO

  CALL OK(shapes%nns .EQ. n, msg//"number of functions")
  CALL OK(ALL(ABS(shapes%N(1:n, 1:n) - eye) .LT. tol), &
          msg//"function i is 1 at node i and 0 at the others")

  CALL obj%DEALLOCATE()
END SUBROUTINE CheckNodes

END PROGRAM main

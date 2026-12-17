!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Tetrahedron Lagrange shapes of order 1, 2 and 3
!
! For each order the test checks the number of functions, the partition
! of unity and the reproduction of a polynomial of the same order and of
! its gradient. The polynomial is f = (1 + x + 2y - z)**p.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE Display_Method, ONLY: ToString
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TetrahedronInterpolationUtility, ONLY: InterpolationPoint_Tetrahedron_
IMPLICIT NONE
INTEGER(I4B) :: p

CALL e%SetQuietMode(math%yes)

DO p = 1, 3
  CALL CheckOrder(p)
END DO

CONTAINS

SUBROUTINE CheckOrder(order)
  INTEGER(I4B), INTENT(IN) :: order
  REAL(DFP), PARAMETER :: tol = 1.0E-9_DFP
  REAL(DFP), PARAMETER :: c(3) = [1.0_DFP, 2.0_DFP, -1.0_DFP]
  TYPE(BasisOpt_) :: obj
  TYPE(ElemShapeData_) :: shapes
  TYPE(QuadraturePoint_) :: quad
  REAL(DFP) :: coord(3, 8), nodes(3, 20), fi(20), s, f, grad(3)
  INTEGER(I4B) :: nns, nips, nrow, ncol, q, k
  LOGICAL :: isok
  CHARACTER(:), ALLOCATABLE :: msg

  msg = "order "//ToString(order)//": "

  CALL obj%Initiate(elemType=TypeElemNameOpt%Tetrahedron, nsd=3_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=order, &
                    ipType=TypeInterpolationOpt%Equidistance, &
                    quadratureIsHomogeneous=math%yes, &
                    quadratureIsOrder=math%yes, quadratureOrder=[6_I4B])

  CALL obj%Tetrahedron_GetQuadraturePoints(quad)
  CALL obj%TetrahedronH1LagFE_GetLocalElemShapeData(elemsd=shapes, quad=quad)

  nns = shapes%nns
  nips = shapes%nips
  CALL OK(nns .EQ. (order + 1) * (order + 2) * (order + 3) / 6, &
          msg//"number of functions")
  CALL OK(ALL(ABS(SUM(shapes%N(1:nns, 1:nips), DIM=1) - 1.0_DFP) &
              .LT. tol), msg//"partition of unity")
  CALL OK(ALL(ABS(SUM(shapes%dNdXi(1:nns, 1:3, 1:nips), DIM=1)) &
              .LT. tol), msg//"gradients add up to zero")

  CALL obj%GetRefElemCoord(ans=coord, nrow=nrow, ncol=ncol)
  CALL InterpolationPoint_Tetrahedron_( &
    order=order, ipType=TypeInterpolationOpt%Equidistance, ans=nodes, &
    nrow=nrow, ncol=ncol, layout="VEFC", xij=coord(1:3, 1:4))
  DO k = 1, nns
    fi(k) = (1.0_DFP + DOT_PRODUCT(c, nodes(1:3, k)))**order
  END DO

  isok = .TRUE.
  DO q = 1, nips
    s = 1.0_DFP + DOT_PRODUCT(c, quad%points(1:3, q))
    f = s**order
    grad = order * s**(order - 1) * c
    isok = isok .AND. ABS(DOT_PRODUCT(fi(1:nns), shapes%N(1:nns, q)) - f) &
           .LT. tol
    DO k = 1, 3
      isok = isok .AND. ABS(DOT_PRODUCT(fi(1:nns), &
                                        shapes%dNdXi(1:nns, k, q)) &
                            - grad(k)) .LT. tol
    END DO
  END DO
  CALL OK(isok, msg//"reproduces a polynomial and its gradient")

  CALL obj%DEALLOCATE()
END SUBROUTINE CheckOrder

END PROGRAM main

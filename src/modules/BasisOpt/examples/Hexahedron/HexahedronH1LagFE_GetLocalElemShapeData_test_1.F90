!> author: Vikas Sharma, Ph. D.
! date: 2026-12-18
! summary: Hexahedron Lagrange shapes of orders 1, 2, 3 and (1, 2, 3)
!
! For each set of orders (p, q, r) the test checks the number of
! functions, the partition of unity, and that the gradients add up to
! zero. It also checks that the functions reproduce the polynomial
! f = (2 + x)**p (3 + y)**q (4 - z)**r and its gradient, with the nodal
! values taken at the interpolation points of InterpolationPoint_Hexahedron_.
! This also checks that the functions follow the order of those points.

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
USE HexahedronInterpolationUtility, ONLY: InterpolationPoint_Hexahedron_
USE Test_Method, ONLY: OK
IMPLICIT NONE
INTEGER(I4B) :: p

CALL e%SetQuietMode(math%yes)

DO p = 1, 3
  CALL CheckOrder([p, p, p])
END DO
CALL CheckOrder([1, 2, 3])

CONTAINS

SUBROUTINE CheckOrder(ord)
  INTEGER(I4B), INTENT(IN) :: ord(3)
  REAL(DFP), PARAMETER :: tol = 1.0E-9_DFP
  INTEGER(I4B), PARAMETER :: equi = TypeInterpolationOpt%Equidistance
  TYPE(BasisOpt_) :: obj
  TYPE(ElemShapeData_) :: shapes
  TYPE(QuadraturePoint_) :: quad
  REAL(DFP) :: coord(3, 8), nodes(3, 64), fi(64), f, grad(3), x(3)
  INTEGER(I4B) :: nns, nips, nrow, ncol, q, k
  LOGICAL :: isok
  CHARACTER(:), ALLOCATABLE :: msg

  msg = "orders "//ToString(ord(1))//ToString(ord(2))//ToString(ord(3))// &
        ": "

  IF (ALL(ord .EQ. ord(1))) THEN
    CALL obj%Initiate(elemType=TypeElemNameOpt%Hexahedron, nsd=3_I4B, &
                      baseContinuity="H1", baseInterpolation="Lagrange", &
                      order=ord(1), ipType=equi, &
                      quadratureIsHomogeneous=math%yes, &
                      quadratureIsOrder=math%yes, quadratureOrder=[6_I4B])
  ELSE
    CALL obj%Initiate(elemType=TypeElemNameOpt%Hexahedron, nsd=3_I4B, &
                      baseContinuity="H1", baseInterpolation="Lagrange", &
                      anisoOrder=ord, ipType=equi, &
                      quadratureIsHomogeneous=math%yes, &
                      quadratureIsOrder=math%yes, quadratureOrder=[6_I4B])
  END IF

  CALL obj%Hexahedron_GetQuadraturePoints(quad)
  CALL obj%HexahedronH1LagFE_GetLocalElemShapeData(elemsd=shapes, quad=quad)

  nns = shapes%nns
  nips = shapes%nips
  CALL OK(nns .EQ. PRODUCT(ord + 1), msg//"number of functions")
  CALL OK(ALL(ABS(SUM(shapes%N(1:nns, 1:nips), DIM=1) - 1.0_DFP) &
              .LT. tol), msg//"partition of unity")
  CALL OK(ALL(ABS(SUM(shapes%dNdXi(1:nns, 1:3, 1:nips), DIM=1)) &
              .LT. tol), msg//"gradients add up to zero")

  CALL obj%GetRefElemCoord(ans=coord, nrow=nrow, ncol=ncol)
  CALL InterpolationPoint_Hexahedron_( &
    p=ord(1), q=ord(2), r=ord(3), ipType1=equi, ipType2=equi, &
    ipType3=equi, ans=nodes, nrow=nrow, ncol=ncol, layout="VEFC", &
    xij=coord(1:3, 1:8))
  DO k = 1, nns
    fi(k) = Fun(nodes(1:3, k), ord)
  END DO

  isok = .TRUE.
  DO q = 1, nips
    x = quad%points(1:3, q)
    f = Fun(x, ord)
    grad(1) = ord(1) * (2.0_DFP + x(1))**(ord(1) - 1) &
              * (3.0_DFP + x(2))**ord(2) * (4.0_DFP - x(3))**ord(3)
    grad(2) = ord(2) * (2.0_DFP + x(1))**ord(1) &
              * (3.0_DFP + x(2))**(ord(2) - 1) * (4.0_DFP - x(3))**ord(3)
    grad(3) = -ord(3) * (2.0_DFP + x(1))**ord(1) &
              * (3.0_DFP + x(2))**ord(2) * (4.0_DFP - x(3))**(ord(3) - 1)
    isok = isok .AND. ABS(DOT_PRODUCT(fi(1:nns), shapes%N(1:nns, q)) - f) &
           .LT. tol * ABS(f)
    DO k = 1, 3
      isok = isok .AND. ABS(DOT_PRODUCT(fi(1:nns), &
                                        shapes%dNdXi(1:nns, k, q)) &
                            - grad(k)) .LT. tol * ABS(f)
    END DO
  END DO
  CALL OK(isok, msg//"reproduces a polynomial and its gradient")

  CALL obj%DEALLOCATE()
END SUBROUTINE CheckOrder

PURE FUNCTION Fun(x, ord) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x(3)
  INTEGER(I4B), INTENT(IN) :: ord(3)
  REAL(DFP) :: ans
  ans = (2.0_DFP + x(1))**ord(1) * (3.0_DFP + x(2))**ord(2) &
        * (4.0_DFP - x(3))**ord(3)
END FUNCTION Fun

END PROGRAM main

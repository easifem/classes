!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: GetLocalElemShapeData of TetrahedronH1LagrangeFE_
!
! A quadratic element has ten functions. They add up to one, their
! gradients add up to zero, and they reproduce the quadratic function
! x * y, whose node values are known.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TetrahedronH1LagrangeFE_Class, ONLY: FE_ => TetrahedronH1LagrangeFE_
USE TetrahedronH1LagrangeFE_Class, ONLY: &
  NewFE => TetrahedronH1LagrangeFEPointer
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-9_DFP
TYPE(FE_), POINTER :: obj
TYPE(ElemShapeData_) :: shapes
TYPE(QuadraturePoint_) :: quad
REAL(DFP) :: refCoord(3, 8), nodes(3, 10), fi(10), x, y
INTEGER(I4B) :: nips, q, nrow, ncol
LOGICAL :: isok

CALL e%SetQuietMode(math%yes)

obj => NewFE(order=2_I4B, nsd=3_I4B, &
             ipType=TypeInterpolationOpt%Equidistance, &
             quadratureOrder=[4_I4B])

CALL obj%GetQuadraturePoints(quad)
CALL obj%GetLocalElemShapeData(elemsd=shapes, quad=quad)
nips = shapes%nips

CALL OK(shapes%nns .EQ. 10_I4B .AND. shapes%xidim .EQ. 3_I4B, &
        "ten functions in 3D")
CALL OK(ALL(ABS(SUM(shapes%N(1:10, 1:nips), DIM=1) - 1.0_DFP) .LT. tol), &
        "partition of unity")
CALL OK(ALL(ABS(SUM(shapes%dNdXi(1:10, 1:3, 1:nips), DIM=1)) .LT. tol), &
        "gradients add up to zero")

CALL obj%opt%GetRefElemCoord(ans=refCoord, nrow=nrow, ncol=ncol)
CALL obj%GetInterpolationPoints( &
  xij=refCoord(1:3, 1:4), ans=nodes, nrow=nrow, ncol=ncol, order=[2_I4B], &
  ipType=[TypeInterpolationOpt%Equidistance])
fi = nodes(1, 1:10) * nodes(2, 1:10)
isok = .TRUE.
DO q = 1, nips
  x = quad%points(1, q)
  y = quad%points(2, q)
  isok = isok .AND. ABS(DOT_PRODUCT(fi, shapes%N(1:10, q)) - x * y) .LT. tol
  isok = isok .AND. ABS(DOT_PRODUCT(fi, shapes%dNdXi(1:10, 1, q)) - y) &
         .LT. tol
  isok = isok .AND. ABS(DOT_PRODUCT(fi, shapes%dNdXi(1:10, 2, q)) - x) &
         .LT. tol
END DO
CALL OK(isok, "reproduces x * y and its gradient")

CALL obj%DEALLOCATE()
DEALLOCATE (obj)
END PROGRAM main

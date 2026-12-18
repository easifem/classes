!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: SetOrder of TetrahedronH1LagrangeFE_
!
! SetOrder sets one isotropic order and the number of DOFs
! (p + 1)(p + 2)(p + 3) / 6. It reads order, then anisoOrder(1), then
! cellOrder(1).

PROGRAM main
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TetrahedronH1LagrangeFE_Class, ONLY: FE_ => TetrahedronH1LagrangeFE_
IMPLICIT NONE
TYPE(FE_) :: obj
INTEGER(I4B) :: order

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Tetrahedron, nsd=3_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, &
                  ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., &
                  quadratureIsOrder=.TRUE., quadratureOrder=[2_I4B])
CALL OK(obj%opt%GetTotalDOF() .EQ. 4_I4B, "order 1: four DOFs")

CALL obj%SetOrder(order=2_I4B)
CALL OK(obj%opt%GetTotalDOF() .EQ. 10_I4B, "order 2: ten DOFs")
CALL obj%opt%GetParam(order=order)
CALL OK(order .EQ. 2_I4B, "order 2: order")

CALL obj%SetOrder(anisoOrder=[3_I4B, 1_I4B, 1_I4B])
CALL OK(obj%opt%GetTotalDOF() .EQ. 20_I4B, "anisoOrder(1) = 3: 20 DOFs")

CALL obj%SetOrder(cellOrder=[4_I4B])
CALL OK(obj%opt%GetTotalDOF() .EQ. 35_I4B, "cellOrder(1) = 4: 35 DOFs")

CALL obj%DEALLOCATE()
END PROGRAM main

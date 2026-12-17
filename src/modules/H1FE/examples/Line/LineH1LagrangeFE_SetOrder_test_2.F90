!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: SetOrder of LineH1LagrangeFE_ with cellOrder
!
! A line element of order p has p + 1 DOFs.
! Test 1: cellOrder alone sets the order.
! Test 2: cellOrder wins over order.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE LineH1LagrangeFE_Class, ONLY: FE_ => LineH1LagrangeFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(FE_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Line, nsd=1_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, &
                  ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., quadratureIsOrder=.TRUE., &
                  quadratureOrder=[6_I4B])

! Test 1: cellOrder alone
BLOCK
  CALL obj%SetOrder(cellOrder=[3_I4B], tCell=1_I4B)
  CALL OK(obj%opt%GetTotalDOF() .EQ. 4_I4B, "cellOrder: DOF count")
END BLOCK

! Test 2: cellOrder and order
BLOCK
  CALL obj%SetOrder(order=1_I4B, cellOrder=[2_I4B], tCell=1_I4B)
  CALL OK(obj%opt%GetTotalDOF() .EQ. 3_I4B, &
          "cellOrder and order: DOF count")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main

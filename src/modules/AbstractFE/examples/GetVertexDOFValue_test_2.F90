!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Evaluate one component of a vector function at the vertices
!
! GetVertexDOFValue evaluates the user function at the vertices of the
! cell. For a vector function icompo selects the component; the default
! is the first one. The function here is the constant vector (2, 5).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeFEVariableOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TriangleH1LagrangeFE_Class, ONLY: TriangleH1LagrangeFE_
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE
TYPE(TriangleH1LagrangeFE_) :: obj
TYPE(UserFunction_) :: func
REAL(DFP) :: xij(2, 3), ans(4)
INTEGER(I4B) :: tsize
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., &
                  quadratureIsOrder=.TRUE., quadratureOrder=[4_I4B])

CALL func%Initiate(name="vector", returnType=TypeFEVariableOpt%vector, &
                   argType=TypeFEVariableOpt%space, numArgs=4_I4B, &
                   numReturns=2_I4B)
CALL func%SetVectorConstantVal(val=[2.0_DFP, 5.0_DFP])

xij(:, 1) = [0.0_DFP, 0.0_DFP]
xij(:, 2) = [1.0_DFP, 0.0_DFP]
xij(:, 3) = [0.0_DFP, 1.0_DFP]

! Test 1: default component is the first one
BLOCK
  ans = -1.0_DFP
  CALL obj%GetVertexDOFValue(ans=ans, tsize=tsize, func=func, xij=xij, &
                             times=0.0_DFP)
  CALL OK(tsize .EQ. 3_I4B, "default: three vertex values")
  CALL OK(ALL(ABS(ans(1:3) - 2.0_DFP) .LT. tol), "default: first component")
  CALL OK(ABS(ans(4) + 1.0_DFP) .LT. tol, "default: ans(4) untouched")
END BLOCK

! Test 2: icompo selects the second component
BLOCK
  CALL obj%GetVertexDOFValue(ans=ans, tsize=tsize, func=func, xij=xij, &
                             times=0.0_DFP, icompo=2_I4B)
  CALL OK(ALL(ABS(ans(1:3) - 5.0_DFP) .LT. tol), "icompo=2: second value")
END BLOCK

CALL func%DEALLOCATE()
CALL obj%DEALLOCATE()
END PROGRAM main

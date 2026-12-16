!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Vertex values of a vector function with 12 components
!
! GetVertexDOFValue accepts a vector function with any number of
! components. The function here is the constant vector (1, 2, ..., 12),
! so component icompo has the value icompo at every vertex.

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
INTEGER(I4B), PARAMETER :: tcompo = 12
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(TriangleH1LagrangeFE_) :: obj
TYPE(UserFunction_) :: func
REAL(DFP) :: xij(2, 3), ans(4), val(tcompo)
INTEGER(I4B) :: tsize, ii

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., &
                  quadratureIsOrder=.TRUE., quadratureOrder=[4_I4B])

val = [(REAL(ii, KIND=DFP), ii=1, tcompo)]
CALL func%Initiate(name="vector", returnType=TypeFEVariableOpt%vector, &
                   argType=TypeFEVariableOpt%space, numArgs=4_I4B, &
                   numReturns=tcompo)
CALL func%SetVectorConstantVal(val=val)

xij(:, 1) = [0.0_DFP, 0.0_DFP]
xij(:, 2) = [1.0_DFP, 0.0_DFP]
xij(:, 3) = [0.0_DFP, 1.0_DFP]

! Test 1: the last component
BLOCK
  ans = -1.0_DFP
  CALL obj%GetVertexDOFValue(ans=ans, tsize=tsize, func=func, xij=xij, &
                             times=0.0_DFP, icompo=tcompo)
  CALL OK(tsize .EQ. 3_I4B, "icompo=12: three vertex values")
  CALL OK(ALL(ABS(ans(1:3) - 12.0_DFP) .LT. tol), "icompo=12: value 12")
  CALL OK(ABS(ans(4) + 1.0_DFP) .LT. tol, "icompo=12: ans(4) untouched")
END BLOCK

! Test 2: the default component of the same function
BLOCK
  CALL obj%GetVertexDOFValue(ans=ans, tsize=tsize, func=func, xij=xij, &
                             times=0.0_DFP)
  CALL OK(ALL(ABS(ans(1:3) - 1.0_DFP) .LT. tol), "default: value 1")
END BLOCK

CALL func%DEALLOCATE()
CALL obj%DEALLOCATE()
END PROGRAM main

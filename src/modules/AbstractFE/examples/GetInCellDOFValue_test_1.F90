!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Project a constant onto the interior DOF of a cubic triangle
!
! GetInCellDOFValue takes the first offset coefficients of ans as known.
! It subtracts their interpolant from the user function at the cell
! quadrature points. Then it projects this residual onto the interior
! shape functions. The result goes to ans(offset+1:offset+tsize).
!
! A cubic Lagrange triangle has nine vertex and edge DOFs and one
! interior DOF. For the constant 2 every Lagrange DOF is 2. With the
! first nine set to 2, the residual is 2 times the interior shape
! function, so the interior DOF is 2.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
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
TYPE(TriangleH1LagrangeFE_) :: geometry
TYPE(UserFunction_) :: func
TYPE(ElemShapeData_) :: cellElemsd, geoCellElemsd
TYPE(QuadraturePoint_) :: cellQuad
REAL(DFP) :: xij(2, 3), ans(10), temp(10), massMat(10, 10)
REAL(DFP), ALLOCATABLE :: funcValue(:)
INTEGER(I4B) :: ipiv(10), tsize
REAL(DFP), PARAMETER :: tol = 1.0E-9_DFP

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., &
                  quadratureIsOrder=.TRUE., quadratureOrder=[4_I4B])

! The geometry stays linear; the solution element becomes cubic.
CALL geometry%Copy(obj)
CALL obj%SetOrder(order=3_I4B)
CALL obj%SetQuadratureOrder(order1=8_I4B)

xij(:, 1) = [0.0_DFP, 0.0_DFP]
xij(:, 2) = [1.0_DFP, 0.0_DFP]
xij(:, 3) = [0.0_DFP, 1.0_DFP]

CALL obj%GetGlobalElemShapeData2(geofeptr=geometry, elemsd=cellElemsd, &
                                 geoelemsd=geoCellElemsd, xij=xij, &
                                 quad=cellQuad)
ALLOCATE (funcValue(cellElemsd%nips))

CALL func%Initiate(name="constant", returnType=TypeFEVariableOpt%scalar, &
                   argType=TypeFEVariableOpt%space, numArgs=4_I4B, &
                   numReturns=1_I4B)
CALL func%SetScalarConstantVal(val=2.0_DFP)

! Test 1: one interior DOF after nine known DOFs
BLOCK
  ans = 0.0_DFP
  ans(1:9) = 2.0_DFP
  CALL obj%GetInCellDOFValue( &
    cellElemsd=cellElemsd, func=func, times=0.0_DFP, ans=ans, &
    temp=temp, tsize=tsize, massMat=massMat, ipiv=ipiv, &
    funcValue=funcValue, offset=9_I4B)
  CALL OK(tsize .EQ. 1_I4B, "one interior DOF")
END BLOCK

! Test 2: the interior DOF of the constant is 2
BLOCK
  CALL OK(ABS(ans(10) - 2.0_DFP) .LT. tol, "interior DOF is 2")
  CALL OK(ALL(ABS(ans(1:9) - 2.0_DFP) .LT. tol), "known DOFs unchanged")
END BLOCK

! Test 3: the full coefficient vector reproduces the constant
BLOCK
  INTEGER(I4B) :: nips
  nips = cellElemsd%nips
  CALL OK(ALL(ABS(MATMUL(TRANSPOSE(cellElemsd%N(1:10, 1:nips)), ans) - &
                  2.0_DFP) .LT. tol), "constant reproduced")
END BLOCK

CALL func%DEALLOCATE()
CALL obj%DEALLOCATE()
CALL geometry%DEALLOCATE()
END PROGRAM main

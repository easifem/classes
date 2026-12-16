!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Interior DOF for a vector function with 12 components
!
! GetInCellDOFValue accepts a vector function with any number of
! components. The function here is the constant vector (1, 2, ..., 12),
! so component icompo is the constant icompo.
!
! A cubic Lagrange triangle has nine vertex and edge DOFs and one
! interior DOF. With the first nine set to icompo, the interior DOF is
! also icompo.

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
INTEGER(I4B), PARAMETER :: tcompo = 12
REAL(DFP), PARAMETER :: tol = 1.0E-9_DFP
TYPE(TriangleH1LagrangeFE_) :: obj
TYPE(TriangleH1LagrangeFE_) :: geometry
TYPE(UserFunction_) :: func
TYPE(ElemShapeData_) :: cellElemsd, geoCellElemsd
TYPE(QuadraturePoint_) :: cellQuad
REAL(DFP) :: xij(2, 3), ans(10), temp(10), massMat(10, 10), val(tcompo)
REAL(DFP), ALLOCATABLE :: funcValue(:)
INTEGER(I4B) :: ipiv(10), tsize, ii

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

val = [(REAL(ii, KIND=DFP), ii=1, tcompo)]
CALL func%Initiate(name="vector", returnType=TypeFEVariableOpt%vector, &
                   argType=TypeFEVariableOpt%space, numArgs=4_I4B, &
                   numReturns=tcompo)
CALL func%SetVectorConstantVal(val=val)

! Test 1: the last component
BLOCK
  ans = 0.0_DFP
  ans(1:9) = 12.0_DFP
  CALL obj%GetInCellDOFValue( &
    cellElemsd=cellElemsd, func=func, times=0.0_DFP, ans=ans, &
    temp=temp, tsize=tsize, massMat=massMat, ipiv=ipiv, &
    funcValue=funcValue, offset=9_I4B, icompo=tcompo)
  CALL OK(tsize .EQ. 1_I4B, "icompo=12: one interior DOF")
  CALL OK(ALL(ABS(ans - 12.0_DFP) .LT. tol), "icompo=12: all DOFs are 12")
END BLOCK

! Test 2: the default component of the same function
BLOCK
  ans = 0.0_DFP
  ans(1:9) = 1.0_DFP
  CALL obj%GetInCellDOFValue( &
    cellElemsd=cellElemsd, func=func, times=0.0_DFP, ans=ans, &
    temp=temp, tsize=tsize, massMat=massMat, ipiv=ipiv, &
    funcValue=funcValue, offset=9_I4B)
  CALL OK(ALL(ABS(ans - 1.0_DFP) .LT. tol), "default: all DOFs are 1")
END BLOCK

CALL func%DEALLOCATE()
CALL obj%DEALLOCATE()
CALL geometry%DEALLOCATE()
END PROGRAM main

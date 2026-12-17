!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: GetInCellDOFValue rejects unsupported user functions
!
! GetInCellDOFValue needs a scalar or vector function with at least four
! arguments (x, y, z, t). A debug build raises an error for any other
! function. SetStopOnError(.FALSE.) lets the program go on, so the test
! can count the errors.
!
! The checks of the errors need a debug build of easifemClasses.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeFEVariableOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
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
INTEGER(I4B) :: ipiv(10), tsize, nerr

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
funcValue = 0.0_DFP

CALL e%SetStopOnError(math%no)

! Test 1: a matrix function raises an error
BLOCK
  CALL func%Initiate(name="matrix", returnType=TypeFEVariableOpt%matrix, &
                     argType=TypeFEVariableOpt%space, numArgs=4_I4B, &
                     numReturns=4_I4B, returnShape=[2_I4B, 2_I4B])
  ans = 0.0_DFP
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%GetInCellDOFValue( &
    cellElemsd=cellElemsd, func=func, times=0.0_DFP, ans=ans, &
    temp=temp, tsize=tsize, massMat=massMat, ipiv=ipiv, &
    funcValue=funcValue, offset=9_I4B)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "matrix function: one error")
END BLOCK

! Test 2: a function of three arguments raises an error
BLOCK
  CALL func%Initiate(name="threeArgs", &
                     returnType=TypeFEVariableOpt%scalar, &
                     argType=TypeFEVariableOpt%space, numArgs=3_I4B, &
                     numReturns=1_I4B)
  CALL func%SetScalarConstantVal(val=2.0_DFP)
  ans = 0.0_DFP
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%GetInCellDOFValue( &
    cellElemsd=cellElemsd, func=func, times=0.0_DFP, ans=ans, &
    temp=temp, tsize=tsize, massMat=massMat, ipiv=ipiv, &
    funcValue=funcValue, offset=9_I4B)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "three arguments: one error")
END BLOCK

! Test 3: a scalar function of four arguments raises no error
BLOCK
  CALL func%Initiate(name="fourArgs", &
                     returnType=TypeFEVariableOpt%scalar, &
                     argType=TypeFEVariableOpt%space, numArgs=4_I4B, &
                     numReturns=1_I4B)
  CALL func%SetScalarConstantVal(val=2.0_DFP)
  ans = 0.0_DFP
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%GetInCellDOFValue( &
    cellElemsd=cellElemsd, func=func, times=0.0_DFP, ans=ans, &
    temp=temp, tsize=tsize, massMat=massMat, ipiv=ipiv, &
    funcValue=funcValue, offset=9_I4B)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, &
          "four arguments: no error")
END BLOCK

CALL e%SetStopOnError(math%yes)

CALL func%DEALLOCATE()
CALL obj%DEALLOCATE()
CALL geometry%DEALLOCATE()
END PROGRAM main

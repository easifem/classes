!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetDOFValueFromConstant and GetTimeDOFValue (constant) of
!   OneDimLagrangeFE_
!
! A quadratic Lagrange element has three DOFs. Both routines write the
! unit value to each selected DOF. With onlyFaceBubble true only the one
! interior DOF is returned. Test 3 leaves out the optional
! onlyFaceBubble; the routine must then return all three DOFs.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimLagrangeFE_Class, ONLY: OneDimLagrangeFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(OneDimLagrangeFE_) :: obj
TYPE(ElemShapeData_) :: shapes
TYPE(QuadraturePoint_) :: quad
REAL(DFP) :: ans(3), massMat(3, 3), samples(10)
INTEGER(I4B) :: ipiv(3), tsize

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                  ipType=TypeInterpolationOpt%Equidistance, order=2_I4B, &
                  quadratureIsOrder=.TRUE., quadratureOrder=6_I4B)
CALL obj%GetQuadraturePoints(quad)
CALL obj%GetLocalElemShapeData(elemsd=shapes, quad=quad)

! Test 1: all DOFs
BLOCK
  ans = 0.0_DFP
  CALL obj%GetDOFValueFromConstant( &
    elemsd=shapes, times=[0.0_DFP, 1.0_DFP], ans=ans, tsize=tsize, &
    massMat=massMat, ipiv=ipiv, funcValue=samples, onlyFaceBubble=.FALSE.)
  CALL OK(tsize .EQ. 3_I4B, "GetDOFValueFromConstant: tsize = 3")
  CALL OK(ALL(ABS(ans(1:3) - 1.0_DFP) .LT. tol), &
          "GetDOFValueFromConstant: all DOFs are one")
END BLOCK

! Test 2: only the interior DOF
BLOCK
  ans = 0.0_DFP
  CALL obj%GetDOFValueFromConstant( &
    elemsd=shapes, times=[0.0_DFP, 1.0_DFP], ans=ans, tsize=tsize, &
    massMat=massMat, ipiv=ipiv, funcValue=samples, onlyFaceBubble=.TRUE.)
  CALL OK(tsize .EQ. 1_I4B, "GetDOFValueFromConstant: bubble tsize = 1")
  CALL OK(ABS(ans(1) - 1.0_DFP) .LT. tol, &
          "GetDOFValueFromConstant: bubble DOF is one")
END BLOCK

! Test 3: onlyFaceBubble is optional; leaving it out gives all DOFs
BLOCK
  ans = 0.0_DFP
  CALL obj%GetDOFValueFromConstant( &
    elemsd=shapes, times=[0.0_DFP, 1.0_DFP], ans=ans, tsize=tsize, &
    massMat=massMat, ipiv=ipiv, funcValue=samples)
  CALL OK(tsize .EQ. 3_I4B, &
          "GetDOFValueFromConstant: no onlyFaceBubble gives tsize = 3")
  ans = 0.0_DFP
  CALL obj%GetTimeDOFValue( &
    elemsd=shapes, times=[0.0_DFP, 1.0_DFP], ans=ans, tsize=tsize, &
    massMat=massMat, ipiv=ipiv, funcValue=samples)
  CALL OK(tsize .EQ. 3_I4B, &
          "GetTimeDOFValue: no onlyFaceBubble gives tsize = 3")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main

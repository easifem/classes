!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Saturation and relative permeability as FEVariable
!
! The test uses the Gardner model with pe = 1, pg = 2, smin = 0.1 and
! smax = 0.9. The suction is a scalar nodal FEVariable with the values
! 0.5, 1 and 5.
!
! The test creates sw and krw with three values first. GetValue_test_2
! checks sw and krw that are not initiated.
!
! The tests check that:
!
! - GetValue with real parameters and an FEVariable suction gives the
!   same values as the vector version, and sets the shape and length of
!   sw and krw,
! - GetValue with FEVariable parameters gives the same values.

PROGRAM main
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFEVariableScalar
USE BaseType, ONLY: TypeFEVariableSpace
USE ExceptionHandler_Class, ONLY: e
USE FEVariable_Method, ONLY: NodalVariable
USE GardnerModel_Class, ONLY: GardnerModel_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: params(4) = [1.0_DFP, 2.0_DFP, 0.1_DFP, 0.9_DFP]
REAL(DFP), PARAMETER :: suctionVal(3) = [0.5_DFP, 1.0_DFP, 5.0_DFP]
TYPE(GardnerModel_) :: obj
TYPE(FEVariable_) :: suction
REAL(DFP) :: swWant(3), krwWant(3)

CALL e%SetQuietMode(math%yes)

suction = NodalVariable(suctionVal, TypeFEVariableScalar, &
                        TypeFEVariableSpace)

! reference values from the vector version
CALL obj%GetValue(params=params, suction=suctionVal, isSuction=math%yes, &
                  sw=swWant, krw=krwWant)

! Test 1: real parameters, FEVariable suction
BLOCK
  TYPE(FEVariable_) :: sw, krw

  sw = NodalVariable(3_I4B, TypeFEVariableScalar, TypeFEVariableSpace)
  krw = NodalVariable(3_I4B, TypeFEVariableScalar, TypeFEVariableSpace)

  CALL obj%GetValue(params=params, suction=suction, isSuction=math%yes, &
                    sw=sw, krw=krw)

  CALL OK(sw%len .EQ. 3 .AND. krw%len .EQ. 3, "real params: len")
  CALL OK(sw%tshape .EQ. suction%tshape .AND. sw%s(1) .EQ. 3, &
          "real params: shape")
  CALL OK(ALL(ABS(sw%val(1:3) - swWant) .LT. tol), "real params: sw")
  CALL OK(ALL(ABS(krw%val(1:3) - krwWant) .LT. tol), "real params: krw")
END BLOCK

! Test 2: FEVariable parameters, FEVariable suction
BLOCK
  TYPE(FEVariable_) :: sw, krw, fparams

  fparams = NodalVariable(params, TypeFEVariableScalar, &
                          TypeFEVariableSpace)
  sw = NodalVariable(3_I4B, TypeFEVariableScalar, TypeFEVariableSpace)
  krw = NodalVariable(3_I4B, TypeFEVariableScalar, TypeFEVariableSpace)

  CALL obj%GetValue(params=fparams, suction=suction, isSuction=math%yes, &
                    sw=sw, krw=krw)

  CALL OK(ALL(ABS(sw%val(1:3) - swWant) .LT. tol), "FEVariable params: sw")
  CALL OK(ALL(ABS(krw%val(1:3) - krwWant) .LT. tol), &
          "FEVariable params: krw")
END BLOCK

END PROGRAM main

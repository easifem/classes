!> author: Shion Shimizu
! date: 2026-12-20
! summary: GetValue with FEVariable sets up sw and krw
!
! GetValue with an FEVariable suction gives sw and krw as FEVariables of
! the same kind and shape as the suction: isInit, s, tshape, defineOn,
! varType, rank and len are copied from the suction. The routine
! allocates val when needed. If val is already large enough, it keeps
! the allocation and the capacity, so a kernel can reuse sw and krw.
!
! The test uses the Gardner model with pe = 1, pg = 2, smin = 0.1 and
! smax = 0.9 and the suctions 0.5, 1 and 5. It checks:
!
! - sw and krw that are not initiated (val not allocated),
! - sw and krw with a val that is too small,
! - sw and krw with a large val, which is kept,
! - FEVariable parameters with sw and krw not initiated,
! - a quadrature suction, so defineOn is copied.

PROGRAM main
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFEVariableScalar
USE BaseType, ONLY: TypeFEVariableSpace
USE ExceptionHandler_Class, ONLY: e
USE FEVariable_Method, ONLY: NodalVariable
USE FEVariable_Method, ONLY: QuadratureVariable
USE GardnerModel_Class, ONLY: GardnerModel_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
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

! Test 1: sw and krw not initiated
BLOCK
  TYPE(FEVariable_) :: sw, krw

  CALL obj%GetValue(params=params, suction=suction, isSuction=math%yes, &
                    sw=sw, krw=krw)
  CALL CheckResult(sw, krw, suction, "not initiated")
END BLOCK

! Test 2: val too small
BLOCK
  TYPE(FEVariable_) :: sw, krw

  sw = NodalVariable(1_I4B, TypeFEVariableScalar, TypeFEVariableSpace)
  krw = NodalVariable(1_I4B, TypeFEVariableScalar, TypeFEVariableSpace)
  CALL obj%GetValue(params=params, suction=suction, isSuction=math%yes, &
                    sw=sw, krw=krw)
  CALL CheckResult(sw, krw, suction, "val too small")
END BLOCK

! Test 3: large val is kept
BLOCK
  TYPE(FEVariable_) :: sw, krw
  INTEGER(I4B) :: capSw, capKrw

  sw = NodalVariable(10_I4B, TypeFEVariableScalar, TypeFEVariableSpace)
  krw = NodalVariable(10_I4B, TypeFEVariableScalar, TypeFEVariableSpace)
  capSw = sw%capacity
  capKrw = krw%capacity
  CALL obj%GetValue(params=params, suction=suction, isSuction=math%yes, &
                    sw=sw, krw=krw)
  CALL CheckResult(sw, krw, suction, "large val")
  CALL OK(sw%capacity .EQ. capSw .AND. krw%capacity .EQ. capKrw, &
          "large val: capacity kept")
END BLOCK

! Test 4: FEVariable parameters, sw and krw not initiated
BLOCK
  TYPE(FEVariable_) :: sw, krw, fparams

  fparams = NodalVariable(params, TypeFEVariableScalar, &
                          TypeFEVariableSpace)
  CALL obj%GetValue(params=fparams, suction=suction, isSuction=math%yes, &
                    sw=sw, krw=krw)
  CALL CheckResult(sw, krw, suction, "FEVariable params")
END BLOCK

! Test 5: quadrature suction
BLOCK
  TYPE(FEVariable_) :: sw, krw, qsuction

  qsuction = QuadratureVariable(suctionVal, TypeFEVariableScalar, &
                                TypeFEVariableSpace)
  CALL obj%GetValue(params=params, suction=qsuction, isSuction=math%yes, &
                    sw=sw, krw=krw)
  CALL CheckResult(sw, krw, qsuction, "quadrature suction")
END BLOCK

CONTAINS

! Checks the values and the fields of sw and krw against suction
SUBROUTINE CheckResult(sw, krw, suction, label)
  TYPE(FEVariable_), INTENT(IN) :: sw, krw, suction
  CHARACTER(*), INTENT(IN) :: label

  CALL OK(SameKind(sw, suction) .AND. SameKind(krw, suction), &
          label//": fields copied from suction")
  CALL OK(sw%capacity .GE. sw%len .AND. SIZE(sw%val) .GE. sw%len .AND. &
          krw%capacity .GE. krw%len .AND. SIZE(krw%val) .GE. krw%len, &
          label//": val holds len values")
  CALL OK(ALL(ABS(sw%val(1:3) - swWant) .LT. tol), label//": sw")
  CALL OK(ALL(ABS(krw%val(1:3) - krwWant) .LT. tol), label//": krw")
END SUBROUTINE CheckResult

! True if a has the fields of b, apart from val and capacity
FUNCTION SameKind(a, b) RESULT(ans)
  TYPE(FEVariable_), INTENT(IN) :: a, b
  LOGICAL(LGT) :: ans

  ans = (a%isInit .EQV. b%isInit) .AND. a%tshape .EQ. b%tshape .AND. &
        ALL(a%s .EQ. b%s) .AND. a%defineOn .EQ. b%defineOn .AND. &
        a%varType .EQ. b%varType .AND. a%rank .EQ. b%rank .AND. &
        a%len .EQ. b%len .AND. ALLOCATED(a%val)
END FUNCTION SameKind

END PROGRAM main

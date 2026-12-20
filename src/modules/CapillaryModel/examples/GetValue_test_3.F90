!> author: Shion Shimizu
! date: 2026-12-20
! summary: GetValue with the parameters stored in the model
!
! Initiate and ImportFromToml store the parameters in the model.
! GetValue without params uses them, so it gives the same sw and krw as
! GetValue with the parameters from GetParameters. The test checks this
! for one suction, one fluid pressure, a vector of suctions and an
! FEVariable suction, for the Gardner and the van Genuchten-Mualem
! models:
!
! - Gardner: pe = 1, pg = 2, smin = 0.1, smax = 0.9
! - van Genuchten-Mualem: ng = 1.5, pg = 1, smin = 0.1, smax = 0.9,
!   k = 0.5
!
! GetValue with FEVariable parameters uses only the first params%len
! values, also when params%val is larger.
!
! In a debug build, params with fewer values than the model needs (4 for
! Gardner, 5 for van Genuchten-Mualem) raise one error. This covers
! GetValue without params on a model that has no parameters. A release
! build does not check it, so the test calls it only in a debug build.

PROGRAM main
USE AbstractCapillaryModel_Class, ONLY: AbstractCapillaryModel_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFEVariableScalar
USE BaseType, ONLY: TypeFEVariableSpace
USE ExceptionHandler_Class, ONLY: e
#ifdef DEBUG_VER
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
#endif
USE FEVariable_Method, ONLY: FEVariable_Copy => Copy
USE FEVariable_Method, ONLY: NodalVariable
USE GardnerModel_Class, ONLY: GardnerModel_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE VanGenuchtenMualemModel_Class, ONLY: VanGenuchtenMualemModel_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: gparams(4) = [1.0_DFP, 2.0_DFP, 0.1_DFP, 0.9_DFP]
REAL(DFP), PARAMETER :: vparams(5) = [1.5_DFP, 1.0_DFP, 0.1_DFP, &
                                      0.9_DFP, 0.5_DFP]
REAL(DFP), PARAMETER :: sv(5) = [-1.0_DFP, 0.0_DFP, 0.5_DFP, 1.5_DFP, &
                                 3.0_DFP]
TYPE(GardnerModel_) :: gobj
TYPE(VanGenuchtenMualemModel_) :: vobj

CALL e%SetQuietMode(math%yes)

CALL gobj%Initiate(modelName="Gardner", params=gparams, totalParameters=4)
CALL vobj%Initiate(modelName="VanGenuchtenMualem", params=vparams, &
                   totalParameters=5)

! Tests 1 to 5: Gardner model
CALL CheckModel(gobj, "Gardner")

! Tests 6 to 10: van Genuchten-Mualem model
CALL CheckModel(vobj, "VGM")

#ifdef DEBUG_VER
! Test 11: too few parameters raise one error in a debug build
CALL e%SetStopOnError(math%no)
CALL OK(CountErrors(gobj, 1) .EQ. 1, &
        "Gardner GetValue1, 3 params: one error")
CALL OK(CountErrors(gobj, 2) .EQ. 1, &
        "Gardner GetValue2, 3 params: one error")
CALL OK(CountErrors(vobj, 1) .EQ. 1, "VGM GetValue1, 4 params: one error")
CALL OK(CountErrors(vobj, 2) .EQ. 1, "VGM GetValue2, 4 params: one error")
CALL OK(ErrorsOfEmpty() .EQ. 1, "no stored params: one error")
CALL OK(ErrorsOfFEVariable() .EQ. 1, "FEVariable params, len 3: one error")
CALL e%SetStopOnError(math%yes)
#endif

CALL gobj%DEALLOCATE()
CALL vobj%DEALLOCATE()

CONTAINS

! Compares GetValue without params with GetValue with params
SUBROUTINE CheckModel(obj, label)
  CLASS(AbstractCapillaryModel_), INTENT(INOUT) :: obj
  !! model with stored parameters
  CHARACTER(*), INTENT(IN) :: label
  !! label of the checks
  REAL(DFP) :: p(20), sw, krw, sw0, krw0, err
  REAL(DFP) :: swv(5), krwv(5), swv0(5), krwv0(5)
  TYPE(FEVariable_) :: fs, fsw, fkrw, pf, tmp
  INTEGER(I4B) :: n, ii

  CALL obj%GetParameters(ans=p, tsize=n)

  ! reference values, with params
  CALL obj%GetValue(params=p(1:n), suction=sv, isSuction=math%yes, &
                    sw=swv0, krw=krwv0)

  ! one suction
  err = 0.0_DFP
  DO ii = 1, SIZE(sv)
    CALL obj%GetValue(suction=sv(ii), isSuction=math%yes, sw=sw, krw=krw)
    CALL obj%GetValue(params=p(1:n), suction=sv(ii), isSuction=math%yes, &
                      sw=sw0, krw=krw0)
    err = MAX(err, ABS(sw - sw0), ABS(krw - krw0), &
              ABS(sw - swv0(ii)), ABS(krw - krwv0(ii)))
  END DO
  CALL OK(err .LT. tol, label//": one suction")

  ! one fluid pressure
  err = 0.0_DFP
  DO ii = 1, SIZE(sv)
    CALL obj%GetValue(suction=-sv(ii), isSuction=math%no, sw=sw, krw=krw)
    err = MAX(err, ABS(sw - swv0(ii)), ABS(krw - krwv0(ii)))
  END DO
  CALL OK(err .LT. tol, label//": one fluid pressure")

  ! vector of suctions
  CALL obj%GetValue(suction=sv, isSuction=math%yes, sw=swv, krw=krwv)
  CALL OK(ALL(ABS(swv - swv0) .LT. tol) .AND. &
          ALL(ABS(krwv - krwv0) .LT. tol), label//": vector of suctions")

  ! FEVariable suction
  fs = NodalVariable(sv, TypeFEVariableScalar, TypeFEVariableSpace)
  CALL obj%GetValue(suction=fs, isSuction=math%yes, sw=fsw, krw=fkrw)
  CALL OK(fsw%len .EQ. SIZE(sv) .AND. fkrw%len .EQ. SIZE(sv), &
          label//": FEVariable suction, len")
  IF (fsw%len .NE. SIZE(sv) .OR. fkrw%len .NE. SIZE(sv)) RETURN
  CALL OK(ALL(ABS(fsw%val(1:fsw%len) - swv0) .LT. tol) .AND. &
          ALL(ABS(fkrw%val(1:fkrw%len) - krwv0) .LT. tol), &
          label//": FEVariable suction")

  ! FEVariable params with a val larger than len: Copy keeps the
  ! capacity, so val(n+1:) keeps the old values 7
  pf = NodalVariable([p(1:n), 7.0_DFP, 7.0_DFP, 7.0_DFP], &
                     TypeFEVariableScalar, TypeFEVariableSpace)
  tmp = NodalVariable(p(1:n), TypeFEVariableScalar, TypeFEVariableSpace)
  CALL FEVariable_Copy(pf, tmp)
  CALL obj%GetValue(params=pf, suction=fs, isSuction=math%yes, sw=fsw, &
                    krw=fkrw)
  CALL OK(pf%len .EQ. n .AND. pf%capacity .GT. n .AND. &
          ALL(ABS(fsw%val(1:fsw%len) - swv0) .LT. tol) .AND. &
          ALL(ABS(fkrw%val(1:fkrw%len) - krwv0) .LT. tol), &
          label//": FEVariable params, larger val")
END SUBROUTINE CheckModel

#ifdef DEBUG_VER
! Number of errors of GetValue1 (ver = 1) or GetValue2 (ver = 2) with
! one parameter less than the model needs
FUNCTION CountErrors(obj, ver) RESULT(ans)
  CLASS(AbstractCapillaryModel_), INTENT(INOUT) :: obj
  !! model
  INTEGER(I4B), INTENT(IN) :: ver
  !! 1 for one suction, 2 for a vector of suctions
  INTEGER(I4B) :: ans
  REAL(DFP) :: p(20), sw, krw, swv(5), krwv(5)
  INTEGER(I4B) :: n

  CALL obj%GetParameters(ans=p, tsize=n)
  ans = e%GetCounter(EXCEPTION_ERROR)
  IF (ver .EQ. 1) THEN
    CALL obj%GetValue(params=p(1:n - 1), suction=sv(3), &
                      isSuction=math%yes, sw=sw, krw=krw)
  ELSE
    CALL obj%GetValue(params=p(1:n - 1), suction=sv, isSuction=math%yes, &
                      sw=swv, krw=krwv)
  END IF
  ans = e%GetCounter(EXCEPTION_ERROR) - ans
END FUNCTION CountErrors

! Number of errors of GetValue without params on a Gardner model that
! has no parameters
FUNCTION ErrorsOfEmpty() RESULT(ans)
  INTEGER(I4B) :: ans
  TYPE(GardnerModel_) :: empty
  REAL(DFP) :: sw, krw

  ans = e%GetCounter(EXCEPTION_ERROR)
  CALL empty%GetValue(suction=sv(3), isSuction=math%yes, sw=sw, krw=krw)
  ans = e%GetCounter(EXCEPTION_ERROR) - ans
END FUNCTION ErrorsOfEmpty

! Number of errors of GetValue with Gardner FEVariable params of
! length 3; val is larger and holds an old fourth value
FUNCTION ErrorsOfFEVariable() RESULT(ans)
  INTEGER(I4B) :: ans
  TYPE(FEVariable_) :: pf, tmp, fs, fsw, fkrw

  fs = NodalVariable(sv, TypeFEVariableScalar, TypeFEVariableSpace)
  pf = NodalVariable(gparams, TypeFEVariableScalar, TypeFEVariableSpace)
  tmp = NodalVariable(gparams(1:3), TypeFEVariableScalar, &
                      TypeFEVariableSpace)
  CALL FEVariable_Copy(pf, tmp)
  CALL OK(pf%len .EQ. 3 .AND. pf%capacity .GE. 4, &
          "FEVariable params: len 3, larger val")
  ans = e%GetCounter(EXCEPTION_ERROR)
  CALL gobj%GetValue(params=pf, suction=fs, isSuction=math%yes, sw=fsw, &
                     krw=fkrw)
  ans = e%GetCounter(EXCEPTION_ERROR) - ans
END FUNCTION ErrorsOfFEVariable
#endif

END PROGRAM main

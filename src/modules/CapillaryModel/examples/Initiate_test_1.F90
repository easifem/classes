!> author: Shion Shimizu
! date: 2026-12-20
! summary: Initiate of the capillary models
!
! Initiate sets up a capillary model from its name and its parameters,
! without a toml table. It stores the name, the number of parameters and
! the first totalParameters values of params. The concrete model sets
! the names of its parameters, as ImportFromToml does:
!
! - Gardner: pe, pg, smin, smax
! - van Genuchten-Mualem: ng, pg, smin, smax, k
!
! In a debug build, a totalParameters larger than SIZE(params) or than
! the capacity of the model (20) raises one error and leaves the model
! empty. A release build does not check it.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GardnerModel_Class, ONLY: GardnerModel_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE VanGenuchtenMualemModel_Class, ONLY: VanGenuchtenMualemModel_
IMPLICIT NONE

#ifdef DEBUG_VER
INTEGER(I4B), PARAMETER :: expectedErrors = 1
#else
INTEGER(I4B), PARAMETER :: expectedErrors = 0
#endif

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: gparams(4) = [1.0_DFP, 2.0_DFP, 0.1_DFP, 0.9_DFP]
REAL(DFP), PARAMETER :: vparams(5) = [1.5_DFP, 1.0_DFP, 0.1_DFP, &
                                      0.9_DFP, 0.5_DFP]
TYPE(GardnerModel_) :: gobj
TYPE(VanGenuchtenMualemModel_) :: vobj
REAL(DFP) :: ans(20)
INTEGER(I4B) :: tsize, nerr

CALL e%SetQuietMode(math%yes)

! Test 1: Gardner model
CALL gobj%Initiate(modelName="Gardner", params=gparams, totalParameters=4)
CALL OK(TRIM(gobj%name) .EQ. "Gardner", "Gardner: name")
CALL OK(gobj%GetTotalParameters() .EQ. 4, "Gardner: totalParameters")
CALL gobj%GetParameters(ans=ans, tsize=tsize)
CALL OK(tsize .EQ. 4 .AND. ALL(ABS(ans(1:4) - gparams) .LT. tol), &
        "Gardner: params")
CALL OK(TRIM(gobj%paramNames(1)) .EQ. "pe" .AND. &
        TRIM(gobj%paramNames(2)) .EQ. "pg" .AND. &
        TRIM(gobj%paramNames(3)) .EQ. "smin" .AND. &
        TRIM(gobj%paramNames(4)) .EQ. "smax", "Gardner: paramNames")

! Test 2: van Genuchten-Mualem model, params longer than needed
CALL vobj%Initiate(modelName="VanGenuchtenMualem", &
                   params=[vparams, 9.0_DFP], totalParameters=5)
CALL OK(TRIM(vobj%name) .EQ. "VanGenuchtenMualem", "VGM: name")
CALL OK(vobj%GetTotalParameters() .EQ. 5, "VGM: totalParameters")
CALL vobj%GetParameters(ans=ans, tsize=tsize)
CALL OK(tsize .EQ. 5 .AND. ALL(ABS(ans(1:5) - vparams) .LT. tol), &
        "VGM: params, extra entry ignored")
CALL OK(TRIM(vobj%paramNames(1)) .EQ. "ng" .AND. &
        TRIM(vobj%paramNames(2)) .EQ. "pg" .AND. &
        TRIM(vobj%paramNames(3)) .EQ. "smin" .AND. &
        TRIM(vobj%paramNames(4)) .EQ. "smax" .AND. &
        TRIM(vobj%paramNames(5)) .EQ. "k", "VGM: paramNames")

! Test 3: the stored parameters give the same values as GetValue
BLOCK
  REAL(DFP) :: sw1, krw1, sw2, krw2
  CALL vobj%GetValue(params=vparams, suction=2.0_DFP, isSuction=math%yes, &
                     sw=sw1, krw=krw1)
  CALL vobj%GetValue(params=vobj%params(1:vobj%totalParameters), &
                     suction=2.0_DFP, isSuction=math%yes, sw=sw2, krw=krw2)
  CALL OK(ABS(sw1 - sw2) .LT. tol .AND. ABS(krw1 - krw2) .LT. tol, &
          "VGM: stored params give the same sw and krw")
END BLOCK

! Test 4: Initiate again replaces the values
CALL gobj%Initiate(modelName="soil2", params=[0.5_DFP, 3.0_DFP, &
                   0.2_DFP, 0.8_DFP], totalParameters=4)
CALL OK(TRIM(gobj%name) .EQ. "soil2", "again: name")
CALL OK(ABS(gobj%params(2) - 3.0_DFP) .LT. tol, "again: params")
CALL OK(TRIM(gobj%paramNames(4)) .EQ. "smax", "again: paramNames")

! Test 5: totalParameters larger than SIZE(params)
CALL e%SetStopOnError(math%no)
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL gobj%Initiate(modelName="Gardner", params=gparams(1:3), &
                   totalParameters=4)
nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
CALL OK(nerr .EQ. expectedErrors, "too few params: one error in debug")
#ifdef DEBUG_VER
CALL OK(gobj%GetTotalParameters() .EQ. 0, "too few params: model empty")
#endif

! Test 6: totalParameters larger than the capacity
BLOCK
  REAL(DFP) :: many(21)
  many = 1.0_DFP
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL gobj%Initiate(modelName="Gardner", params=many, totalParameters=21)
  nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
  CALL OK(nerr .EQ. expectedErrors, "too many params: one error in debug")
#ifdef DEBUG_VER
  CALL OK(gobj%GetTotalParameters() .EQ. 0, "too many params: model empty")
#endif
END BLOCK
CALL e%SetStopOnError(math%yes)

CALL gobj%DEALLOCATE()
CALL vobj%DEALLOCATE()

END PROGRAM main

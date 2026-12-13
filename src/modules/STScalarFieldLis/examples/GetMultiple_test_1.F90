!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get a range of a LIS space-time scalar field into an array
!
! u is a STScalarFieldLis_ with 12 values (6 space DOFs,
! timeCompo = 2), set to u(i) = i.
!
! - GetMultiple3: VALUE(istart_value:iend_value:stride_value) =
!   u(istart:iend:stride). Other entries of VALUE do not change.
! - GetMultiple4: VALUE(range_v) = [VALUE(range_v) +] scale * u(range).
!   Other entries of VALUE do not change.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LisOmpEngine_Class, ONLY: LisOmpEngine_
USE STScalarFieldLis_Class, ONLY: STScalarFieldLis_
USE Test_Method, ONLY: OK
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "STScalarFieldLis_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(LisOmpEngine_) :: lis
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(TimeFEDOF_), TARGET :: timefedof
TYPE(STScalarFieldLis_) :: u
REAL(DFP) :: found(12), want(12)
INTEGER(I4B) :: ii, tsize

CALL e%SetQuietMode(math%yes)
CALL lis%Initiate()
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(tomlName="u", filename=tomlFileName, &
                      fedof=fedof, geofedof=geofedof, &
                      timefedof=timefedof, dom=dom)
want = [(REAL(ii, DFP), ii=1, 12)]
CALL u%SetMultiple(istart=1, iend=12, stride=1, VALUE=want)

! Test 1: GetMultiple3, strided range of u into the start of VALUE
BLOCK
  found = -1.0_DFP
  CALL u%GetMultiple(istart=2, iend=12, stride=2, VALUE=found, &
                     istart_value=1, iend_value=6, stride_value=1, &
                     tsize=tsize)
  CALL OK(tsize .EQ. 6, "GetMultiple3: tsize = 6")
  CALL OK(ALL(ABS(found(1:6) - want(2:12:2)) .LT. tol), &
          "GetMultiple3: values")
  CALL OK(ALL(ABS(found(7:12) + 1.0_DFP) .LT. tol), &
          "GetMultiple3: other entries unchanged")
END BLOCK

! Test 2: GetMultiple3, strided range of VALUE
BLOCK
  found = 0.0_DFP
  CALL u%GetMultiple(istart=7, iend=9, stride=1, VALUE=found, &
                     istart_value=2, iend_value=6, stride_value=2, &
                     tsize=tsize)
  CALL OK(ALL(ABS(found(2:6:2) - want(7:9)) .LT. tol), &
          "GetMultiple3: stride_value = 2")
  CALL OK(ALL(ABS(found(1:5:2)) .LT. tol), &
          "GetMultiple3: skipped entries unchanged")
END BLOCK

! Test 3: GetMultiple4, set with scale
BLOCK
  found = 0.0_DFP
  CALL u%GetMultiple(istart=1, iend=6, stride=1, VALUE=found, &
                     istart_value=7, iend_value=12, stride_value=1, &
                     scale=2.0_DFP)
  CALL OK(ALL(ABS(found(7:12) - 2.0_DFP * want(1:6)) .LT. tol), &
          "GetMultiple4: set, scale = 2")
  CALL OK(ALL(ABS(found(1:6)) .LT. tol), &
          "GetMultiple4: set, other entries unchanged")
END BLOCK

! Test 4: GetMultiple4, add with scale
BLOCK
  found = 1.0_DFP
  CALL u%GetMultiple(istart=7, iend=12, stride=1, VALUE=found, &
                     istart_value=1, iend_value=6, stride_value=1, &
                     scale=-1.0_DFP, addContribution=math%yes)
  CALL OK(ALL(ABS(found(1:6) - (1.0_DFP - want(7:12))) .LT. tol), &
          "GetMultiple4: add, scale = -1")
  CALL OK(ALL(ABS(found(7:12) - 1.0_DFP) .LT. tol), &
          "GetMultiple4: add, other entries unchanged")
END BLOCK

CALL u%DEALLOCATE()
CALL timefedof%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL lis%DEALLOCATE()
END PROGRAM main

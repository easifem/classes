!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Strided ranges in SetMultiple and GetMultiple of a LIS field
!
! SetMultiple_test_1 uses ranges with stride 1. This test uses
! strides larger than 1 in obj and in VALUE, scale without
! addContribution in GetMultiple4, and addContribution in SetMultiple5
! from a LIS field. u and v are STVectorFieldLis_ with 24 values
! (6 nodes, spaceCompo = 2, timeCompo = 2).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LisOmpEngine_Class, ONLY: LisOmpEngine_
USE STVectorFieldLis_Class, ONLY: STVectorFieldLis_
USE Test_Method, ONLY: OK
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "STVectorFieldLis_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(LisOmpEngine_) :: lis
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(TimeFEDOF_), TARGET :: timefedof
TYPE(STVectorFieldLis_) :: u, v
REAL(DFP) :: found(24), want(24)
INTEGER(I4B) :: ii, tsize

CALL e%SetQuietMode(math%yes)
CALL lis%Initiate()
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(tomlName="u", filename=tomlFileName, &
                      fedof=fedof, geofedof=geofedof, &
                      timefedof=timefedof, dom=dom)
CALL v%Initiate(NAME="v", engine="LIS_OMP", spaceCompo=2, &
                fedof=fedof, geofedof=geofedof, timefedof=timefedof)
want = [(REAL(ii, DFP), ii=1, 24)]

! Test 1: GetMultiple2 with stride 2, found(1:12) = u(1:23:2)
CALL u%SetMultiple(istart=1, iend=24, stride=1, VALUE=want)
found = 0.0_DFP
CALL u%GetMultiple(istart=1, iend=23, stride=2, VALUE=found, tsize=tsize)
CALL OK(tsize .EQ. 12, "GetMultiple2 stride 2: tsize")
CALL OK(ALL(ABS(found(1:12) - want(1:23:2)) .LT. tol), &
        "GetMultiple2 stride 2: values")

! Test 2: SetMultiple2 with stride 3 and scale, u(2:23:3) = 2 * [1..8]
CALL u%SetMultiple(istart=2, iend=23, stride=3, VALUE=want(1:8), &
                   scale=2.0_DFP)
CALL u%GetMultiple(istart=1, iend=24, stride=1, VALUE=found, tsize=tsize)
CALL OK(ALL(ABS(found(2:23:3) - 2.0_DFP * want(1:8)) .LT. tol), &
        "SetMultiple2 stride 3: set entries")
CALL OK(ALL(ABS(found(1:22:3) - want(1:22:3)) .LT. tol) .AND. &
        ALL(ABS(found(3:24:3) - want(3:24:3)) .LT. tol), &
        "SetMultiple2 stride 3: other entries kept")

! Test 3: SetMultiple4 with stride 4 and add, u(1:21:4) += 100
CALL u%SetMultiple(istart=1, iend=24, stride=1, VALUE=want)
CALL u%SetMultiple(istart=1, iend=21, stride=4, VALUE=100.0_DFP, &
                   addContribution=math%yes)
CALL u%GetMultiple(istart=1, iend=24, stride=1, VALUE=found, tsize=tsize)
CALL OK(ALL(ABS(found(1:21:4) - (want(1:21:4) + 100.0_DFP)) .LT. tol) &
        .AND. ALL(ABS(found(2:24:4) - want(2:24:4)) .LT. tol), &
        "SetMultiple4 stride 4: add")

! Test 4: SetMultiple3 with stride_value 2, u(1:6) = want(1:11:2)
CALL u%SetMultiple(istart=1, iend=24, stride=1, VALUE=want)
CALL u%SetMultiple(istart=1, iend=6, stride=1, VALUE=want, &
                   istart_value=1, iend_value=11, stride_value=2)
CALL u%GetMultiple(istart=1, iend=24, stride=1, VALUE=found, tsize=tsize)
CALL OK(ALL(ABS(found(1:6) - want(1:11:2)) .LT. tol) .AND. &
        ALL(ABS(found(7:24) - want(7:24)) .LT. tol), &
        "SetMultiple3 stride_value 2")

! Test 5: GetMultiple4 with scale, no add, found(2:12:2) = 3 * u(13:18)
CALL u%SetMultiple(istart=1, iend=24, stride=1, VALUE=want)
found = 0.0_DFP
CALL u%GetMultiple(istart=13, iend=18, stride=1, VALUE=found, &
                   istart_value=2, iend_value=12, stride_value=2, &
                   scale=3.0_DFP)
CALL OK(ALL(ABS(found(2:12:2) - 3.0_DFP * want(13:18)) .LT. tol) .AND. &
        ALL(ABS(found(1:11:2)) .LT. tol), "GetMultiple4: scale, set")

! Test 6: SetMultiple5 from a LIS field with add and stride 2,
! v(2:24:2) = 1 - u(1:12), odd entries of v stay 1
CALL v%SetAll(VALUE=1.0_DFP)
CALL v%SetMultiple(istart=2, iend=24, stride=2, VALUE=u, istart_value=1, &
                   iend_value=12, stride_value=1, scale=-1.0_DFP, &
                   addContribution=math%yes)
CALL v%GetMultiple(istart=1, iend=24, stride=1, VALUE=found, tsize=tsize)
CALL OK(ALL(ABS(found(2:24:2) - (1.0_DFP - want(1:12))) .LT. tol) .AND. &
        ALL(ABS(found(1:23:2) - 1.0_DFP) .LT. tol), &
        "SetMultiple5 LIS <- LIS: add, stride 2")

CALL v%DEALLOCATE()
CALL u%DEALLOCATE()
CALL timefedof%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL lis%DEALLOCATE()
END PROGRAM main

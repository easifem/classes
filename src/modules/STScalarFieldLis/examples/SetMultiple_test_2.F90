!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set strided ranges of a LIS space-time scalar field
!
! u is a STScalarFieldLis_ with 12 values (6 space DOFs,
! timeCompo = 2). want(i) = i.
!
! - SetMultiple3: u(istart:iend:stride) = [u(...) +] scale *
!   VALUE(istart_value:iend_value:stride_value).
! - SetMultiple4: u(istart:iend:stride) = [u(...) +] scale * VALUE,
!   with one value VALUE.
!
! The tests use strides larger than 1 and check that the entries
! outside the range do not change.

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

! Test 1: SetMultiple3, set odd entries from even entries of want
BLOCK
  CALL u%SetAll(VALUE=0.0_DFP)
  CALL u%SetMultiple(istart=1, iend=11, stride=2, VALUE=want, &
                     istart_value=2, iend_value=12, stride_value=2)
  CALL u%GetMultiple(istart=1, iend=12, stride=1, VALUE=found, &
                     tsize=tsize)
  CALL OK(ALL(ABS(found(1:11:2) - want(2:12:2)) .LT. tol), &
          "SetMultiple3: set odd entries")
  CALL OK(ALL(ABS(found(2:12:2)) .LT. tol), &
          "SetMultiple3: even entries unchanged")
END BLOCK

! Test 2: SetMultiple3, add scale times want(1:6) to even entries
BLOCK
  CALL u%SetMultiple(istart=2, iend=12, stride=2, VALUE=want, &
                     istart_value=1, iend_value=6, stride_value=1, &
                     scale=10.0_DFP, addContribution=math%yes)
  CALL u%GetMultiple(istart=1, iend=12, stride=1, VALUE=found, &
                     tsize=tsize)
  CALL OK(ALL(ABS(found(2:12:2) - 10.0_DFP * want(1:6)) .LT. tol), &
          "SetMultiple3: add with scale")
  CALL OK(ALL(ABS(found(1:11:2) - want(2:12:2)) .LT. tol), &
          "SetMultiple3: odd entries unchanged")
END BLOCK

! Test 3: SetMultiple4, add scale * VALUE to every third entry
BLOCK
  CALL u%SetAll(VALUE=1.0_DFP)
  CALL u%SetMultiple(istart=1, iend=12, stride=3, VALUE=2.0_DFP, &
                     scale=3.0_DFP, addContribution=math%yes)
  CALL u%GetMultiple(istart=1, iend=12, stride=1, VALUE=found, &
                     tsize=tsize)
  CALL OK(ALL(ABS(found(1:12:3) - 7.0_DFP) .LT. tol), &
          "SetMultiple4: add with stride 3")
  CALL OK(ALL(ABS(found(2:12:3) - 1.0_DFP) .LT. tol) .AND. &
          ALL(ABS(found(3:12:3) - 1.0_DFP) .LT. tol), &
          "SetMultiple4: other entries unchanged")
END BLOCK

CALL u%DEALLOCATE()
CALL timefedof%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL lis%DEALLOCATE()
END PROGRAM main

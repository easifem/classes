!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set and get a range of a LIS vector field with a range of an array
!
! - SetMultiple(istart, iend, stride, VALUE, istart_value, iend_value,
!   stride_value) (obj_SetMultiple3) sets or adds
!   scale * VALUE(istart_value:iend_value:stride_value) in
!   obj(istart:iend:stride).
! - GetMultiple(..., istart_value, iend_value, stride_value, tsize)
!   (obj_GetMultiple3) writes obj(istart:iend:stride) in a range of
!   VALUE; other entries of VALUE keep their values.
! - GetMultiple(..., istart_value, iend_value, stride_value, scale,
!   addContribution) (obj_GetMultiple4) sets or adds scale times the
!   range of obj in a range of VALUE.
!
! u is a VectorFieldLis_ with 12 values (6 nodes, spaceCompo = 2).
! Entries 7 to 12 are the values of space component 2.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LisOmpEngine_Class, ONLY: LisOmpEngine_
USE Test_Method, ONLY: OK
USE VectorFieldLis_Class, ONLY: VectorFieldLis_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "VectorFieldLis_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(LisOmpEngine_) :: lis
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(VectorFieldLis_) :: u
REAL(DFP) :: src(12), found(12), want(12)
INTEGER(I4B) :: ii, tsize

CALL e%SetQuietMode(math%yes)
CALL lis%Initiate()
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
src = [(REAL(ii, DFP), ii=1, 12)]

! Test 1: SetMultiple3, u(7:12) = src(1:6)
BLOCK
  CALL u%SetAll(VALUE=0.0_DFP)
  CALL u%SetMultiple(istart=7, iend=12, stride=1, VALUE=src, &
                     istart_value=1, iend_value=6, stride_value=1)
  CALL u%GetMultiple(istart=1, iend=12, stride=1, VALUE=found, &
                     tsize=tsize)
  want = 0.0_DFP
  want(7:12) = src(1:6)
  CALL OK(ALL(ABS(found - want) .LT. tol), "SetMultiple3: set a range")
END BLOCK

! Test 2: SetMultiple3 with strides, u(1:5:2) += 10 * src(2:6:2)
BLOCK
  CALL u%SetMultiple(istart=1, iend=5, stride=2, VALUE=src, &
                     istart_value=2, iend_value=6, stride_value=2, &
                     scale=10.0_DFP, addContribution=math%yes)
  CALL u%GetMultiple(istart=1, iend=12, stride=1, VALUE=found, &
                     tsize=tsize)
  want(1) = 20.0_DFP
  want(3) = 40.0_DFP
  want(5) = 60.0_DFP
  CALL OK(ALL(ABS(found - want) .LT. tol), &
          "SetMultiple3: add with strides and scale")
END BLOCK

! u(1:12) = src from here on
CALL u%SetMultiple(istart=1, iend=12, stride=1, VALUE=src)

! Test 3: GetMultiple3, found(1:6) = u(7:12), found(7:12) unchanged
BLOCK
  found = -1.0_DFP
  CALL u%GetMultiple(istart=7, iend=12, stride=1, VALUE=found, &
                     istart_value=1, iend_value=6, stride_value=1, &
                     tsize=tsize)
  CALL OK(tsize .EQ. 6, "GetMultiple3: tsize")
  CALL OK(ALL(ABS(found(1:6) - src(7:12)) .LT. tol), &
          "GetMultiple3: values in the range")
  CALL OK(ALL(ABS(found(7:12) + 1.0_DFP) .LT. tol), &
          "GetMultiple3: other entries unchanged")
END BLOCK

! Test 4: GetMultiple4, set with scale, found(1:6) = 2 * u(7:12)
BLOCK
  found = -1.0_DFP
  CALL u%GetMultiple(istart=7, iend=12, stride=1, VALUE=found, &
                     istart_value=1, iend_value=6, stride_value=1, &
                     scale=2.0_DFP)
  CALL OK(ALL(ABS(found(1:6) - 2.0_DFP * src(7:12)) .LT. tol), &
          "GetMultiple4: set with scale")
  CALL OK(ALL(ABS(found(7:12) + 1.0_DFP) .LT. tol), &
          "GetMultiple4: set, other entries unchanged")
END BLOCK

! Test 5: GetMultiple4, add, found(7:12) += 2 * u(1:6)
BLOCK
  found = 1.0_DFP
  CALL u%GetMultiple(istart=1, iend=6, stride=1, VALUE=found, &
                     istart_value=7, iend_value=12, stride_value=1, &
                     scale=2.0_DFP, addContribution=math%yes)
  CALL OK(ALL(ABS(found(7:12) - (1.0_DFP + 2.0_DFP * src(1:6))) &
              .LT. tol), "GetMultiple4: add with scale")
  CALL OK(ALL(ABS(found(1:6) - 1.0_DFP) .LT. tol), &
          "GetMultiple4: add, other entries unchanged")
END BLOCK

! Test 6: the Get methods do not change u
BLOCK
  CALL u%GetMultiple(istart=1, iend=12, stride=1, VALUE=found, &
                     tsize=tsize)
  CALL OK(ALL(ABS(found - src) .LT. tol), "GetMultiple: u unchanged")
END BLOCK

CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL lis%DEALLOCATE()
END PROGRAM main

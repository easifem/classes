!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: GetMultiple and GetSingle of a LIS scalar field
!
! x = [1, 2, 3, 4, 5, 6] is a ScalarFieldLis_ with six DOFs.
!
!- GetMultiple(indx, VALUE, tsize): VALUE(i) = x(indx(i)).
!- GetMultiple(istart, iend, stride, VALUE, tsize):
!  VALUE(1:tsize) = x(istart:iend:stride).
!- GetMultiple(istart, iend, stride, VALUE, istart_value, iend_value,
!  stride_value, scale): VALUE(istart_value::stride_value) =
!  scale * x(istart:iend:stride); the other entries of VALUE keep
!  their values.
!- GetSingle(indx, VALUE): VALUE = x(indx).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LisOmpEngine_Class, ONLY: LisOmpEngine_
USE ScalarFieldLis_Class, ONLY: ScalarFieldLis_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "ScalarFieldLis_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(LisOmpEngine_) :: lis
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarFieldLis_) :: x
REAL(DFP) :: src(6), found(6)
INTEGER(I4B) :: tsize

CALL e%SetQuietMode(math%yes)
CALL lis%Initiate()
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL x%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")

src = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP]
CALL x%SetMultiple(istart=1, iend=6, stride=1, VALUE=src)

! Test 1: entries from indices, in any order
BLOCK
  found = 0.0_DFP
  CALL x%GetMultiple(indx=[6, 1, 3], VALUE=found, tsize=tsize)
  CALL OK(tsize .EQ. 3, "GetMultiple indx: tsize")
  CALL OK(ALL(ABS(found(1:3) - [6.0_DFP, 1.0_DFP, 3.0_DFP]) .LT. tol), &
          "GetMultiple indx: values")
END BLOCK

! Test 2: entries in a range with stride 2
BLOCK
  found = 0.0_DFP
  CALL x%GetMultiple(istart=2, iend=6, stride=2, VALUE=found, &
                     tsize=tsize)
  CALL OK(tsize .EQ. 3, "GetMultiple range: tsize")
  CALL OK(ALL(ABS(found(1:3) - [2.0_DFP, 4.0_DFP, 6.0_DFP]) .LT. tol), &
          "GetMultiple range: values")
END BLOCK

! Test 3: scale without addContribution, found(1:5:2) = -3 * x(4:6)
BLOCK
  found = 9.0_DFP
  CALL x%GetMultiple(istart=4, iend=6, stride=1, VALUE=found, &
                     istart_value=1, iend_value=5, stride_value=2, &
                     scale=-3.0_DFP)
  CALL OK(ALL(ABS(found - [-12.0_DFP, 9.0_DFP, -15.0_DFP, 9.0_DFP, &
                           -18.0_DFP, 9.0_DFP]) .LT. tol), &
          "GetMultiple: scale, set")
END BLOCK

! Test 4: no scale and no addContribution, found(4:6) = x(1:3)
BLOCK
  found = 0.0_DFP
  CALL x%GetMultiple(istart=1, iend=3, stride=1, VALUE=found, &
                     istart_value=4, iend_value=6, stride_value=1, &
                     addContribution=math%no)
  CALL OK(ALL(ABS(found - [0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, &
                           2.0_DFP, 3.0_DFP]) .LT. tol), &
          "GetMultiple: plain copy")
END BLOCK

! Test 5: one entry
BLOCK
  REAL(DFP) :: val

  CALL x%GetSingle(indx=5, VALUE=val)
  CALL OK(ABS(val - 5.0_DFP) .LT. tol, "GetSingle")
END BLOCK

! Test 6: the field is not changed by the Get methods
BLOCK
  CALL x%GetMultiple(istart=1, iend=6, stride=1, VALUE=found, &
                     tsize=tsize)
  CALL OK(ALL(ABS(found - src) .LT. tol), "x unchanged")
END BLOCK

CALL x%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL lis%DEALLOCATE()
END PROGRAM main

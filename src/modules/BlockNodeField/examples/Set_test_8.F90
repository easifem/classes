!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Set a physical variable with more than 128 DOFs per node
!
! U has three space and 50 time components, so it has 150 DOFs at each of
! the six nodes. The storage is DOF_FMT: entry (k - 1) * 6 + i is DOF k of
! node i.
!
! Set(globalNode(:), islocal, VALUE, ivar) sets all DOFs of the nodes to
! scale * VALUE.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BlockNodeField_Class, ONLY: BlockNodeField_
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDOF_Class, ONLY: FEDOFPointer_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DOF_FMT
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "BlockNodeField_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B), PARAMETER :: tdof = 150
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(FEDOFPointer_) :: fedofs(1), geofedofs(1)
TYPE(BlockNodeField_) :: u
REAL(DFP) :: raw(6 * tdof), want(6, tdof)
INTEGER(I4B) :: tsize

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL fedof%ImportFromToml(tomlName="space", filename=tomlFileName, &
                          dom=dom)
CALL geofedof%ImportFromToml(tomlName="geofedof", &
                             filename=tomlFileName, dom=dom)
fedofs(1)%ptr => fedof
geofedofs(1)%ptr => geofedof

CALL u%Initiate( &
  name="u", engine="NATIVE_SERIAL", storageFMT=DOF_FMT, spaceCompo=[3], &
  timeCompo=[50], tPhysicalVarNames=1, physicalVarNames=["U"], &
  tNodes=[6], tSize=6 * tdof, fedof=fedofs, geofedof=geofedofs)
u = 0.0_DFP
want = 0.0_DFP

! Test 1: set all DOFs of two nodes
CALL u%Set(globalNode=[2, 5], islocal=math%yes, VALUE=7.0_DFP, ivar=1)
want([2, 5], :) = 7.0_DFP
CALL u%Get(VALUE=raw, tsize=tsize)
CALL OK(tsize .EQ. 6 * tdof, "tsize")
CALL OK(ALL(ABS(raw - RESHAPE(want, [6 * tdof])) .LT. tol), "set")

! Test 2: scale is used when the values are set
CALL u%Set(globalNode=[6], islocal=math%yes, VALUE=2.0_DFP, ivar=1, &
           scale=3.0_DFP)
want(6, :) = 6.0_DFP
CALL u%Get(VALUE=raw, tsize=tsize)
CALL OK(ALL(ABS(raw - RESHAPE(want, [6 * tdof])) .LT. tol), "set, scale")

CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()

END PROGRAM main

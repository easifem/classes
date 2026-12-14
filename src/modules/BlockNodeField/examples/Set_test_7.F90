!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Set values by ivar and idof in a space-time block node field
!
! The block field w has two physical variables on six nodes, stored in
! DOF format:
!
!- U: two space and two time components, tdof = 4, entries 1-24.
!  Local DOF k = s + (t - 1) * 2 holds entries (k - 1) * 6 + node.
!- T: one space and three time components, tdof = 3, entries 25-42.
!  Local DOF k holds entries 24 + (k - 1) * 6 + node.
!
! The test calls these Set methods on w:
!
!- Set(globalNode, islocal, VALUE, ivar, idof) sets one entry.
!- Set(globalNode(:), islocal, VALUE, ivar) sets all DOFs of ivar at
!  the nodes to one value.
!- Set(globalNode(:), VALUE(:), islocal, ivar) sets all DOFs of ivar at
!  the nodes from a vector in DOF order.
!- Set(globalNode(:), islocal, VALUE, ivar, idof) sets one DOF of ivar
!  at the nodes to one value.
!
! With addContribution, each method adds scale * VALUE.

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
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(FEDOFPointer_) :: fedofs(1), geofedofs(1)
TYPE(BlockNodeField_) :: w
REAL(DFP) :: raw(42), want(42)
INTEGER(I4B) :: tsize

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL fedof%ImportFromToml(tomlName="space", filename=tomlFileName, &
                          dom=dom)
CALL geofedof%ImportFromToml(tomlName="geofedof", &
                             filename=tomlFileName, dom=dom)
fedofs(1)%ptr => fedof
geofedofs(1)%ptr => geofedof

CALL w%Initiate( &
  name="w", engine="NATIVE_SERIAL", storageFMT=DOF_FMT, &
  spaceCompo=[2, 1], isSpaceCompo=math%yes, isSpaceCompoScalar=math%no, &
  timeCompo=[2, 3], isTimeCompo=math%yes, isTimeCompoScalar=math%no, &
  tPhysicalVarNames=2, physicalVarNames=["U", "T"], &
  isPhysicalVarNames=math%yes, isPhysicalVarNamesScalar=math%no, &
  tNodes=[6, 6], isTNodes=math%yes, isTNodesScalar=math%no, tSize=42, &
  fedof=fedofs, geofedof=geofedofs)

! Test 1: one entry by ivar and idof (obj_Set3)
BLOCK
  w = 0.0_DFP
  want = 0.0_DFP
  ! U, local DOF 4 (y, t2), node 6
  CALL w%Set(globalNode=6, islocal=math%yes, VALUE=9.0_DFP, ivar=1, &
             idof=4)
  want(24) = 9.0_DFP
  ! T, local DOF 3 (t3), node 1: add 0.5 * 2
  CALL w%Set(globalNode=1, islocal=math%yes, VALUE=2.0_DFP, ivar=2, &
             idof=3, scale=0.5_DFP, addContribution=math%yes)
  want(37) = 1.0_DFP
  CALL w%Get(VALUE=raw, tsize=tsize)
  CALL OK(ALL(ABS(raw - want) .LT. tol), "Set3: space-time")
END BLOCK

! Test 2: all DOFs of ivar at nodes to one value (obj_Set4)
BLOCK
  w = 0.0_DFP
  want = 0.0_DFP
  ! all four DOFs of U at nodes 2, 5
  CALL w%Set(globalNode=[2, 5], islocal=math%yes, VALUE=7.0_DFP, ivar=1)
  want([2, 5, 8, 11, 14, 17, 20, 23]) = 7.0_DFP
  CALL w%Get(VALUE=raw, tsize=tsize)
  CALL OK(ALL(ABS(raw - want) .LT. tol), "Set4: U, tdof = 4")

  ! all three DOFs of T at node 6: add 3 * 1
  CALL w%Set(globalNode=[6], islocal=math%yes, VALUE=1.0_DFP, ivar=2, &
             scale=3.0_DFP, addContribution=math%yes)
  want([30, 36, 42]) = 3.0_DFP
  CALL w%Get(VALUE=raw, tsize=tsize)
  CALL OK(ALL(ABS(raw - want) .LT. tol), "Set4: T, add")
END BLOCK

! Test 3: all DOFs of ivar at nodes from a vector (obj_Set5)
BLOCK
  INTEGER(I4B) :: ii
  w = 0.0_DFP
  want = 0.0_DFP
  ! U at nodes 1, 3, in DOF order: DOF 1 at nodes 1, 3, then DOF 2, ...
  CALL w%Set(globalNode=[1, 3], islocal=math%yes, ivar=1, &
             VALUE=[(REAL(ii, DFP), ii=1, 8)])
  want([1, 3, 7, 9, 13, 15, 19, 21]) = [(REAL(ii, DFP), ii=1, 8)]
  CALL w%Get(VALUE=raw, tsize=tsize)
  CALL OK(ALL(ABS(raw - want) .LT. tol), "Set5: U, DOF order")

  ! T at node 4, time components 1, 2, 3
  CALL w%Set(globalNode=[4], islocal=math%yes, ivar=2, &
             VALUE=[10.0_DFP, 20.0_DFP, 30.0_DFP])
  want([28, 34, 40]) = [10.0_DFP, 20.0_DFP, 30.0_DFP]
  CALL w%Get(VALUE=raw, tsize=tsize)
  CALL OK(ALL(ABS(raw - want) .LT. tol), "Set5: T")
END BLOCK

! Test 4: one DOF of ivar at nodes to one value (obj_Set6)
BLOCK
  w = 0.0_DFP
  want = 0.0_DFP
  ! U, local DOF 3 (x, t2), nodes 4, 5, 6
  CALL w%Set(globalNode=[4, 5, 6], islocal=math%yes, VALUE=6.0_DFP, &
             ivar=1, idof=3)
  want([16, 17, 18]) = 6.0_DFP
  CALL w%Get(VALUE=raw, tsize=tsize)
  CALL OK(ALL(ABS(raw - want) .LT. tol), "Set6: U, idof = 3")

  ! T, local DOF 2 (t2), nodes 1, 2: add 1 (default scale)
  CALL w%Set(globalNode=[1, 2], islocal=math%yes, VALUE=1.0_DFP, &
             ivar=2, idof=2, addContribution=math%yes)
  CALL w%Set(globalNode=[1, 2], islocal=math%yes, VALUE=1.0_DFP, &
             ivar=2, idof=2, addContribution=math%yes)
  want([31, 32]) = 2.0_DFP
  CALL w%Get(VALUE=raw, tsize=tsize)
  CALL OK(ALL(ABS(raw - want) .LT. tol), "Set6: T, add twice")
END BLOCK

CALL w%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main

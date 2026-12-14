!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Get values of a space-time block node field
!
! The block field w has two physical variables on six nodes, stored in
! DOF format:
!
!- U: two space and two time components, tdof = 4, entries 1-24.
!  Local DOF k = s + (t - 1) * 2 holds entries (k - 1) * 6 + node.
!- T: one space and three time components, tdof = 3, entries 25-42.
!  Local DOF k holds entries 24 + (k - 1) * 6 + node.
!
! Entry k of w has value k, so each Get returns the entry numbers.
!
!- Get(VALUE, tsize) returns all values.
!- Get(VALUE, globalNode, islocal, ivar, idof) returns one entry.
!- Get(VALUE(:), tsize, globalNode(:), islocal, ivar, idof) returns one
!  DOF of ivar at the nodes.
!- Get(VALUE(:), tsize, globalNode(:), islocal, ivar, spaceCompo,
!  timeCompo) returns one space-time component of ivar at the nodes.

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
REAL(DFP) :: src(42)
INTEGER(I4B) :: ii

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

src = [(REAL(ii, DFP), ii=1, 42)]
CALL w%Set(VALUE=src)

! Test 1: all values (obj_Get2)
BLOCK
  REAL(DFP) :: found(42)
  INTEGER(I4B) :: tsize
  CALL w%Get(VALUE=found, tsize=tsize)
  CALL OK(tsize .EQ. 42, "Get2: tsize")
  CALL OK(ALL(ABS(found - src) .LT. tol), "Get2: values")
END BLOCK

! Test 2: one entry by ivar and idof (obj_Get1)
BLOCK
  REAL(DFP) :: val
  ! U, local DOF 3 (x, t2), node 2
  CALL w%Get(VALUE=val, globalNode=2, islocal=math%yes, ivar=1, idof=3)
  CALL OK(ABS(val - 14.0_DFP) .LT. tol, "Get1: U, idof = 3")
  ! T, local DOF 3 (t3), node 5
  CALL w%Get(VALUE=val, globalNode=5, islocal=math%yes, ivar=2, idof=3)
  CALL OK(ABS(val - 41.0_DFP) .LT. tol, "Get1: T, idof = 3")
END BLOCK

! Test 3: one DOF of ivar at nodes (obj_Get3)
BLOCK
  REAL(DFP) :: vec(2)
  INTEGER(I4B) :: tsize
  ! U, local DOF 4 (y, t2), nodes 1, 6
  CALL w%Get(VALUE=vec, tsize=tsize, globalNode=[1, 6], &
             islocal=math%yes, ivar=1, idof=4)
  CALL OK(tsize .EQ. 2, "Get3: tsize")
  CALL OK(ALL(ABS(vec - [19.0_DFP, 24.0_DFP]) .LT. tol), &
          "Get3: U, idof = 4")
END BLOCK

! Test 4: one space-time component at nodes (obj_Get6)
BLOCK
  REAL(DFP) :: vec3(3), vec2(2)
  INTEGER(I4B) :: tsize
  ! T, time component 2, nodes 1, 3, 6
  CALL w%Get(VALUE=vec3, tsize=tsize, globalNode=[1, 3, 6], &
             islocal=math%yes, ivar=2, spaceCompo=1, timeCompo=2)
  CALL OK(tsize .EQ. 3, "Get6: tsize")
  CALL OK(ALL(ABS(vec3 - [31.0_DFP, 33.0_DFP, 36.0_DFP]) .LT. tol), &
          "Get6: T, timeCompo = 2")
  ! U, space component 1, time component 2 (local DOF 3), nodes 2, 4
  CALL w%Get(VALUE=vec2, tsize=tsize, globalNode=[2, 4], &
             islocal=math%yes, ivar=1, spaceCompo=1, timeCompo=2)
  CALL OK(ALL(ABS(vec2 - [14.0_DFP, 16.0_DFP]) .LT. tol), &
          "Get6: U, (x, t2)")
  ! U, space component 2, time component 2 (local DOF 4), nodes 2, 4
  CALL w%Get(VALUE=vec2, tsize=tsize, globalNode=[2, 4], &
             islocal=math%yes, ivar=1, spaceCompo=2, timeCompo=2)
  CALL OK(ALL(ABS(vec2 - [20.0_DFP, 22.0_DFP]) .LT. tol), &
          "Get6: U, (y, t2)")
END BLOCK

CALL w%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main

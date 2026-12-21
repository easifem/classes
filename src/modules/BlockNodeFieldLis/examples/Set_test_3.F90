!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set one DOF of a physical variable from a scalar field
!
! u is a LIS block field with V (two space components) and P (one
! component) on six nodes, 18 values. The storage is DOF_FMT, so the
! entries are V_x = u(1:6), V_y = u(7:12) and P = u(13:18).
!
! Set(ivar, idof, VALUE, ivar_value, idof_value) copies DOF idof_value
! of variable ivar_value of VALUE into local DOF idof of variable ivar
! of u, at all nodes. With addContribution it adds scale times them.
!
! VALUE is a native ScalarField_ (tests 1 and 2), a ScalarFieldLis_
! (tests 3 and 4) or a vector field (test 5). The LIS library is started
! by LisOmpEngine_%Initiate before any LIS field is made, and stopped at
! the end.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BlockNodeFieldLis_Class, ONLY: BlockNodeFieldLis_
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDOF_Class, ONLY: FEDOFPointer_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DOF_FMT
USE GlobalData, ONLY: I4B
USE LisOmpEngine_Class, ONLY: LisOmpEngine_
USE ScalarField_Class, ONLY: ScalarField_
USE ScalarFieldLis_Class, ONLY: ScalarFieldLis_
USE Test_Method, ONLY: OK
USE VectorField_Class, ONLY: VectorField_
USE VectorFieldLis_Class, ONLY: VectorFieldLis_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "BlockNodeFieldLis_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(LisOmpEngine_) :: lis
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(FEDOFPointer_) :: fedofs(1), geofedofs(1)
TYPE(BlockNodeFieldLis_) :: u
TYPE(ScalarField_) :: sn
TYPE(ScalarFieldLis_) :: sl
REAL(DFP) :: found(18), src(6)
INTEGER(I4B) :: ii, tsize

CALL e%SetQuietMode(math%yes)
CALL lis%Initiate()
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL fedof%ImportFromToml(tomlName="space", filename=tomlFileName, &
                          dom=dom)
CALL geofedof%ImportFromToml(tomlName="geofedof", &
                             filename=tomlFileName, dom=dom)
fedofs(1)%ptr => fedof
geofedofs(1)%ptr => geofedof

CALL u%Initiate( &
  name="u", engine="LIS_OMP", storageFMT=DOF_FMT, spaceCompo=[2, 1], &
  timeCompo=[1, 1], tPhysicalVarNames=2, physicalVarNames=["V", "P"], &
  tNodes=[6, 6], tSize=18, fedof=fedofs, geofedof=geofedofs)

CALL sn%Initiate(name="s", engine="NATIVE_SERIAL", fedof=fedof, &
                 geofedof=geofedof)
CALL sl%Initiate(name="s", engine="LIS_OMP", fedof=fedof, &
                 geofedof=geofedof)

src = [(REAL(ii, DFP), ii=1, 6)]
CALL sn%Set(VALUE=src)
CALL sl%Set(VALUE=10.0_DFP * src)

! Test 1: native scalar field into V_y (ivar 1, idof 2)
BLOCK
  u = 0.0_DFP
  CALL u%Set(ivar=1, idof=2, VALUE=sn, ivar_value=1, idof_value=1)
  CALL u%Get(VALUE=found, tsize=tsize)
  CALL OK(tsize .EQ. 18, "native: tsize")
  CALL OK(ALL(ABS(found(7:12) - src) .LT. tol), "native: V_y = s")
  CALL OK(ALL(ABS(found(1:6)) .LT. tol), "native: V_x unchanged")
  CALL OK(ALL(ABS(found(13:18)) .LT. tol), "native: P unchanged")
END BLOCK

! Test 2: native scalar field added to P (ivar 2, idof 1)
BLOCK
  u = 1.0_DFP
  CALL u%Set(ivar=2, idof=1, VALUE=sn, ivar_value=1, idof_value=1, &
             scale=2.0_DFP, addContribution=math%yes)
  CALL u%Get(VALUE=found, tsize=tsize)
  CALL OK(ALL(ABS(found(13:18) - (1.0_DFP + 2.0_DFP * src)) .LT. tol), &
          "native: P = P + 2 * s")
  CALL OK(ALL(ABS(found(1:12) - 1.0_DFP) .LT. tol), &
          "native add: V unchanged")
END BLOCK

! Test 3: LIS scalar field into V_y (ivar 1, idof 2)
BLOCK
  u = 0.0_DFP
  CALL u%Set(ivar=1, idof=2, VALUE=sl, ivar_value=1, idof_value=1)
  CALL u%Get(VALUE=found, tsize=tsize)
  CALL OK(ALL(ABS(found(7:12) - 10.0_DFP * src) .LT. tol), &
          "LIS: V_y = s")
  CALL OK(ALL(ABS(found(1:6)) .LT. tol), "LIS: V_x unchanged")
  CALL OK(ALL(ABS(found(13:18)) .LT. tol), "LIS: P unchanged")
END BLOCK

! Test 4: LIS scalar field added to V_x (ivar 1, idof 1)
BLOCK
  u = 1.0_DFP
  CALL u%Set(ivar=1, idof=1, VALUE=sl, ivar_value=1, idof_value=1, &
             scale=-1.0_DFP, addContribution=math%yes)
  CALL u%Get(VALUE=found, tsize=tsize)
  CALL OK(ALL(ABS(found(1:6) - (1.0_DFP - 10.0_DFP * src)) .LT. tol), &
          "LIS: V_x = V_x - s")
  CALL OK(ALL(ABS(found(7:18) - 1.0_DFP) .LT. tol), &
          "LIS add: V_y and P unchanged")
END BLOCK

! Test 5: the y component of a vector field into P, with a scale
BLOCK
  TYPE(VectorField_) :: vn
  TYPE(VectorFieldLis_) :: vl
  REAL(DFP) :: vec(2)

  CALL vn%Initiate(name="v", engine="NATIVE_SERIAL", fedof=fedof, &
                   geofedof=geofedof, spaceCompo=2)
  CALL vl%Initiate(name="v", engine="LIS_OMP", fedof=fedof, &
                   geofedof=geofedof, spaceCompo=2)
  DO ii = 1, 6
    vec = [src(ii), 100.0_DFP * src(ii)]
    CALL vn%Set(globalNode=ii, islocal=math%yes, VALUE=vec)
    CALL vl%Set(globalNode=ii, islocal=math%yes, VALUE=-vec)
  END DO

  u = 1.0_DFP
  CALL u%Set(ivar=2, idof=1, VALUE=vn, ivar_value=1, idof_value=2, &
             scale=2.0_DFP)
  CALL u%Get(VALUE=found, tsize=tsize)
  CALL OK(ALL(ABS(found(13:18) - 200.0_DFP * src) .LT. tol), &
          "native vector: P = 2 * v_y")
  CALL OK(ALL(ABS(found(1:12) - 1.0_DFP) .LT. tol), &
          "native vector: V unchanged")

  u = 1.0_DFP
  CALL u%Set(ivar=2, idof=1, VALUE=vl, ivar_value=1, idof_value=2, &
             scale=2.0_DFP)
  CALL u%Get(VALUE=found, tsize=tsize)
  CALL OK(ALL(ABS(found(13:18) + 200.0_DFP * src) .LT. tol), &
          "LIS vector: P = 2 * v_y")
  CALL OK(ALL(ABS(found(1:12) - 1.0_DFP) .LT. tol), &
          "LIS vector: V unchanged")

  CALL vl%DEALLOCATE()
  CALL vn%DEALLOCATE()
END BLOCK

CALL sl%DEALLOCATE()
CALL sn%DEALLOCATE()
CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL lis%DEALLOCATE()
END PROGRAM main

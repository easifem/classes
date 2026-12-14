!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display a LIS block node field
!
! Display gathers the LIS vector into the native vector of values and
! writes the field to a unit. The field u has V (two space components)
! and P (one component) on six nodes, 18 values.
!
! The output goes to a scratch file, which is read back. A field that
! is not initiated (no LIS vector) writes nothing. Display does not
! change the values.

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
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "BlockNodeFieldLis_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(LisOmpEngine_) :: lis
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(FEDOFPointer_) :: fedofs(1), geofedofs(1)
TYPE(BlockNodeFieldLis_) :: u, v
REAL(DFP) :: found(18), src(18)
INTEGER(I4B) :: ii, tsize, unitNo, ios, nlines
CHARACTER(256) :: line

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
  name="u", engine="LIS_OMP", storageFMT=DOF_FMT, &
  spaceCompo=[2, 1], isSpaceCompo=math%yes, isSpaceCompoScalar=math%no, &
  timeCompo=[1, 1], isTimeCompo=math%yes, isTimeCompoScalar=math%no, &
  tPhysicalVarNames=2, physicalVarNames=["V", "P"], &
  isPhysicalVarNames=math%yes, isPhysicalVarNamesScalar=math%no, &
  tNodes=[6, 6], isTNodes=math%yes, isTNodesScalar=math%no, tSize=18, &
  fedof=fedofs, geofedof=geofedofs)

src = [(REAL(ii, DFP), ii=1, 18)]
CALL u%Set(VALUE=src)

! Test 1: an initiated field writes its content
BLOCK
  OPEN (newunit=unitNo, status="SCRATCH", action="READWRITE")
  CALL u%Display(msg="u", unitNo=unitNo)
  REWIND (unitNo)
  nlines = CountLines(unitNo)
  CLOSE (unitNo)
  CALL OK(nlines .GT. 0, "Display: content written")
END BLOCK

! Test 2: Display does not change the values
BLOCK
  CALL u%Get(VALUE=found, tsize=tsize)
  CALL OK(ALL(ABS(found - src) .LT. tol), "Display: values unchanged")
END BLOCK

! Test 3: a field that is not initiated writes nothing
BLOCK
  OPEN (newunit=unitNo, status="SCRATCH", action="READWRITE")
  CALL v%Display(msg="v", unitNo=unitNo)
  REWIND (unitNo)
  nlines = CountLines(unitNo)
  CLOSE (unitNo)
  CALL OK(nlines .EQ. 0, "Display: not initiated, nothing written")
END BLOCK

CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL lis%DEALLOCATE()

CONTAINS

!> Count the lines of an open unit, from its current position
FUNCTION CountLines(iunit) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: iunit
  INTEGER(I4B) :: ans
  CHARACTER(256) :: iomsg

  ans = 0
  readloop: DO
    READ (iunit, "(A)", iostat=ios, iomsg=iomsg) line
    IF (ios .NE. 0) EXIT readloop
    ans = ans + 1
  END DO readloop
END FUNCTION CountLines

END PROGRAM main

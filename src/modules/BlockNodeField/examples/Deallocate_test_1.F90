!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Deallocate a vector of block node field pointers
!
! BlockNodeFieldDeallocate(fields) deallocates each field that an entry
! of fields points to, nullifies the pointer, and then deallocates
! fields. Entries that are not associated are skipped. A vector that is
! not allocated is left as it is.
!
! The pointers here point to TARGET variables. BlockNodeFieldDeallocate
! does not free the memory of a field made with ALLOCATE(fields(i)%ptr).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BlockNodeField_Class, ONLY: BlockNodeField_
USE BlockNodeField_Class, ONLY: BlockNodeFieldDeallocate
USE BlockNodeField_Class, ONLY: BlockNodeFieldPointer_
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDOF_Class, ONLY: FEDOFPointer_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DOF_FMT
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "BlockNodeField_test.toml"
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(FEDOFPointer_) :: fedofs(1), geofedofs(1)
TYPE(BlockNodeField_), TARGET :: u, v
TYPE(BlockNodeFieldPointer_), ALLOCATABLE :: fields(:)

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL fedof%ImportFromToml(tomlName="space", filename=tomlFileName, &
                          dom=dom)
CALL geofedof%ImportFromToml(tomlName="geofedof", &
                             filename=tomlFileName, dom=dom)
fedofs(1)%ptr => fedof
geofedofs(1)%ptr => geofedof

CALL u%Initiate( &
  name="u", engine="NATIVE_SERIAL", storageFMT=DOF_FMT, &
  spaceCompo=[2, 1], isSpaceCompo=math%yes, isSpaceCompoScalar=math%no, &
  timeCompo=[1, 1], isTimeCompo=math%yes, isTimeCompoScalar=math%no, &
  tPhysicalVarNames=2, physicalVarNames=["V", "P"], &
  isPhysicalVarNames=math%yes, isPhysicalVarNamesScalar=math%no, &
  tNodes=[6, 6], isTNodes=math%yes, isTNodesScalar=math%no, tSize=18, &
  fedof=fedofs, geofedof=geofedofs)

CALL v%Initiate(obj2=u)

! Test 1: a vector with two associated entries and one null entry
BLOCK
  ALLOCATE (fields(3))
  fields(1)%ptr => u
  fields(3)%ptr => v
  CALL OK(u%IsInitiated() .AND. v%IsInitiated(), &
          "before: u and v initiated")

  CALL BlockNodeFieldDeallocate(fields)
  CALL OK(.NOT. ALLOCATED(fields), "fields deallocated")
  CALL OK(.NOT. u%IsInitiated(), "u deallocated")
  CALL OK(.NOT. v%IsInitiated(), "v deallocated")
END BLOCK

! Test 2: a vector that is not allocated
BLOCK
  CALL BlockNodeFieldDeallocate(fields)
  CALL OK(.NOT. ALLOCATED(fields), "not allocated: no change")
END BLOCK

CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Allocate and deallocate a vector of scalar field pointers
!
! ScalarFieldSafeAllocate(obj, newsize) makes sure that the vector obj
! of ScalarFieldPointer_ has at least newsize entries.
! ScalarFieldDeallocate(obj) deallocates the fields that obj points to,
! nullifies the pointers and deallocates obj.
!
! The tests check that:
!
! - an unallocated vector gets size newsize,
! - a large enough vector is not changed, its pointers stay,
! - a too small vector grows to newsize, and its pointers stay,
! - ScalarFieldDeallocate deallocates the fields and the vector,
! - ScalarFieldDeallocate does nothing on an unallocated vector.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: LGT
USE ScalarField_Class, ONLY: ScalarField_
USE ScalarField_Class, ONLY: ScalarFieldDeallocate
USE ScalarField_Class, ONLY: ScalarFieldPointer_
USE ScalarField_Class, ONLY: ScalarFieldSafeAllocate
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "Set_test_1.toml"
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarField_), TARGET :: u, v
TYPE(ScalarFieldPointer_), ALLOCATABLE :: vec(:)
LOGICAL(LGT) :: isok

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL v%Initiate(NAME="v", engine="NATIVE_SERIAL", fedof=fedof, &
                geofedof=geofedof)

! Test 1: unallocated vector
BLOCK
  CALL ScalarFieldSafeAllocate(obj=vec, newsize=2)
  CALL OK(ALLOCATED(vec), "SafeAllocate: allocated")
  CALL OK(SIZE(vec) .EQ. 2, "SafeAllocate: size 2")
  isok = (.NOT. ASSOCIATED(vec(1)%ptr)) .AND. &
         (.NOT. ASSOCIATED(vec(2)%ptr))
  CALL OK(isok, "SafeAllocate: pointers not associated")
END BLOCK

! Test 2: large enough vector is not changed
BLOCK
  vec(1)%ptr => u
  CALL ScalarFieldSafeAllocate(obj=vec, newsize=1)
  CALL OK(SIZE(vec) .EQ. 2, "SafeAllocate: size kept")
  CALL OK(ASSOCIATED(vec(1)%ptr, u), "SafeAllocate: pointer kept")
  CALL OK(u%IsInitiated(), "SafeAllocate: u still initiated")
END BLOCK

! Test 3: too small vector grows and keeps its pointers
BLOCK
  CALL ScalarFieldSafeAllocate(obj=vec, newsize=3)
  CALL OK(SIZE(vec) .EQ. 3, "SafeAllocate: size 3")
  CALL OK(ASSOCIATED(vec(1)%ptr, u), "SafeAllocate grow: pointer kept")
  CALL OK(.NOT. ASSOCIATED(vec(3)%ptr), "SafeAllocate grow: new pointer")
  CALL OK(u%IsInitiated(), "SafeAllocate grow: u still initiated")
END BLOCK

! Test 4: ScalarFieldDeallocate
BLOCK
  vec(2)%ptr => v
  CALL ScalarFieldDeallocate(vec)
  CALL OK(.NOT. ALLOCATED(vec), "Deallocate: vector deallocated")
  CALL OK(.NOT. v%IsInitiated(), "Deallocate: v deallocated")
END BLOCK

! Test 5: ScalarFieldDeallocate on an unallocated vector
BLOCK
  CALL ScalarFieldDeallocate(vec)
  CALL OK(.NOT. ALLOCATED(vec), "Deallocate: unallocated vector")
END BLOCK

CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main

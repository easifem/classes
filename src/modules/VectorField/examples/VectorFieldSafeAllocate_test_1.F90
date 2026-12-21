!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Allocate and deallocate a vector of vector field pointers
!
! VectorFieldSafeAllocate(obj, newsize) allocates obj with newsize
! entries if it is not allocated. If obj is smaller than newsize, it
! grows and keeps its pointers. Otherwise obj is not changed.
!
! VectorFieldDeallocate(obj) calls DEALLOCATE of each associated
! pointer, nullifies it and deallocates obj. The fields pointed to are
! deallocated (no longer initiated), but their memory is not freed.
!
! u and v are vector fields with spaceCompo = 2 on square_3x2.h5.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE Test_Method, ONLY: OK
USE VectorField_Class, ONLY: VectorField_
USE VectorField_Class, ONLY: VectorFieldDeallocate
USE VectorField_Class, ONLY: VectorFieldPointer_
USE VectorField_Class, ONLY: VectorFieldSafeAllocate
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "VectorField_test.toml"
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(VectorField_), TARGET :: u, v
TYPE(VectorFieldPointer_), ALLOCATABLE :: fields(:)

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL v%Initiate(name="v", engine="NATIVE_SERIAL", spaceCompo=2, &
                fedof=fedof, geofedof=geofedof)

! Test 1: obj is not allocated, it is allocated with newsize
BLOCK
  CALL VectorFieldSafeAllocate(fields, 2)
  CALL OK(ALLOCATED(fields), "not allocated: allocated")
  CALL OK(SIZE(fields) .EQ. 2, "not allocated: size")
  CALL OK(.NOT. ASSOCIATED(fields(1)%ptr) .AND. &
          .NOT. ASSOCIATED(fields(2)%ptr), "not allocated: null pointers")
END BLOCK

! Test 2: newsize is not larger than the size, obj is not changed
BLOCK
  fields(1)%ptr => u
  CALL VectorFieldSafeAllocate(fields, 1)
  CALL OK(SIZE(fields) .EQ. 2, "smaller newsize: size unchanged")
  CALL OK(ASSOCIATED(fields(1)%ptr, u), "smaller newsize: pointer kept")
  CALL OK(u%IsInitiated(), "smaller newsize: u still initiated")
END BLOCK

! Test 3: newsize is larger, obj grows and keeps its pointers
BLOCK
  CALL VectorFieldSafeAllocate(fields, 3)
  CALL OK(SIZE(fields) .EQ. 3, "larger newsize: size")
  CALL OK(ASSOCIATED(fields(1)%ptr, u), "larger newsize: pointer kept")
  CALL OK(.NOT. ASSOCIATED(fields(3)%ptr), "larger newsize: null pointer")
  CALL OK(u%IsInitiated(), "larger newsize: u still initiated")
END BLOCK

! Test 4: VectorFieldDeallocate
BLOCK
  fields(2)%ptr => v
  CALL VectorFieldDeallocate(fields)
  CALL OK(.NOT. ALLOCATED(fields), "VectorFieldDeallocate: deallocated")
  CALL OK(.NOT. v%IsInitiated(), "VectorFieldDeallocate: v deallocated")
  CALL OK(v%spaceCompo .EQ. 0, "VectorFieldDeallocate: v%spaceCompo = 0")

  ! a second call does nothing
  CALL VectorFieldDeallocate(fields)
  CALL OK(.NOT. ALLOCATED(fields), "VectorFieldDeallocate: twice")
END BLOCK

CALL v%DEALLOCATE()
CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main

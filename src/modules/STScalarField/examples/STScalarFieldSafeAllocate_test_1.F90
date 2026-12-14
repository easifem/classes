!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Safely allocate a vector of STScalarFieldPointer_
!
! STScalarFieldSafeAllocate(vec, newsize):
!
!- allocates vec with newsize entries if it is not allocated,
!- does nothing if SIZE(vec) >= newsize,
!- otherwise deallocates vec (and each field it points to, see
!  STScalarFieldDeallocate) and allocates it with newsize entries.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE STScalarField_Class, ONLY: STScalarField_
USE STScalarField_Class, ONLY: STScalarFieldDeallocate
USE STScalarField_Class, ONLY: STScalarFieldPointer_
USE STScalarField_Class, ONLY: STScalarFieldSafeAllocate
USE Test_Method, ONLY: OK
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "STScalarField_test.toml"
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(TimeFEDOF_), TARGET :: timefedof
TYPE(STScalarField_), TARGET :: u
TYPE(STScalarFieldPointer_), ALLOCATABLE :: vec(:)

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(tomlName="u", filename=tomlFileName, &
                      fedof=fedof, geofedof=geofedof, &
                      timefedof=timefedof, dom=dom)

! Test 1: vec is not allocated
BLOCK
  CALL STScalarFieldSafeAllocate(vec, 2)
  CALL OK(ALLOCATED(vec), "not allocated: allocated")
  CALL OK(SIZE(vec) .EQ. 2, "not allocated: size 2")
  CALL OK(.NOT. ASSOCIATED(vec(1)%ptr), "not allocated: ptr null")
END BLOCK

! Test 2: a smaller size keeps vec and its pointers
BLOCK
  vec(1)%ptr => u
  CALL STScalarFieldSafeAllocate(vec, 1)
  CALL OK(SIZE(vec) .EQ. 2, "smaller size: size unchanged")
  CALL OK(ASSOCIATED(vec(1)%ptr, u), "smaller size: ptr kept")
  CALL OK(u%IsInitiated(), "smaller size: field kept")
END BLOCK

! Test 3: a larger size makes a new vector, the old fields are
! deallocated
BLOCK
  CALL STScalarFieldSafeAllocate(vec, 4)
  CALL OK(SIZE(vec) .EQ. 4, "larger size: size 4")
  CALL OK(.NOT. ASSOCIATED(vec(1)%ptr), "larger size: ptr null")
  CALL OK(.NOT. u%IsInitiated(), "larger size: old field deallocated")
END BLOCK

CALL STScalarFieldDeallocate(vec)
CALL u%DEALLOCATE()
CALL timefedof%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main

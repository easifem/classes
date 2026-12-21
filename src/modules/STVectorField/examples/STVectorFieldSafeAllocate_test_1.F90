!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Allocate and deallocate a vector of STVectorFieldPointer_
!
!- STVectorFieldSafeAllocate(obj, newsize) allocates obj with newsize
!  if it is not allocated, makes it larger if it is smaller than newsize
!  (its pointers are kept), and does nothing otherwise,
!- STVectorFieldDeallocate(obj) deallocates the fields that the
!  pointers point to, nullifies the pointers and deallocates obj.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE STVectorField_Class, ONLY: STVectorField_
USE STVectorField_Class, ONLY: STVectorFieldDeallocate
USE STVectorField_Class, ONLY: STVectorFieldPointer_
USE STVectorField_Class, ONLY: STVectorFieldSafeAllocate
USE Test_Method, ONLY: OK
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "STVectorField_test.toml"
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(TimeFEDOF_), TARGET :: timefedof
TYPE(STVectorField_), TARGET :: u
TYPE(STVectorFieldPointer_), ALLOCATABLE :: vec(:)

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(tomlName="u", filename=tomlFileName, &
                      fedof=fedof, geofedof=geofedof, &
                      timefedof=timefedof, dom=dom)

! Test 1: allocate when not allocated
BLOCK
  CALL STVectorFieldSafeAllocate(vec, 2)
  CALL OK(ALLOCATED(vec), "SafeAllocate: allocated")
  CALL OK(SIZE(vec) .EQ. 2, "SafeAllocate: size 2")
END BLOCK

! Test 2: a smaller newsize keeps the vector and its pointers
BLOCK
  vec(1)%ptr => u
  CALL STVectorFieldSafeAllocate(vec, 1)
  CALL OK(SIZE(vec) .EQ. 2, "SafeAllocate smaller: size kept")
  CALL OK(ASSOCIATED(vec(1)%ptr, u), "SafeAllocate smaller: ptr kept")
END BLOCK

! Test 3: a larger newsize keeps the pointers
BLOCK
  CALL STVectorFieldSafeAllocate(vec, 4)
  CALL OK(SIZE(vec) .EQ. 4, "SafeAllocate larger: size 4")
  CALL OK(ASSOCIATED(vec(1)%ptr, u), "SafeAllocate larger: ptr kept")
  CALL OK(.NOT. ASSOCIATED(vec(4)%ptr), &
          "SafeAllocate larger: new ptr not associated")
  CALL OK(u%IsInitiated(), "SafeAllocate larger: field kept")
  vec(1)%ptr => NULL()
END BLOCK

! Test 4: Deallocate frees the fields and the vector
BLOCK
  vec(2)%ptr => u
  CALL STVectorFieldDeallocate(vec)
  CALL OK(.NOT. ALLOCATED(vec), "Deallocate: not allocated")
  CALL OK(.NOT. u%IsInitiated(), "Deallocate: field deallocated")
  CALL OK(u%spaceCompo .EQ. 0, "Deallocate: spaceCompo = 0")
END BLOCK

CALL u%DEALLOCATE()
CALL timefedof%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main

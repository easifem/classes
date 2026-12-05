!> author: Vikas Sharma, Ph. D.
! date: 2026-12-04
! summary: Allocate a vector of matrix field pointers
!
! MatrixFieldAllocate(obj, newsize) makes sure that obj has at least
! newsize entries.
!
!- If obj is not allocated, it is allocated with newsize entries.
!- If obj is large enough, it is left unchanged.
!- If obj is too small, the matrix fields of its pointers are
!  deallocated, and obj is allocated again with newsize entries.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE MatrixField_Class, ONLY: MatrixField_
USE MatrixField_Class, ONLY: MatrixFieldAllocate
USE MatrixField_Class, ONLY: MatrixFieldPointer_
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "MatrixField_test.toml"
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarField_) :: u
TYPE(MatrixField_), TARGET :: obj
TYPE(MatrixFieldPointer_), ALLOCATABLE :: mats(:)

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL obj%Initiate(obj2=u)

! Test 1: allocate a vector that is not allocated
CALL MatrixFieldAllocate(mats, newsize=2)
CALL OK(ALLOCATED(mats), "not allocated: ALLOCATED")
CALL OK(SIZE(mats) .EQ. 2, "not allocated: SIZE = 2")
CALL OK(.NOT. ASSOCIATED(mats(1)%ptr), "not allocated: ptr is null")

! Test 2: a large enough vector is left unchanged
mats(1)%ptr => obj
CALL MatrixFieldAllocate(mats, newsize=1)
CALL OK(SIZE(mats) .EQ. 2, "large enough: SIZE = 2")
CALL OK(ASSOCIATED(mats(1)%ptr, obj), "large enough: ptr is kept")
CALL OK(obj%IsInitiated(), "large enough: obj is kept")

! Test 3: a small vector is deallocated and allocated again
CALL MatrixFieldAllocate(mats, newsize=3)
CALL OK(SIZE(mats) .EQ. 3, "too small: SIZE = 3")
CALL OK(.NOT. ASSOCIATED(mats(1)%ptr), "too small: ptr is null")
CALL OK(.NOT. obj%IsInitiated(), "too small: obj is deallocated")

DEALLOCATE (mats)
CALL obj%DEALLOCATE()
CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main

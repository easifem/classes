!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate a LIS block matrix field twice and when empty
!
! DEALLOCATE must be safe on a field that was never initiated (as the
! finalizer calls it) and on a field that is already deallocated.
! After each call the field is not initiated and the LIS arrays are
! not allocated.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BlockMatrixFieldLis_Class, ONLY: BlockMatrixFieldLis_
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE lis, ONLY: lis_matrix_is_null
USE lis, ONLY: LIS_TRUE
USE LisOmpEngine_Class, ONLY: LisOmpEngine_
USE ScalarFieldLis_Class, ONLY: ScalarFieldLis_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "BlockMatrixFieldLis_test.toml"
TYPE(LisOmpEngine_) :: lisEngine
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarFieldLis_) :: u
TYPE(BlockMatrixFieldLis_) :: obj

CALL e%SetQuietMode(math%yes)
CALL lisEngine%Initiate()
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")

! Test 1: DEALLOCATE of a field that was never initiated
BLOCK
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%IsInitiated(), "empty: IsInitiated is false")
  CALL OK(.NOT. ALLOCATED(obj%lis_ia), "empty: lis_ia")
END BLOCK

! Test 2: DEALLOCATE after Initiate, then again
BLOCK
  CALL obj%Initiate(obj2=u)
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%IsInitiated(), "first: IsInitiated is false")
  CALL OK(lis_matrix_is_null(obj%lis_ptr) .EQ. LIS_TRUE, &
          "first: lis_ptr is null")
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%IsInitiated(), "second: IsInitiated is false")
END BLOCK

CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL lisEngine%DEALLOCATE()
END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Finalizer of MeshFacetData, for a scalar and for arrays
!
! DEALLOCATE of a MeshFacetData_ calls the finalizer, which calls
! Deallocate. It must do so for each element of an array.
!
! A debug build raises information messages in Deallocate and in the
! finalizer, and the test counts them. A release build raises no
! messages, and all counts are zero.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE GlobalData, ONLY: I4B
USE MeshFacetData_Class, ONLY: MeshFacetData_
USE MeshFacetData_Class, ONLY: MeshFacetDataDeallocate
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(MeshFacetData_), ALLOCATABLE :: one, two(:), matrix(:, :), vec(:)
INTEGER(I4B) :: ii, start, tdirect, tone, tans
LOGICAL :: isdebug

isdebug = .FALSE.
#ifdef DEBUG_VER
isdebug = .TRUE.
#endif

CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

ALLOCATE (one, two(2), matrix(2, 2), vec(3))
CALL one%Initiate(n=2)
DO ii = 1, 2
  CALL two(ii)%Initiate(n=ii)
  CALL matrix(ii, ii)%Initiate(n=ii)
END DO

! number of messages of one Deallocate
start = e%GetCounter(EXCEPTION_INFORMATION)
CALL one%DEALLOCATE()
tdirect = e%GetCounter(EXCEPTION_INFORMATION) - start
IF (isdebug) CALL OK(tdirect .GT. 0, "Deallocate raises messages")

! Test 1: the finalizer of a scalar calls Deallocate
CALL one%Initiate(n=2)
start = e%GetCounter(EXCEPTION_INFORMATION)
DEALLOCATE (one)
tone = e%GetCounter(EXCEPTION_INFORMATION) - start
CALL OK(tone .GE. tdirect, "scalar")
IF (isdebug) CALL OK(tone .GT. 0, "scalar: finalizer is called")

! Test 2: each element of an array is finalized
start = e%GetCounter(EXCEPTION_INFORMATION)
DEALLOCATE (two)
tans = e%GetCounter(EXCEPTION_INFORMATION) - start
CALL OK(tans .EQ. 2 * tone, "array of rank 1")

! Test 3: the same for rank 2, also for the empty objects
start = e%GetCounter(EXCEPTION_INFORMATION)
DEALLOCATE (matrix)
tans = e%GetCounter(EXCEPTION_INFORMATION) - start
CALL OK(tans .EQ. 4 * tone, "array of rank 2")

! Test 4: MeshFacetDataDeallocate frees each element once
start = e%GetCounter(EXCEPTION_INFORMATION)
CALL MeshFacetDataDeallocate(vec)
tans = e%GetCounter(EXCEPTION_INFORMATION) - start
IF (isdebug) tans = tans - 2
CALL OK(tans .EQ. 3 * tone, "MeshFacetDataDeallocate")

END PROGRAM main

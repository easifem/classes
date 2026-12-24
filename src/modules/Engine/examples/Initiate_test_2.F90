!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Testing Initiate and Deallocate of two LisOmpEngine objects
!
! Lis has one state for the whole program. The first engine starts it
! and the last engine stops it.
!
! When Lis stops, it forgets all its vectors. Then lis_vector_is_null
! returns 1 for a vector that was made before. It returns 0 while Lis
! still knows the vector. The test uses this to see if Lis is running.
!
! Without USE_LIS the engine is a stub, so there is nothing to check.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT64
USE LisOmpEngine_Class, ONLY: LisOmpEngine_
USE Test_Method, ONLY: OK
IMPLICIT NONE

#ifdef USE_LIS
#include "lisf.h"

TYPE(LisOmpEngine_) :: a, b
INTEGER(INT64) :: vec
INTEGER(I4B) :: ierr

CALL e%SetQuietMode(math%yes)

CALL a%Initiate()
CALL b%Initiate()
CALL MakeVector(vec)
CALL OK(IsKnown(vec), "Initiate: Lis is running")

! Test 1: Deallocate of one engine does not stop Lis for the other
BLOCK
  CALL a%DEALLOCATE()
  CALL OK(IsKnown(vec), "Deallocate: Lis runs while b uses it")

  CALL a%DEALLOCATE()
  CALL OK(IsKnown(vec), "Deallocate: second call does nothing")
END BLOCK

! Test 2: a second Initiate of the same engine is not counted
BLOCK
  CALL b%Initiate()
  CALL b%DEALLOCATE()
  CALL OK(.NOT. IsKnown(vec), "Deallocate: last engine stops Lis")
END BLOCK

! Test 3: Lis can be started again
BLOCK
  CALL a%Initiate()
  CALL MakeVector(vec)
  CALL OK(IsKnown(vec), "Initiate: Lis is running again")
  CALL lis_vector_destroy(vec, ierr)
  CALL a%DEALLOCATE()
END BLOCK

CONTAINS

! Makes a Lis vector of size 4
SUBROUTINE MakeVector(v)
  INTEGER(INT64), INTENT(OUT) :: v
  INTEGER(I4B) :: ierr0
  v = 0_INT64
  CALL lis_vector_create(LIS_COMM_WORLD, v, ierr0)
  CALL lis_vector_set_size(v, 0_I4B, 4_I4B, ierr0)
END SUBROUTINE MakeVector

! True if Lis still knows the vector
FUNCTION IsKnown(v) RESULT(ans)
  INTEGER(INT64), INTENT(IN) :: v
  LOGICAL :: ans
  INTEGER(I4B) :: isnull
  CALL lis_vector_is_null(v, isnull)
  ans = isnull .EQ. 0_I4B
END FUNCTION IsKnown

#else

CALL e%SetQuietMode(math%yes)
CALL OK(.TRUE., "LisOmpEngine: skipped, the build has no USE_LIS")

#endif

END PROGRAM main

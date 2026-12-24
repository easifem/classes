!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Testing Initiate and Deallocate of two LisOmpEngine objects
!
! Lis has one state for the whole program. The first engine starts it
! and the last engine stops it.
!
! When Lis stops, it frees all its vectors. The C function lis_is_malloc
! tells if Lis still knows the memory of a vector, without reading it.
! The test uses this to see if Lis is running.
!
! Without USE_LIS the engine is a stub, so there is nothing to check.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
#ifdef USE_LIS
USE lis, ONLY: LIS_COMM_WORLD
USE lis, ONLY: LIS_INT
USE lis, ONLY: LIS_VECTOR
USE lis, ONLY: lis_vector_create
USE lis, ONLY: lis_vector_destroy
USE lis, ONLY: lis_vector_set_size
#endif
USE LisOmpEngine_Class, ONLY: LisOmpEngine_
USE Test_Method, ONLY: OK
IMPLICIT NONE

#ifdef USE_LIS
TYPE(LisOmpEngine_) :: a, b
TYPE(LIS_VECTOR) :: vec
INTEGER(I4B) :: ierr

INTERFACE
  FUNCTION lis_is_malloc(p) RESULT(ans) BIND(C)
    IMPORT :: LIS_INT, LIS_VECTOR
    TYPE(LIS_VECTOR), VALUE :: p
    INTEGER(LIS_INT) :: ans
  END FUNCTION lis_is_malloc
END INTERFACE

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
  ierr = lis_vector_destroy(vec)
  CALL a%DEALLOCATE()
END BLOCK

CONTAINS

! Makes a Lis vector of size 4
SUBROUTINE MakeVector(v)
  TYPE(LIS_VECTOR), INTENT(INOUT) :: v
  INTEGER(I4B) :: ierr0
  ierr0 = lis_vector_create(LIS_COMM_WORLD, v)
  ierr0 = lis_vector_set_size(v, 0_I4B, 4_I4B)
END SUBROUTINE MakeVector

! True if Lis still knows the vector
FUNCTION IsKnown(v) RESULT(ans)
  TYPE(LIS_VECTOR), INTENT(IN) :: v
  LOGICAL :: ans
  ans = lis_is_malloc(v) .NE. 0
END FUNCTION IsKnown

#else

CALL e%SetQuietMode(math%yes)
CALL OK(.TRUE., "LisOmpEngine: skipped, the build has no USE_LIS")

#endif

END PROGRAM main

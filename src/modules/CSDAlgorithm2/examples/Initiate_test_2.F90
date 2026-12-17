!> author: Shion Shimizu
! date: 2026-12-17
! summary: Initiate of CSDAlgorithm2_ without a method routine
!
! A default object has the name BATH. It is gamma-Bathe with
! splittingRatio = 0.5, so b0 = b1 = b2 = 1/3. Initiate must give the
! same finite coefficients as after BatheMethod(). The same holds after
! DEALLOCATE.
!
! If b2 is zero, the second substep divides by zero. A debug build
! raises an error for it.

PROGRAM main
USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_IS_FINITE
USE BaseType, ONLY: math => TypeMathOpt
USE CSDAlgorithm2_Class, ONLY: CSDAlgorithm2_
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

#ifdef DEBUG_VER
INTEGER(I4B), PARAMETER :: expectedErrors = 1
#else
INTEGER(I4B), PARAMETER :: expectedErrors = 0
#endif

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP, dt = 0.1_DFP
TYPE(CSDAlgorithm2_) :: obj, ref

CALL e%SetQuietMode(math%yes)

CALL ref%BatheMethod()
CALL ref%Initiate(dt=dt)

! Test 1: Initiate on a default object
BLOCK
  CALL obj%Initiate(dt=dt)
  CALL CheckFinite("default")
  CALL CheckSame("default")
END BLOCK

! Test 2: Initiate after DEALLOCATE
BLOCK
  CALL obj%NewmarkBetaMethod(beta=0.3_DFP, gamma=0.6_DFP, form="A")
  CALL obj%DEALLOCATE()
  CALL obj%Initiate(dt=dt)
  CALL CheckFinite("after DEALLOCATE")
  CALL CheckSame("after DEALLOCATE")
END BLOCK

! Test 3: b2 = 0 is an error in a debug build, but only for BATH
BLOCK
  INTEGER(I4B) :: nerr

  CALL e%SetStopOnError(math%no)

  CALL obj%BatheMethod()
  obj%b2 = math%zero
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%Initiate(dt=dt)
  nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
  CALL OK(nerr .EQ. expectedErrors, "BATH, b2 = 0: error in debug")

  CALL obj%NewmarkBetaMethod()
  obj%b2 = math%zero
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%Initiate(dt=dt)
  nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
  CALL OK(nerr .EQ. 0, "NEWM, b2 = 0: no error")

  CALL e%SetStopOnError(math%yes)
END BLOCK

CALL obj%DEALLOCATE()
CALL ref%DEALLOCATE()

CONTAINS

! All coefficients of obj are finite
SUBROUTINE CheckFinite(label)
  CHARACTER(*), INTENT(IN) :: label

  CALL OK(ALL(IEEE_IS_FINITE(obj%tanmat)), label//": tanmat finite")
  CALL OK(ALL(IEEE_IS_FINITE(obj%rhs)), label//": rhs finite")
  CALL OK(ALL(IEEE_IS_FINITE(obj%vel)) .AND. &
          ALL(IEEE_IS_FINITE(obj%acc)), label//": vel and acc finite")
END SUBROUTINE CheckFinite

! obj has the weights and the coefficients of ref
SUBROUTINE CheckSame(label)
  CHARACTER(*), INTENT(IN) :: label

  CALL OK(ALL(ABS([obj%b0, obj%b1, obj%b2] - [ref%b0, ref%b1, ref%b2]) &
              .LT. tol), label//": weights of gamma-Bathe")
  CALL OK(ALL(ABS(obj%tanmat - ref%tanmat) .LT. tol), &
          label//": tanmat of gamma-Bathe")
  CALL OK(ALL(ABS(obj%rhs - ref%rhs) .LT. tol), &
          label//": rhs of gamma-Bathe")
  CALL OK(ALL(ABS(obj%dis - ref%dis) .LT. tol) .AND. &
          ALL(ABS(obj%vel - ref%vel) .LT. tol) .AND. &
          ALL(ABS(obj%acc - ref%acc) .LT. tol), &
          label//": dis, vel, acc of gamma-Bathe")
END SUBROUTINE CheckSame

END PROGRAM main

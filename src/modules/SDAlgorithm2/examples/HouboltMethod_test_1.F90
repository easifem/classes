!> author: Shion Shimizu
! date: 2026-12-17
! summary: HouboltMethod of SDAlgorithm2_
!
! The model problem is m u'' + c u' + k u = f(t) with one unknown.
!
!- Test 1: HouboltMethod sets the name HOUB and keeps the form and the
!  force evaluation option.
!- Test 2: the displacements of both forms are equal to those of the
!  classical Houbolt method, which stores the last three displacements.
!  The force time is t(n+1).
!- Test 3: the displacement and the velocity are second order accurate,
!  and the acceleration is first order accurate. Halving dt divides the
!  errors at t = 1 by about 4, 4 and 2.
!- Test 4: with w dt = 100 the method is stable and damps the solution.
!- Test 5: a constant acceleration is integrated exactly.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE SDAlgorithm2_Class, ONLY: SDAlgorithm2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(SDAlgorithm2_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: name, form and option
BLOCK
  CALL obj%HouboltMethod()
  CALL OK(obj%name .EQ. "HOUB", "name = HOUB")
  CALL OK(obj%GetForm() .EQ. "U", "default form = U")
  CALL OK(.NOT. obj%IsInitiated(), "not initiated")
  CALL obj%HouboltMethod(FORM="a")
  CALL OK(obj%GetForm() .EQ. "A", "argument form")
  CALL obj%SetForceEvaluation("evaluate")
  CALL obj%HouboltMethod()
  CALL OK(obj%GetForm() .EQ. "A", "form is kept")
  CALL OK(obj%GetForceEvaluation() .EQ. "E", "option is kept")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: same displacements as the classical multistep method
BLOCK
  CALL CompareWithMultistep("U")
  CALL CompareWithMultistep("A")
  CALL OK(ABS(obj%GetForceTime(1.0_DFP) - 1.1_DFP) .LT. tol, &
          "force time is t(n+1)")
END BLOCK

! Test 3: order of accuracy
BLOCK
  REAL(DFP) :: ratio(3)

  ratio = ErrorAtOne(200) / ErrorAtOne(400)
  CALL OK(ABS(ratio(1) - 4.0_DFP) .LT. 0.2_DFP, "u is second order")
  CALL OK(ABS(ratio(2) - 4.0_DFP) .LT. 0.2_DFP, "v is second order")
  CALL OK(ABS(ratio(3) - 2.0_DFP) .LT. 0.1_DFP, "a is first order")
END BLOCK

! Test 4: stable and dissipative for a large step
BLOCK
  REAL(DFP), PARAMETER :: mck(3) = [1.0_DFP, 0.0_DFP, 1.0E4_DFP]
  REAL(DFP) :: x(3)
  INTEGER(I4B) :: n

  CALL obj%HouboltMethod(FORM="U")
  CALL obj%Initiate(dt=1.0_DFP)
  x = [1.0_DFP, 0.0_DFP, -mck(3)]
  DO n = 1, 50
    x = OneStep(obj, mck, x, 0.0_DFP, 0.0_DFP)
  END DO
  CALL OK(ABS(x(1)) .LT. 1.0E-6_DFP, "w dt = 100 is damped")
END BLOCK

! Test 5: m u'' = 2 with u(0) = 1, v(0) = 3 gives u = 1 + 3 t + t^2
BLOCK
  REAL(DFP), PARAMETER :: mck(3) = [1.0_DFP, 0.0_DFP, 0.0_DFP]
  REAL(DFP) :: x(3)
  INTEGER(I4B) :: n

  CALL obj%Initiate(dt=0.1_DFP)
  x = [1.0_DFP, 3.0_DFP, 2.0_DFP]
  DO n = 1, 10
    x = OneStep(obj, mck, x, 2.0_DFP, 2.0_DFP)
  END DO
  CALL OK(ALL(ABS(x - [5.0_DFP, 5.0_DFP, 2.0_DFP]) .LT. tol), &
          "constant acceleration is exact")
END BLOCK

CONTAINS

! One step as in a kernel; mck = (m, c, k), x = (u, v, a), f1 and f2 are
! the forces at tn and t(n+1)
FUNCTION OneStep(algo, mck, x, f1, f2) RESULT(ans)
  TYPE(SDAlgorithm2_), INTENT(IN) :: algo
  REAL(DFP), INTENT(IN) :: mck(3), x(3), f1, f2
  REAL(DFP) :: ans(3)

  REAL(DFP) :: rhs, y(4)

  rhs = DOT_PRODUCT(mck, algo%rhs_u1) * x(1) &
        + DOT_PRODUCT(mck, algo%rhs_v1) * x(2) &
        + DOT_PRODUCT(mck, algo%rhs_a1) * x(3) &
        + algo%rhs_f1 * f1 + algo%rhs_f2 * f2
  y = [x, rhs / DOT_PRODUCT(algo%tanmat, mck)]
  ans = [DOT_PRODUCT(algo%dis, y), DOT_PRODUCT(algo%vel, y), &
         DOT_PRODUCT(algo%acc, y)]
END FUNCTION OneStep

! Compares 50 steps with the classical method. w(1:3) holds the
! displacements at tn, t(n-1) and t(n-2).
SUBROUTINE CompareWithMultistep(form)
  CHARACTER(*), INTENT(IN) :: form

  REAL(DFP), PARAMETER :: h = 0.1_DFP
  REAL(DFP), PARAMETER :: mck(3) = [2.0_DFP, 0.7_DFP, 5.0_DFP]
  REAL(DFP) :: x(3), w(3), unew, t, rhs, err
  INTEGER(I4B) :: n

  CALL obj%HouboltMethod(FORM=form)
  CALL obj%Initiate(dt=h)

  x(1:2) = [1.0_DFP, -0.5_DFP]
  x(3) = (Force(0.0_DFP) - mck(2) * x(2) - mck(3) * x(1)) / mck(1)
  w(1) = x(1)
  w(2) = x(1) - h * x(2) + h**2 * x(3) / 2.0_DFP
  w(3) = x(1) - 2.0_DFP * h * x(2) + 2.0_DFP * h**2 * x(3)

  err = 0.0_DFP
  DO n = 1, 50
    t = REAL(n, DFP) * h
    rhs = Force(t) + mck(1) / h**2 &
          * (5.0_DFP * w(1) - 4.0_DFP * w(2) + w(3)) &
          + mck(2) / (6.0_DFP * h) &
          * (18.0_DFP * w(1) - 9.0_DFP * w(2) + 2.0_DFP * w(3))
    unew = rhs / (2.0_DFP * mck(1) / h**2 &
                  + 11.0_DFP * mck(2) / (6.0_DFP * h) + mck(3))
    w = [unew, w(1), w(2)]

    x = OneStep(obj, mck, x, Force(t - h), Force(t))
    err = MAX(err, ABS(x(1) - unew))
  END DO
  CALL OK(err .LT. tol, form//"-form: same as the multistep method")
END SUBROUTINE CompareWithMultistep

! Force of the model problem in test 2
FUNCTION Force(t) RESULT(ans)
  REAL(DFP), INTENT(IN) :: t
  REAL(DFP) :: ans

  ans = 3.0_DFP * SIN(2.0_DFP * t) + 1.0_DFP
END FUNCTION Force

! Errors of u, v and a at t = 1 with nstep steps for u'' + 4 u = 0,
! exact u = COS(2 t)
FUNCTION ErrorAtOne(nstep) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: nstep
  REAL(DFP) :: ans(3)

  REAL(DFP), PARAMETER :: mck(3) = [1.0_DFP, 0.0_DFP, 4.0_DFP]
  REAL(DFP) :: x(3)
  INTEGER(I4B) :: n

  CALL obj%HouboltMethod(FORM="U")
  CALL obj%Initiate(dt=1.0_DFP / REAL(nstep, DFP))
  x = [1.0_DFP, 0.0_DFP, -4.0_DFP]
  DO n = 1, nstep
    x = OneStep(obj, mck, x, 0.0_DFP, 0.0_DFP)
  END DO
  ans = ABS(x - [COS(2.0_DFP), -2.0_DFP * SIN(2.0_DFP), &
                 -4.0_DFP * COS(2.0_DFP)])
END FUNCTION ErrorAtOne

END PROGRAM main

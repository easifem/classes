! This program is a part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
!
! This program is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! You should have received a copy of the GNU General Public License
! along with this program.  If not, see <https: //www.gnu.org/licenses/>

SUBMODULE(SequentialSolveSDAlgorithm2_Class) Methods
USE AbstractSingleStepSDAlgorithm2_Class, ONLY: &
  AbstractSingleStepSDAlgorithm2Deallocate
USE AbstractSingleStepSDAlgorithm2_Class, ONLY: &
  AbstractSingleStepSDAlgorithm2Display
USE Display_Method, ONLY: Display
USE InputUtility, ONLY: Input
USE StringUtility, ONLY: UpperCase

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: &
  modName = "SequentialSolveSDAlgorithm2_Class@Methods.F90"
#endif

! entries that are zero, up to subnormal values
REAL(DFP), PARAMETER :: zeroTol = TINY(1.0_DFP)

CONTAINS

!----------------------------------------------------------------------------
!                                                                 ResetMethod
!----------------------------------------------------------------------------

! Reset obj before a method routine stores its parameters. The form and
! the force evaluation option are not parameters of the method, so keep
! them.

SUBROUTINE ResetMethod(obj)
  CLASS(SequentialSolveSDAlgorithm2_), INTENT(INOUT) :: obj
  !! algorithm object

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ResetMethod()"
#endif

  CHARACTER(1) :: aform, forceEvaluation

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  aform = obj%FORM
  forceEvaluation = obj%forceEvaluation

  CALL obj%DEALLOCATE()

  obj%FORM = aform
  obj%forceEvaluation = forceEvaluation

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ResetMethod

!----------------------------------------------------------------------------
!                                                                  SetTableau
!----------------------------------------------------------------------------

! Store the tableau. Abar and bbar are stored only if both are given.

SUBROUTINE SetTableau(obj, a, b, c, abar, bbar)
  CLASS(SequentialSolveSDAlgorithm2_), INTENT(INOUT) :: obj
  !! algorithm object
  REAL(DFP), INTENT(IN) :: a(:, :)
  !! matrix A, (s, s)
  REAL(DFP), INTENT(IN) :: b(:)
  !! weights, (s)
  REAL(DFP), INTENT(IN) :: c(:)
  !! times of the stages, (s)
  REAL(DFP), OPTIONAL, INTENT(IN) :: abar(:, :)
  !! matrix Abar of the displacement, (s, s)
  REAL(DFP), OPTIONAL, INTENT(IN) :: bbar(:)
  !! weights of the displacement, (s)

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "SetTableau()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  obj%butcherA = a
  obj%butcherB = b
  obj%butcherC = c

  IF (PRESENT(abar) .AND. PRESENT(bbar)) THEN
    obj%butcherAbar = abar
    obj%butcherBbar = bbar
  END IF

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE SetTableau

!----------------------------------------------------------------------------
!                                                                 BatheMethod
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_BatheMethod
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_BatheMethod()"
LOGICAL(LGT) :: isok
#endif

REAL(DFP) :: s, b0, b1, b2, a(3, 3)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL ResetMethod(obj)

obj%name = "BATH"
obj%splittingRatio = Input(default=math%half, option=splittingRatio)
s = obj%splittingRatio

#ifdef DEBUG_VER
isok = (s .GT. math%zero) .AND. (s .LT. math%two)
CALL AssertError1(isok, myName, "splittingRatio must be in (0, 2)")
#endif

IF (PRESENT(rhoInf)) THEN
  ! rho-infinity-Bathe
  obj%rhoInf = rhoInf

#ifdef DEBUG_VER
  isok = (rhoInf .GE. math%zero) .AND. (rhoInf .LE. math%one)
  CALL AssertError1(isok, myName, "rhoInf must be in [0, 1]")
#endif

  b1 = (rhoInf + math%one) / (math%two * s * (rhoInf - math%one) + 4.0_DFP)
  b0 = math%half + (s - math%one) * b1
  b2 = math%half - s * b1

ELSE IF (PRESENT(beta1) .OR. PRESENT(beta2)) THEN
  ! beta1/beta2-Bathe
  obj%beta1 = Input(default=math%one / 3.0_DFP, option=beta1)
  obj%beta2 = Input(default=math%one - obj%beta1, option=beta2)
  b0 = (math%one - obj%beta1) * s
  b1 = (math%one - obj%beta2) * (math%one - s) + obj%beta1 * s
  b2 = (math%one - s) * obj%beta2

ELSE
  ! gamma-Bathe
  b0 = math%half / (math%two - s)
  b1 = b0
  b2 = (math%one - s) / (math%two - s)

END IF

! trapezoidal rule to tn + s dt, then the three point backward Euler rule
a = math%zero
a(2, 1:2) = math%half * s
a(3, :) = [b0, b1, b2]
CALL SetTableau(obj, a=a, b=[b0, b1, b2], c=[math%zero, s, math%one])

IF (PRESENT(FORM)) CALL obj%SetForm(FORM)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_BatheMethod

!----------------------------------------------------------------------------
!                                                            RungeKuttaMethod
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_RungeKuttaMethod
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_RungeKuttaMethod()"
#endif

! g of SDIRK3, the root of x^3 - 3 x^2 + 3/2 x - 1/6 in (1/6, 1/2)
REAL(DFP), PARAMETER :: g3 = 0.43586652150845899941601945119355684_DFP
CHARACTER(16) :: aname
REAL(DFP) :: g, w, a2(2, 2), a3(3, 3), a4(4, 4)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL ResetMethod(obj)

aname = UpperCase(name)

SELECT CASE (aname)

CASE ("SDIRK2")
  g = math%one - math%one / SQRT(math%two)
  a2 = RESHAPE([g, math%one - g, math%zero, g], [2, 2])
  CALL SetTableau(obj, a=a2, b=[math%one - g, g], c=[g, math%one])

CASE ("SDIRK3")
  g = g3
  w = math%half * (math%one + g)
  a3 = math%zero
  a3(1, 1) = g
  a3(2, 1:2) = [w - g, g]
  a3(3, :) = [-0.25_DFP * (6.0_DFP * g**2 - 16.0_DFP * g + math%one), &
              0.25_DFP * (6.0_DFP * g**2 - 20.0_DFP * g + 5.0_DFP), g]
  CALL SetTableau(obj, a=a3, b=a3(3, :), c=[g, w, math%one])

CASE ("TRBDF2")
  g = math%two - SQRT(math%two)
  w = 0.25_DFP * SQRT(math%two)
  a3 = math%zero
  a3(2, 1:2) = math%half * g
  a3(3, :) = [w, w, math%half * g]
  CALL SetTableau(obj, a=a3, b=a3(3, :), c=[math%zero, g, math%one])

CASE ("RK4")
  a4 = math%zero
  a4(2, 1) = math%half
  a4(3, 2) = math%half
  a4(4, 3) = math%one
  CALL SetTableau(obj, a=a4, b=[math%one, math%two, math%two, &
                                math%one] / 6.0_DFP, &
                  c=[math%zero, math%half, math%half, math%one])

CASE DEFAULT
#ifdef DEBUG_VER
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    '[CONFIG ERROR] :: unknown Runge-Kutta method "'// &
                    name//'", it should be SDIRK2, SDIRK3, TRBDF2 or RK4')
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN

END SELECT

obj%name = aname

IF (PRESENT(FORM)) CALL obj%SetForm(FORM)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_RungeKuttaMethod

!----------------------------------------------------------------------------
!                                                        ButcherTableauMethod
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ButcherTableauMethod
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ButcherTableauMethod()"
LOGICAL(LGT) :: isok
INTEGER(I4B) :: ii
#endif

INTEGER(I4B) :: ns

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL ResetMethod(obj)

ns = SIZE(b)

#ifdef DEBUG_VER
isok = (ns .GE. 1) .AND. (SIZE(a, 1) .EQ. ns) .AND. (SIZE(a, 2) .EQ. ns)
IF (PRESENT(c)) isok = isok .AND. (SIZE(c) .EQ. ns)
IF (PRESENT(abar)) isok = isok .AND. (SIZE(abar, 1) .EQ. ns) .AND. &
                          (SIZE(abar, 2) .EQ. ns)
IF (PRESENT(bbar)) isok = isok .AND. (SIZE(bbar) .EQ. ns)
IF (.NOT. isok) THEN
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    '[CONFIG ERROR] :: a and abar must be (s, s), b, c '// &
                    'and bbar (s), with s >= 1')
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF

isok = PRESENT(abar) .EQV. PRESENT(bbar)
IF (.NOT. isok) THEN
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    '[CONFIG ERROR] :: give abar and bbar together')
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF

DO ii = 1, ns - 1
  isok = isok .AND. ALL(ABS(a(ii, ii + 1:)) .LT. zeroTol)
END DO
IF (PRESENT(abar)) THEN
  DO ii = 1, ns - 1
    isok = isok .AND. ALL(ABS(abar(ii, ii + 1:)) .LT. zeroTol)
  END DO
END IF
IF (.NOT. isok) THEN
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    '[CONFIG ERROR] :: a and abar must be lower '// &
                    'triangular')
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

IF (PRESENT(c)) THEN
  CALL SetTableau(obj, a=a, b=b, c=c, abar=abar, bbar=bbar)
ELSE
  CALL SetTableau(obj, a=a, b=b, c=SUM(a, dim=2), abar=abar, bbar=bbar)
END IF

obj%name = "BUTCHER"

IF (PRESENT(FORM)) CALL obj%SetForm(FORM)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ButcherTableauMethod

!----------------------------------------------------------------------------
!                                                               SetDefinition
!----------------------------------------------------------------------------

! Stage i has U_i = Un + dt (sum_j a_ij) Vn + dt^2 sum_l abar_il A_l and
! V_i = Vn + dt sum_l a_il A_l, with Abar = A A for a Runge-Kutta
! method. The acceleration A_l of a stage is An if the stage is the
! first one and explicit at tn, otherwise the unknown of its substep.
! The state at t(n+1) has b and bbar in place of the rows of A and Abar,
! with bbar = A^T b for a Runge-Kutta method.

MODULE PROCEDURE obj_SetDefinition
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetDefinition()"
#endif

REAL(DFP), PARAMETER :: stiffTol = 8.0_DFP * EPSILON(1.0_DFP)
INTEGER(I4B) :: ns, nh, off, nsub, ii, kk, ll
LOGICAL(LGT) :: isFsal, isStiff, isNystrom
INTEGER(I4B), ALLOCATABLE :: idx(:)
REAL(DFP), ALLOCATABLE :: aa(:, :), ba(:)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

! no method: nothing is allocated, and Initiate raises the error
IF (.NOT. ALLOCATED(obj%butcherA)) THEN
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

ns = SIZE(obj%butcherB)
nh = obj%nhist

! coefficients of the displacement
isNystrom = ALLOCATED(obj%butcherAbar)
IF (isNystrom) THEN
  aa = obj%butcherAbar
  ba = obj%butcherBbar
ELSE
  aa = MATMUL(obj%butcherA, obj%butcherA)
  ba = MATMUL(obj%butcherB, obj%butcherA)
END IF

! the first stage is An if it is explicit at tn
isFsal = (ABS(obj%butcherC(1)) .LT. zeroTol) .AND. &
         ALL(ABS(obj%butcherA(1, :)) .LT. zeroTol) .AND. &
         ALL(ABS(aa(1, :)) .LT. zeroTol)

! stiffly accurate: the last stage is a substep and its state is the
! state at t(n+1)
isStiff = ALL(ABS(obj%butcherA(ns, :) - obj%butcherB) .LE. &
              stiffTol * ABS(obj%butcherB))
IF (isNystrom) THEN
  isStiff = isStiff .AND. &
            ALL(ABS(obj%butcherAbar(ns, :) - obj%butcherBbar) .LE. &
                stiffTol * ABS(obj%butcherBbar))
END IF
isStiff = isStiff .AND. .NOT. (isFsal .AND. (ns .EQ. 1))

off = 0
IF (isFsal) off = 1
nsub = ns - off
IF (.NOT. isStiff) nsub = nsub + 1

CALL obj%AllocateCoefficients(nsub)

! position of the acceleration of each stage in the history
ALLOCATE (idx(ns))
DO ll = 1, ns
  idx(ll) = nh + ll - off
END DO
IF (isFsal) idx(1) = 3

DO ii = 1 + off, ns
  kk = ii - off

  obj%stateDis(1, kk) = math%one
  obj%stateDis(2, kk) = dt * SUM(obj%butcherA(ii, :))
  obj%stateVel(2, kk) = math%one
  DO ll = 1, ii
    obj%stateDis(idx(ll), kk) = obj%stateDis(idx(ll), kk) &
                                + dt**2 * aa(ii, ll)
    obj%stateVel(idx(ll), kk) = obj%stateVel(idx(ll), kk) &
                                + dt * obj%butcherA(ii, ll)
  END DO

  obj%substepTime(kk) = obj%butcherC(ii)
  obj%forceTime(kk) = obj%butcherC(ii)
END DO

! state at t(n+1)
obj%dis(1) = math%one
obj%dis(2) = dt * SUM(obj%butcherB)
obj%vel(2) = math%one
DO ll = 1, ns
  obj%dis(idx(ll)) = obj%dis(idx(ll)) + dt**2 * ba(ll)
  obj%vel(idx(ll)) = obj%vel(idx(ll)) + dt * obj%butcherB(ll)
END DO

! the last substep computes A(n+1) from the balance at t(n+1)
IF (.NOT. isStiff) THEN
  obj%stateDis(:, nsub) = obj%dis
  obj%stateVel(:, nsub) = obj%vel
  obj%substepTime(nsub) = math%one
  obj%forceTime(nsub) = math%one
END IF

obj%acc(nh + nsub) = math%one

DO kk = 1, nsub
  obj%massWeight(kk, kk) = math%one
  obj%dampWeight(kk, kk) = math%one
  obj%fintWeight(kk, kk) = math%one

  ! guesses: An, and the displacement for An
  obj%initialGuess(3, kk) = math%one
  obj%initialGuessU(:, kk) = obj%stateDis(:, kk)
  obj%initialGuessU(3, kk) = obj%initialGuessU(3, kk) &
                             + obj%stateDis(nh + kk, kk)
  obj%initialGuessU(nh + kk, kk) = math%zero
END DO

DEALLOCATE (idx, aa, ba)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetDefinition

!----------------------------------------------------------------------------
!                                                                     Display
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Display
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Display()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL AbstractSingleStepSDAlgorithm2Display(obj=obj, msg=msg, &
                                           unitno=unitno)
CALL Display(obj%splittingRatio, "splittingRatio: ", unitno=unitno)
CALL Display(obj%rhoInf, "rhoInf: ", unitno=unitno)
CALL Display(obj%beta1, "beta1: ", unitno=unitno)
CALL Display(obj%beta2, "beta2: ", unitno=unitno)

IF (ALLOCATED(obj%butcherA)) THEN
  CALL Display(obj%butcherA, "butcherA: ", unitno=unitno)
  CALL Display(obj%butcherB, "butcherB: ", unitno=unitno)
  CALL Display(obj%butcherC, "butcherC: ", unitno=unitno)
END IF

IF (ALLOCATED(obj%butcherAbar)) THEN
  CALL Display(obj%butcherAbar, "butcherAbar: ", unitno=unitno)
  CALL Display(obj%butcherBbar, "butcherBbar: ", unitno=unitno)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Display

!----------------------------------------------------------------------------
!                                                                  Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Deallocate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Deallocate()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%splittingRatio = math%half
obj%rhoInf = math%zero
obj%beta1 = math%zero
obj%beta2 = math%zero

IF (ALLOCATED(obj%butcherA)) DEALLOCATE (obj%butcherA)
IF (ALLOCATED(obj%butcherB)) DEALLOCATE (obj%butcherB)
IF (ALLOCATED(obj%butcherC)) DEALLOCATE (obj%butcherC)
IF (ALLOCATED(obj%butcherAbar)) DEALLOCATE (obj%butcherAbar)
IF (ALLOCATED(obj%butcherBbar)) DEALLOCATE (obj%butcherBbar)

CALL AbstractSingleStepSDAlgorithm2Deallocate(obj)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Deallocate

!----------------------------------------------------------------------------
!                                                              Include errors
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE Methods

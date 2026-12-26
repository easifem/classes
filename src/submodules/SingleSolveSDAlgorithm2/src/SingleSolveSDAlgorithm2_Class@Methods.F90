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

SUBMODULE(SingleSolveSDAlgorithm2_Class) Methods
USE AbstractSingleStepSDAlgorithm2_Class, ONLY: &
  AbstractSingleStepSDAlgorithm2Deallocate
USE AbstractSingleStepSDAlgorithm2_Class, ONLY: &
  AbstractSingleStepSDAlgorithm2Display
#ifdef DEBUG_VER
USE ApproxUtility, ONLY: OPERATOR(.approxeq.)
#endif
USE Display_Method, ONLY: Display
USE InputUtility, ONLY: Input

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: &
  modName = "SingleSolveSDAlgorithm2_Class@Methods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                 ResetMethod
!----------------------------------------------------------------------------

! Reset obj before a method routine stores its parameters. The form and
! the force evaluation option are not parameters of the method, so keep
! them.

SUBROUTINE ResetMethod(obj)
  CLASS(SingleSolveSDAlgorithm2_), INTENT(INOUT) :: obj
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
!                                                           NewmarkBetaMethod
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_NewmarkBetaMethod
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_NewmarkBetaMethod()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL ResetMethod(obj)

obj%name = "NEWM"
obj%beta = Input(default=0.25_DFP, option=beta)
obj%gamma = Input(default=math%half, option=gamma)

IF (PRESENT(FORM)) CALL obj%SetForm(FORM)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_NewmarkBetaMethod

!----------------------------------------------------------------------------
!                                                              HHTAlphaMethod
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_HHTAlphaMethod
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_HHTAlphaMethod()"
#endif

REAL(DFP) :: alpha0, areal

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL ResetMethod(obj)

! HHT-alpha is the generalized-alpha method with alphaM = 0 and
! alphaF = -alpha
obj%name = "HHTA"
alpha0 = Input(default=-0.30_DFP, option=alpha)

obj%alphaM = math%zero
obj%alphaF = -alpha0

areal = (math%one - alpha0)**2 * 0.25_DFP
obj%beta = Input(default=areal, option=beta)

areal = (math%one - math%two * alpha0) * math%half
obj%gamma = Input(default=areal, option=gamma)

IF (PRESENT(FORM)) CALL obj%SetForm(FORM)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_HHTAlphaMethod

!----------------------------------------------------------------------------
!                                                      GeneralizedAlphaMethod
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GeneralizedAlphaMethod
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GeneralizedAlphaMethod()"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
LOGICAL(LGT) :: isok
#endif

REAL(DFP) :: rho, areal

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL ResetMethod(obj)

obj%name = "GENA"

! optimal parameters for the spectral radius rhoInf at infinite frequency
rho = Input(default=0.8_DFP, option=rhoInf)

#ifdef DEBUG_VER
IF (rho .approxeq. -math%one) THEN
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    '[CONFIG ERROR] :: rhoInf = -1 divides by zero')
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

areal = (math%two * rho - math%one) / (rho + math%one)
obj%alphaM = Input(default=areal, option=alphaM)

areal = rho / (rho + math%one)
obj%alphaF = Input(default=areal, option=alphaF)

! second order accuracy and maximal high frequency dissipation
areal = math%one - obj%alphaM + obj%alphaF
obj%gamma = Input(default=areal - math%half, option=gamma)
obj%beta = Input(default=0.25_DFP * areal**2, option=beta)

#ifdef DEBUG_VER
! alphaF >= 1 removes the stiffness from the tangent or changes its sign.
! The other checks give only a warning: the step can be computed.
isok = (obj%alphaM .LE. obj%alphaF + tol) &
       .AND. (obj%alphaF .LE. math%half + tol) &
       .AND. (obj%beta .GE. 0.25_DFP &
              + math%half * (obj%alphaF - obj%alphaM) - tol)

IF (obj%alphaF .GE. math%one) THEN
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    '[CONFIG ERROR] :: alphaF must be less than 1')
ELSE IF ((rho .LT. math%zero) .OR. (rho .GT. math%one)) THEN
  CALL e%RaiseWarning(modName//'::'//myName//' - '// &
                      'rhoInf is outside [0, 1]: the method is not '// &
                      'unconditionally stable')
ELSE IF (.NOT. isok) THEN
  CALL e%RaiseWarning(modName//'::'//myName//' - '// &
                      'the method is not unconditionally stable: '// &
                      'it needs alphaM <= alphaF <= 1/2 and '// &
                      'beta >= 1/4 + (alphaF - alphaM) / 2')
END IF
#endif

IF (PRESENT(FORM)) CALL obj%SetForm(FORM)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GeneralizedAlphaMethod

!----------------------------------------------------------------------------
!                                                           CollocationMethod
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_CollocationMethod
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_CollocationMethod()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL ResetMethod(obj)

obj%name = "COLL"
obj%beta = Input(default=math%one / 6.0_DFP, option=beta)
obj%gamma = Input(default=math%half, option=gamma)
obj%theta = Input(default=1.4_DFP, option=theta)

IF (PRESENT(FORM)) CALL obj%SetForm(FORM)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_CollocationMethod

!----------------------------------------------------------------------------
!                                                               HouboltMethod
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_HouboltMethod
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_HouboltMethod()"
LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL ResetMethod(obj)

obj%name = "HOUB"

! gamma and beta multiply A(n+1) in the updates of V and U, as in Newmark
obj%gamma = Input(default=1.5_DFP, option=gamma1)
obj%beta = math%half * (math%half + obj%gamma)

#ifdef DEBUG_VER
isok = obj%gamma .GT. -math%half
CALL AssertError1(isok, myName, "gamma1 must be greater than -1/2")
#endif

IF (PRESENT(FORM)) CALL obj%SetForm(FORM)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_HouboltMethod

!----------------------------------------------------------------------------
!                                                               SetDefinition
!----------------------------------------------------------------------------

! One substep. The history is x = [Un, Vn, An, A(n+1)], and the unknown
! is x(4). Every method uses the Newmark relations over h for the state
! of the substep.

MODULE PROCEDURE obj_SetDefinition
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetDefinition()"
#endif

REAL(DFP) :: h, b, g, w0, w1

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

SELECT CASE (obj%name)

CASE ("NEWM", "HHTA", "GENA")
  CALL obj%AllocateCoefficients(1)
  h = dt
  CALL SetNewmarkState(obj, h)

  ! HHT-alpha and generalized-alpha weigh the states at tn and t(n+1);
  ! Newmark-beta has alphaM = alphaF = 0
  obj%massWeight(0:1, 1) = [obj%alphaM, math%one - obj%alphaM]
  obj%dampWeight(0:1, 1) = [obj%alphaF, math%one - obj%alphaF]
  obj%fintWeight(0:1, 1) = obj%dampWeight(0:1, 1)
  obj%substepTime(1) = math%one
  obj%forceTime(1) = math%one - obj%alphaF

  obj%dis = obj%stateDis(:, 1)
  obj%vel = obj%stateVel(:, 1)
  obj%acc = [math%zero, math%zero, math%zero, math%one]

CASE ("COLL")
#ifdef DEBUG_VER
  IF (obj%theta .approxeq. math%zero) THEN
    CALL e%RaiseError(modName//'::'//myName//' - '// &
                      '[CONFIG ERROR] :: theta must not be zero')
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
    RETURN
  END IF
#endif

  CALL obj%AllocateCoefficients(1)
  h = obj%theta * dt
  CALL SetNewmarkState(obj, h)

  obj%massWeight(1, 1) = math%one
  obj%dampWeight(1, 1) = math%one
  obj%fintWeight(1, 1) = math%one
  obj%substepTime(1) = obj%theta
  obj%forceTime(1) = obj%theta

  ! A(n+1) = (1 - 1/theta) An + A(n+theta) / theta, then the Newmark
  ! relations over dt
  obj%acc = [math%zero, math%zero, math%one - math%one / obj%theta, &
             math%one / obj%theta]
  h = dt
  obj%dis = [math%one, h, h**2 * (math%half - obj%beta), math%zero] &
            + obj%beta * h**2 * obj%acc
  obj%vel = [math%zero, math%one, h * (math%one - obj%gamma), math%zero] &
            + obj%gamma * h * obj%acc

CASE ("HOUB")
  CALL obj%AllocateCoefficients(1)
  h = dt
  b = obj%beta
  g = math%half * (math%half - obj%gamma)

  obj%stateDis(:, 1) = [math%one, h, h**2 * (math%half - b), h**2 * b]
  obj%stateVel(:, 1) = [math%zero, math%one, h * g, h * obj%gamma]

  ! weights of the balance of Chung and Hulbert (1994)
  w0 = (b - math%one) / (math%two * b)
  w1 = (b + math%one) / (math%two * b)
  obj%massWeight(0:1, 1) = [-b, math%two * b]
  obj%dampWeight(0:1, 1) = [w0, w1]
  obj%fintWeight(0:1, 1) = [math%zero, math%one]
  obj%substepTime(1) = math%one
  obj%forceTime(1) = math%one

  obj%dis = obj%stateDis(:, 1)
  obj%vel = obj%stateVel(:, 1)
  obj%acc = [math%zero, math%zero, math%zero, math%one]

  obj%initialGuess(:, 1) = [math%zero, math%zero, math%one, math%zero]
  ! the displacement for A(n+1) = An
  obj%initialGuessU(:, 1) = [math%one, h, math%half * h**2, math%zero]

CASE DEFAULT
  ! no method: nothing is allocated, and Initiate raises the error

END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetDefinition

!----------------------------------------------------------------------------
!                                                             SetNewmarkState
!----------------------------------------------------------------------------

! The state of the substep from the Newmark relations over h, and the
! guesses: An for the acceleration, the Newmark predictor (A(n+1) = 0)
! for the displacement.

SUBROUTINE SetNewmarkState(obj, h)
  CLASS(SingleSolveSDAlgorithm2_), INTENT(INOUT) :: obj
  !! algorithm object, with the coefficients allocated for one substep
  REAL(DFP), INTENT(IN) :: h
  !! length of the substep

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "SetNewmarkState()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  obj%stateDis(:, 1) = [math%one, h, h**2 * (math%half - obj%beta), &
                        h**2 * obj%beta]
  obj%stateVel(:, 1) = [math%zero, math%one, h * (math%one - obj%gamma), &
                        h * obj%gamma]

  obj%initialGuess(:, 1) = [math%zero, math%zero, math%one, math%zero]
  obj%initialGuessU(:, 1) = [math%one, h, h**2 * (math%half - obj%beta), &
                             math%zero]

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE SetNewmarkState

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
CALL Display(obj%alphaM, "alphaM: ", unitno=unitno)
CALL Display(obj%alphaF, "alphaF: ", unitno=unitno)
CALL Display(obj%beta, "beta: ", unitno=unitno)
CALL Display(obj%gamma, "gamma: ", unitno=unitno)
CALL Display(obj%theta, "theta: ", unitno=unitno)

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

obj%alphaM = math%zero
obj%alphaF = math%zero
obj%beta = 0.25_DFP
obj%gamma = math%half
obj%theta = math%one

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

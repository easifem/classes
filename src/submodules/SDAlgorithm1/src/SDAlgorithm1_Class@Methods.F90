! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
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

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-06
! summary: Methods of SDAlgorithm1_

SUBMODULE(SDAlgorithm1_Class) Methods
USE ApproxUtility, ONLY: OPERATOR(.APPROXEQ.)
USE Display_Method, ONLY: Display
USE InputUtility, ONLY: Input
USE StringUtility, ONLY: UpperCase
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "SDAlgorithm1_Class@Methods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                AlphaMethod
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_AlphaMethod
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_AlphaMethod()"
#endif

CHARACTER(1) :: forceEvaluation

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

! the force evaluation option is not a parameter of the method, keep it
forceEvaluation = obj%forceEvaluation
CALL obj%DEALLOCATE()
obj%forceEvaluation = forceEvaluation

obj%name = "ALPH"
obj%alpha = Input(default=math%half, option=alpha)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_AlphaMethod

!----------------------------------------------------------------------------
!                                                                  Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate()"
LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = dt .GT. math%zero
CALL AssertError1(isok, myName, "dt must be positive")
#endif

#ifdef DEBUG_VER
isok = obj%name .EQ. "ALPH"
CALL AssertError1(isok, myName, "unknown method name: "//obj%name)
#endif

CALL AlphaMethodCoefficients(obj, dt)

! the force of the balance
IF (obj%forceEvaluation .EQ. "E") THEN
  ! evaluate at the force time
  obj%rhs_f1 = math%zero
  obj%rhs_f2 = math%one
ELSE
  ! interpolate the force
  obj%rhs_f1 = math%one - obj%forceTime
  obj%rhs_f2 = obj%forceTime
END IF

obj%dt = dt
obj%isInit = math%yes

CALL obj%MakeZeros()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Initiate

!----------------------------------------------------------------------------
!                                                    AlphaMethodCoefficients
!----------------------------------------------------------------------------

! Alpha method (generalized trapezoidal method). The balance at
! t_f = tn + alpha dt
!   M (U(n+1) - Un)/dt + K (alpha U(n+1) + (1 - alpha) Un) = F(t_f)
! gives, with sol = U(n+1),
!   [M/dt + alpha K] sol = F(t_f) + M Un/dt - (1 - alpha) K Un
! The time derivative follows from
!   U(n+1) = Un + dt ((1 - alpha) Vn + alpha V(n+1))

SUBROUTINE AlphaMethodCoefficients(obj, dt)
  CLASS(SDAlgorithm1_), INTENT(INOUT) :: obj
  !! algorithm object
  REAL(DFP), INTENT(IN) :: dt
  !! time step size

  REAL(DFP) :: alpha

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "AlphaMethodCoefficients()"
  LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  alpha = obj%alpha

#ifdef DEBUG_VER
  isok = (alpha .GT. math%zero) .AND. (alpha .LE. math%one)
  CALL AssertError1(isok, myName, "alpha must satisfy 0 < alpha <= 1")
#endif

  obj%tanmat(1) = math%one / dt
  obj%tanmat(2) = alpha

  obj%rhs_u1(1) = math%one / dt
  obj%rhs_u1(2) = alpha - math%one

  obj%rhs_v1 = math%zero

  obj%dis(1) = math%zero
  obj%dis(2) = math%zero
  obj%dis(3) = math%one

  obj%vel(1) = -math%one / (alpha * dt)
  obj%vel(2) = -(math%one - alpha) / alpha
  obj%vel(3) = math%one / (alpha * dt)

  obj%initialGuess(1) = math%one
  obj%initialGuess(2) = (math%one - alpha) * dt

  obj%forceTime = alpha

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE AlphaMethodCoefficients

!----------------------------------------------------------------------------
!                                                               IsInitiated
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsInitiated
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_IsInitiated()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = obj%isInit

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_IsInitiated

!----------------------------------------------------------------------------
!                                                         SetForceEvaluation
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetForceEvaluation
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetForceEvaluation()"
LOGICAL(LGT) :: isok
#endif

CHARACTER(1) :: aopt

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

! the assignment cuts or pads the option to one character
aopt = option
aopt = UpperCase(aopt)

#ifdef DEBUG_VER
isok = (aopt .EQ. "I") .OR. (aopt .EQ. "E")
CALL AssertError1(isok, myName, &
                  'forceEvaluation must be "interpolate" or "evaluate"')
#endif

obj%forceEvaluation = aopt
obj%isInit = math%no

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetForceEvaluation

!----------------------------------------------------------------------------
!                                                         GetForceEvaluation
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetForceEvaluation
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetForceEvaluation()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = obj%forceEvaluation

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetForceEvaluation

!----------------------------------------------------------------------------
!                                                               GetForceTime
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetForceTime
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetForceTime()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
CALL AssertError1(obj%isInit, myName, &
                  "the object is not initiated, call Initiate(dt)")
#endif

ans = t + obj%forceTime * obj%dt

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetForceTime

!----------------------------------------------------------------------------
!                                                                  MakeZeros
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MakeZeros
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_MakeZeros()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%tanmat_zero = obj%tanmat .APPROXEQ. math%zero
obj%rhs_u1_zero = obj%rhs_u1 .APPROXEQ. math%zero
obj%rhs_v1_zero = obj%rhs_v1 .APPROXEQ. math%zero
obj%rhs_f1_zero = obj%rhs_f1 .APPROXEQ. math%zero
obj%rhs_f2_zero = obj%rhs_f2 .APPROXEQ. math%zero
obj%dis_zero = obj%dis .APPROXEQ. math%zero
obj%vel_zero = obj%vel .APPROXEQ. math%zero
obj%initialGuess_zero = obj%initialGuess .APPROXEQ. math%zero

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_MakeZeros

!----------------------------------------------------------------------------
!                                                                 Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Deallocate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Deallocate()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%name = "ALPH"
obj%isInit = math%no
obj%alpha = math%half
obj%dt = math%zero
obj%forceEvaluation = "I"
obj%forceTime = math%one

obj%tanmat = math%zero
obj%tanmat_zero = math%yes

obj%rhs_u1 = math%zero
obj%rhs_v1 = math%zero
obj%rhs_u1_zero = math%yes
obj%rhs_v1_zero = math%yes

obj%rhs_f1 = math%zero
obj%rhs_f1_zero = math%yes

obj%rhs_f2 = math%zero
obj%rhs_f2_zero = math%yes

obj%dis = math%zero
obj%vel = math%zero
obj%dis_zero = math%yes
obj%vel_zero = math%yes

obj%initialGuess = math%zero
obj%initialGuess_zero = math%yes

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Deallocate

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Display
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Display()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL Display(msg, unitno=unitno)
CALL Display(obj%name, "name: ", unitno=unitno)
CALL Display(obj%isInit, "isInit: ", unitno=unitno)
CALL Display(obj%alpha, "alpha: ", unitno=unitno)
CALL Display(obj%dt, "dt: ", unitno=unitno)
CALL Display(obj%forceEvaluation, "forceEvaluation: ", unitno=unitno)
CALL Display(obj%forceTime, "forceTime: ", unitno=unitno)
CALL Display(obj%tanmat, "tanmat: ", unitno=unitno, advance="NO")
CALL Display(obj%tanmat_zero, "tanmat_zero: ", unitno=unitno)
CALL Display(obj%rhs_u1, "rhs_u1: ", unitno=unitno, advance="NO")
CALL Display(obj%rhs_u1_zero, "rhs_u1_zero: ", unitno=unitno)
CALL Display(obj%rhs_v1, "rhs_v1: ", unitno=unitno, advance="NO")
CALL Display(obj%rhs_v1_zero, "rhs_v1_zero: ", unitno=unitno)
CALL Display(obj%rhs_f1, "rhs_f1: ", unitno=unitno, advance="NO")
CALL Display(obj%rhs_f1_zero, "rhs_f1_zero: ", unitno=unitno)
CALL Display(obj%rhs_f2, "rhs_f2: ", unitno=unitno, advance="NO")
CALL Display(obj%rhs_f2_zero, "rhs_f2_zero: ", unitno=unitno)
CALL Display(obj%dis, "dis: ", unitno=unitno, advance="NO")
CALL Display(obj%dis_zero, "dis_zero: ", unitno=unitno)
CALL Display(obj%vel, "vel: ", unitno=unitno, advance="NO")
CALL Display(obj%vel_zero, "vel_zero: ", unitno=unitno)
CALL Display(obj%initialGuess, "initialGuess: ", unitno=unitno, &
             advance="NO")
CALL Display(obj%initialGuess_zero, "initialGuess_zero: ", unitno=unitno)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Display

!----------------------------------------------------------------------------
!                                                             Include errors
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE Methods

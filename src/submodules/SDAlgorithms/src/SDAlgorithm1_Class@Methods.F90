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
!

SUBMODULE(SDAlgorithm1_Class) Methods
USE ApproxUtility, ONLY: OPERATOR(.APPROXEQ.)
USE Display_Method, ONLY: Display
USE InputUtility, ONLY: Input
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "SDAlgorithm1_Class@Methods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                  Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
CALL e%RaiseError(modName//'::'//myName//' - '// &
                  '[WIP ERROR] :: This routine is under development')
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Initiate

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
!                                                               NewmarkBeta
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_AlphaMethod
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_AlphaMethod()"
#endif

REAL(DFP) :: alpha0, alpha_inv

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%DEALLOCATE()

alpha0 = Input(default=math%half, option=alpha)
alpha_inv = math%one / alpha0

obj%tanmat(1) = math%one
! coeff of M
obj%tanmat(2) = alpha0
! coeff of K

obj%rhs_u1(1) = math%one
obj%rhs_u1(2) = alpha0 - math%one

obj%rhs_v1(1) = math%zero
obj%rhs_v1(2) = math%zero

obj%rhs_f1 = math%one - alpha0
obj%rhs_f2 = alpha0

obj%dis(1:2) = math%zero
obj%dis(3) = math%one

obj%vel(1) = -alpha_inv
! coeff of U_n
obj%vel(2) = -(math%one - alpha0) * alpha_inv
! coeff of V_n
obj%vel(3) = alpha_inv
! coeff of U_n+1

obj%initialGuess(1) = math%one
obj%initialGuess(2) = math%one - alpha0

CALL obj%MakeZeros()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_AlphaMethod

!----------------------------------------------------------------------------
!                                                                   MakeZeros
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

obj%tanmat = 0.0_DFP
obj%tanmat_zero = .TRUE.

obj%rhs_u1 = 0.0_DFP
obj%rhs_v1 = 0.0_DFP

obj%rhs_u1_zero = .TRUE.
obj%rhs_v1_zero = .TRUE.

obj%rhs_f1 = 0.0_DFP
obj%rhs_f1_zero = .TRUE.

obj%rhs_f2 = 0.0_DFP
obj%rhs_f2_zero = .TRUE.

obj%dis = 0.0_DFP
obj%vel = 0.0_DFP

obj%dis_zero = .TRUE.
obj%vel_zero = .TRUE.

obj%initialGuess = 0.0_DFP
obj%initialGuess_zero = .TRUE.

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

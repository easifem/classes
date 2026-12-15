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

SUBMODULE(LinSolverOpt_Class) IOMethods
USE Display_Method, ONLY: Display
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                                     Display
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Display
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Display()"
#endif

LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

isok = PRESENT(msg)
IF (isok) CALL Display(msg, unitNo=unitno)

isok = obj%isInit
IF (.NOT. isok) THEN
  CALL Display(obj%isInit, "isInitiated: ", unitNo=unitno)
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

CALL Display("engine: "//TRIM(obj%engine), unitNo=unitno)
CALL Display(obj%solverName, "solverName: ", unitNo=unitno)
CALL Display(obj%preconditionOption, "preconditionOption: ", unitNo=unitno)
CALL Display(obj%p_name, "p_name: ", unitNo=unitno)
CALL Display(obj%maxIter, "maxIter: ", unitNo=unitno)
CALL Display(obj%convergenceIn, "convergenceIn: ", unitNo=unitno)
CALL Display(obj%convergenceType, "convergenceType: ", unitNo=unitno)
CALL Display(obj%krylovSubspaceSize, "krylovSubspaceSize: ", unitNo=unitno)
CALL Display(obj%bicgstab_ell, "bicgstab_ell: ", unitNo=unitno)
CALL Display(obj%sor_omega, "sor_omega: ", unitNo=unitno)
CALL Display(obj%initx_zeros, "initx_zeros: ", unitNo=unitno)
CALL Display(obj%globalNumRow, "globalNumRow: ", unitNo=unitno)
CALL Display(obj%globalNumColumn, "globalNumColumn: ", unitNo=unitno)
CALL Display(obj%localNumRow, "localNumRow: ", unitNo=unitno)
CALL Display(obj%localNumColumn, "localNumColumn: ", unitNo=unitno)
CALL Display(obj%comm, "comm: ", unitNo=unitno)
CALL Display(obj%myRank, "myRank: ", unitNo=unitno)
CALL Display(obj%numProcs, "numProcs: ", unitNo=unitno)
CALL Display(obj%scale, "scale: ", unitNo=unitno)
CALL Display(obj%atol, "atol: ", unitNo=unitno)
CALL Display(obj%rtol, "rtol: ", unitNo=unitno)
CALL Display(obj%relativeToRHS, "relativeToRHS: ", unitNo=unitno)

! Preconditioner parameters
CALL Display(obj%ilu_lfil, "ilu_lfil: ", unitNo=unitno)
CALL Display(obj%ilu_mbloc, "ilu_mbloc: ", unitNo=unitno)
CALL Display(obj%ilu_fill, "ilu_fill: ", unitNo=unitno)
CALL Display(obj%ilu_droptol, "ilu_droptol: ", unitNo=unitno)
CALL Display(obj%ilu_permtol, "ilu_permtol: ", unitNo=unitno)
CALL Display(obj%ilu_alpha, "ilu_alpha: ", unitNo=unitno)
CALL Display(obj%ssor_omega, "ssor_omega: ", unitNo=unitno)
CALL Display(obj%hybrid_i, "hybrid_i: ", unitNo=unitno)
CALL Display(obj%hybrid_maxiter, "hybrid_maxiter: ", unitNo=unitno)
CALL Display(obj%hybrid_ell, "hybrid_ell: ", unitNo=unitno)
CALL Display(obj%hybrid_restart, "hybrid_restart: ", unitNo=unitno)
CALL Display(obj%hybrid_tol, "hybrid_tol: ", unitNo=unitno)
CALL Display(obj%hybrid_omega, "hybrid_omega: ", unitNo=unitno)
CALL Display(obj%is_m, "is_m: ", unitNo=unitno)
CALL Display(obj%is_alpha, "is_alpha: ", unitNo=unitno)
CALL Display(obj%sainv_drop, "sainv_drop: ", unitNo=unitno)
CALL Display(obj%saamg_unsym, "saamg_unsym: ", unitNo=unitno)
CALL Display(obj%saamg_theta, "saamg_theta: ", unitNo=unitno)
CALL Display(obj%iluc_drop, "iluc_drop: ", unitNo=unitno)
CALL Display(obj%iluc_rate, "iluc_rate: ", unitNo=unitno)
CALL Display(obj%adds, "adds: ", unitNo=unitno)
CALL Display(obj%adds_iter, "adds_iter: ", unitNo=unitno)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Display

!----------------------------------------------------------------------------
!                                                              Include error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE IOMethods

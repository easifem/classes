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

SUBMODULE(QuadratureDataUtility) Methods
#ifdef DEBUG_VER
USE Display_Method, ONLY: ToString
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: LGT
#endif
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "QuadratureDataUtility@Methods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                    GetQuadratureCellValue_
!----------------------------------------------------------------------------

MODULE PROCEDURE GetQuadratureCellValue_
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "GetQuadratureCellValue_()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: ncomp, nelem, iel, ips
REAL(DFP) :: total

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ncomp = SIZE(val, 1)
nelem = SIZE(nips)

#ifdef DEBUG_VER
isok = ALL(SHAPE(ans) .GE. [ncomp, nelem])
CALL AssertError1(isok, myName, &
                  'ans is too small; its size must be at least ('// &
                  ToString(ncomp)//', '//ToString(nelem)//')')

isok = SIZE(val, 3) .GE. nelem .AND. ALL(nips .LE. SIZE(val, 2))
CALL AssertError1(isok, myName, 'val is too small for nips')

IF (PRESENT(weight)) THEN
  isok = SIZE(weight, 2) .GE. nelem .AND. ALL(nips .LE. SIZE(weight, 1))
  CALL AssertError1(isok, myName, 'weight is too small for nips')
END IF
#endif

elemLoop: DO iel = 1, nelem
  ans(1:ncomp, iel) = 0.0_DFP
  IF (nips(iel) .EQ. 0) CYCLE elemLoop

  IF (PRESENT(weight)) THEN
    total = 0.0_DFP
    DO ips = 1, nips(iel)
      total = total + weight(ips, iel)
      ans(1:ncomp, iel) = ans(1:ncomp, iel) + &
                          weight(ips, iel) * val(1:ncomp, ips, iel)
    END DO

  ELSE
    total = REAL(nips(iel), DFP)
    DO ips = 1, nips(iel)
      ans(1:ncomp, iel) = ans(1:ncomp, iel) + val(1:ncomp, ips, iel)
    END DO
  END IF

#ifdef DEBUG_VER
  isok = ABS(total) .GT. 0.0_DFP
  CALL AssertError1(isok, myName, &
                    'the sum of the weights is zero for the local '// &
                    'element '//ToString(iel))
#endif

  ans(1:ncomp, iel) = ans(1:ncomp, iel) / total
END DO elemLoop

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE GetQuadratureCellValue_

!----------------------------------------------------------------------------
!                                                              Include Error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE Methods

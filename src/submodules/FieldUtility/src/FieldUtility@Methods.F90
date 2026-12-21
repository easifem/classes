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

SUBMODULE(FieldUtility) Methods
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "FieldUtility@Methods"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                     VectorFieldSetNodeCoord
!----------------------------------------------------------------------------

MODULE PROCEDURE VectorFieldSetNodeCoord
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VectorFieldSetNodeCoord()"
#endif

REAL(DFP) :: xij(3)
REAL(DFP), ALLOCATABLE :: val(:)
INTEGER(I4B) :: ii, tnodes, tsize, temp(1)

#ifdef DEBUG_VER
LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = obj%IsInitiated()
CALL AssertError1(isok, myName, "obj is not initiated")
#endif

temp = obj%GetSpaceCompo(tPhysicalVars=1)
ALLOCATE (val(temp(1)), source=math%zero)

tnodes = mesh%GetTotalNodes()

DO ii = 1, tnodes
  CALL mesh%GetNodeCoord(globalNode=ii, islocal=math%yes, nodeCoord=xij, &
                         tsize=tsize)

  ! Extra components of val stay zero
  tsize = MIN(tsize, temp(1))
  val(1:tsize) = xij(1:tsize)

  CALL obj%Set(globalNode=ii, islocal=math%yes, VALUE=val)
END DO

DEALLOCATE (val)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE VectorFieldSetNodeCoord

!----------------------------------------------------------------------------
!                                                              Include Error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE Methods

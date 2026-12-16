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

SUBMODULE(RefTetrahedron_Class) Methods
USE GlobalData, ONLY: Tetrahedron4
USE ReferenceTetrahedron_Method, ONLY: RefCoord_Tetrahedron
USE RefTriangle_Class, ONLY: RefTriangle_
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                                RefCoord
!----------------------------------------------------------------------------

MODULE PROCEDURE refelem_RefCoord
CHARACTER(*), PARAMETER :: myName = "refelem_RefCoord()"

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
  & '[START] ')
#endif DEBUG_VER

ans = RefCoord_Tetrahedron( &
      obj%GetRefDomain(baseInterpolation=baseInterpolation, &
                       baseContinuity=baseContinuity))

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
  & '[END] ')
#endif DEBUG_VER

END PROCEDURE refelem_RefCoord

!----------------------------------------------------------------------------
!                                                                 GetName
!----------------------------------------------------------------------------

MODULE PROCEDURE refelem_GetName
ans = Tetrahedron4
END PROCEDURE refelem_GetName

!----------------------------------------------------------------------------
!                                                           GetFacetElements
!----------------------------------------------------------------------------

MODULE PROCEDURE refelem_GetFacetElements
CHARACTER(*), PARAMETER :: myName = "refelem_GetFacetElements()"
INTEGER(I4B), PARAMETER :: tface = 4_I4B
INTEGER(I4B) :: ii

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
  & '[START] ')
#endif DEBUG_VER

ALLOCATE (ans(tface))

DO ii = 1, tface
  ALLOCATE (RefTriangle_ :: ans(ii)%ptr)
END DO

CALL obj%InitiateFacetElements(ans)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
  & '[END] ')
#endif DEBUG_VER
END PROCEDURE refelem_GetFacetElements

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE Methods

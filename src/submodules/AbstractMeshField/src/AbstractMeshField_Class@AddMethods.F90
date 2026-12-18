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

SUBMODULE(AbstractMeshField_Class) AddMethods
USE FEVariable_Method, ONLY: FEVariable_Size => Size
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "AbstractMeshField_Class@AddMethods"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                             MasterAdd
!----------------------------------------------------------------------------

SUBROUTINE MasterAdd(val, indxVal, add_val, indx, scale)
  REAL(DFP), INTENT(INOUT) :: val(:)
  INTEGER(I4B), INTENT(IN) :: indxVal(:)
  REAL(DFP), INTENT(IN) :: add_val(:)
  INTEGER(I4B), INTENT(IN) :: indx
  REAL(DFP), INTENT(IN) :: scale

  INTEGER(I4B) :: ii

  ! the block of the element keeps its place and size
  DO ii = indxVal(indx), indxVal(indx + 1) - 1
    val(ii) = val(ii) + scale * add_val(ii - indxVal(indx) + 1)
  END DO

END SUBROUTINE MasterAdd

!----------------------------------------------------------------------------
!                                                                       Add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Add1()"
#endif

INTEGER(I4B) :: iel, tsize
#ifdef DEBUG_VER
LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

iel = ElementIndex(obj, globalElement, islocal)

tsize = FEVariable_Size(fevar)

#ifdef DEBUG_VER
isok = tsize .EQ. obj%indxVal(iel + 1) - obj%indxVal(iel)
IF (.NOT. isok) THEN
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    '[ARG ERROR] :: the size of fevar should be the '// &
                    'size of the block of the element.')
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

CALL MasterAdd(val=obj%val, indxVal=obj%indxVal, add_val=fevar%val, &
               scale=scale, indx=iel)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Add1

!----------------------------------------------------------------------------
!                                                                        Add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Add2()"
#endif

INTEGER(I4B) :: iel

#ifdef DEBUG_VER
LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
DO iel = 1, obj%tSize
  isok = FEVariable_Size(fevar) .EQ. obj%indxVal(iel + 1) - obj%indxVal(iel)
  IF (.NOT. isok) THEN
    CALL e%RaiseError(modName//'::'//myName//' - '// &
                      '[ARG ERROR] :: the size of fevar should be the '// &
                      'size of the block of each element.')
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
    RETURN
  END IF
END DO
#endif

DO iel = 1, obj%tSize
  CALL MasterAdd(val=obj%val, indxVal=obj%indxVal, add_val=fevar%val, &
                 scale=scale, indx=iel)
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_Add2

!----------------------------------------------------------------------------
!                                                               Include Error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

!----------------------------------------------------------------------------
!                                                                ElementIndex
!----------------------------------------------------------------------------

#include "./include/ElementIndex.F90"

END SUBMODULE AddMethods

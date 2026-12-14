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
!

SUBMODULE(Tree3R_Class) ConstructorMethods
#ifdef DEBUG_VER
USE ExceptionHandler_Class, ONLY: e
#endif
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "Tree3R_Class"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Deallocate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Deallocate()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%n = 0
obj%leftCoeff = 0.0_DFP
obj%rightCoeff = 0.0_DFP

! obj%right is never owned: it points into the left subtree or to the
! borrowed lastRight, so only nullify it
obj%right => NULL()

! free the left child only if this node allocated it; a borrowed
! lastLeft is only nullified
IF (obj%isLeftOwned) THEN
  IF (ASSOCIATED(obj%left)) THEN
    CALL obj%left%DEALLOCATE()
    DEALLOCATE (obj%left)
  END IF
END IF
obj%left => NULL()
obj%isLeftOwned = .FALSE.

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Deallocate

!----------------------------------------------------------------------------
!                                                                     Final
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Final
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Final()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%DEALLOCATE()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Final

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

IF (obj%isInitiated()) THEN
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

obj%n = n
obj%leftCoeff = leftCoeff(n - 1)
obj%rightCoeff = rightCoeff(n - 1)

IF (n .EQ. 1) THEN
  obj%left => lastLeft
  obj%right => lastRight
ELSE
  ! the node owns its left child, the node of term n-1
  ALLOCATE (Tree3R_ :: obj%left)
  obj%isLeftOwned = .TRUE.
  CALL obj%left%Initiate(n=n - 1, leftCoeff=leftCoeff(0:n - 2), &
                         rightCoeff=rightCoeff(0:n - 2), &
                         lastLeft=lastLeft, lastRight=lastRight)

  ! the right child is the node of term n-2; it is not owned
  obj%right => obj%left%left
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Initiate

!----------------------------------------------------------------------------
!                                                               isInitiated
!----------------------------------------------------------------------------

! obj_isInitiated is elemental (pure), so it cannot raise debug messages.

MODULE PROCEDURE obj_isInitiated
ans = ASSOCIATED(obj%left) .OR. ASSOCIATED(obj%right)
END PROCEDURE obj_isInitiated

END SUBMODULE ConstructorMethods

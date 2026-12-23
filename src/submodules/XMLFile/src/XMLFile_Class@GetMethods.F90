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

SUBMODULE(XMLFile_Class) GetMethods
USE BaseMethod
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                                 setNewStat
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsNew
  ans = obj%newstat
END PROCEDURE obj_IsNew

!----------------------------------------------------------------------------
!                                                               isOverWrite
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsOverwrite
  ans = obj%overwriteStat
END PROCEDURE obj_IsOverwrite

!----------------------------------------------------------------------------
!                                                               isFormatted
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsFormatted
  ans = .TRUE.
END PROCEDURE obj_IsFormatted

END SUBMODULE GetMethods
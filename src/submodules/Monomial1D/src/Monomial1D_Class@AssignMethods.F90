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

SUBMODULE(Monomial1D_Class) AssignMethods
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE func_AssignObjObj
  obj%degree=obj2%degree
  obj%varname=obj2%varname
  obj%uid=obj2%uid
END PROCEDURE func_AssignObjObj

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE func_AssignObjVecObjVec
CLASS(Monomial1D_), ALLOCATABLE :: temp(:)

! Do not write obj = obj2 here, it resolves to this procedure.
! The copy is made before obj is freed, because obj2 can be a part of obj.
ALLOCATE (temp(SIZE(obj2)), source=obj2)
! Free obj explicitly: when obj and obj2 have different dynamic types,
! gfortran 16 frees obj in MOVE_ALLOC with the type of temp and crashes.
IF (ALLOCATED(obj)) DEALLOCATE (obj)
CALL MOVE_ALLOC(from=temp, to=obj)
END PROCEDURE func_AssignObjVecObjVec

END SUBMODULE AssignMethods

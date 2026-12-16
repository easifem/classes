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

! The procedures of this submodule are pure, so they cannot raise the
! [START] and [END] debug messages.

SUBMODULE(Monomial2D_Class) AssignMethods
USE GlobalData, ONLY: LGT
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                              AssignObjObj
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_AssignObjObj
obj%n1 = obj2%n1
obj%n2 = obj2%n2
obj%uid = obj2%uid
obj%varname(1) = obj2%varname(1)
obj%varname(2) = obj2%varname(2)
END PROCEDURE obj_AssignObjObj

!----------------------------------------------------------------------------
!                                                        AssignObjVecObjVec
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_AssignObjVecObjVec
INTEGER(I4B) :: n2, ii
LOGICAL(LGT) :: isok

n2 = SIZE(obj2)

IF (ALLOCATED(obj)) THEN
  isok = (SIZE(obj) .EQ. n2) .AND. SAME_TYPE_AS(obj, obj2)
  IF (.NOT. isok) DEALLOCATE (obj)
END IF

IF (.NOT. ALLOCATED(obj)) ALLOCATE (obj(n2), MOLD=obj2)

DO ii = 1, n2
  obj(ii) = obj2(ii)
END DO
END PROCEDURE obj_AssignObjVecObjVec

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE AssignMethods

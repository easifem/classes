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

SUBMODULE(GmshPoint_Class) GmshMethods
USE ExceptionHandler_Class, ONLY: e
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "GmshPoint_Class@GmshMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                            CreateGmshModel
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_CreateGmshModel
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_CreateGmshModel()"
#endif

LOGICAL(LGT) :: isok
INTEGER(I4B) :: tag

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

isok = obj%indx .NE. math%zero_i
IF (isok) THEN
  ! Gmsh returns the tag, which is obj%indx
  tag = gmsh%model%geo%AddPoint( &
        x=obj%x, y=obj%y, z=obj%z, meshSize=obj%meshSize, tag=obj%indx)
ELSE
  obj%indx = gmsh%model%geo%AddPoint( &
             x=obj%x, y=obj%y, z=obj%z, meshSize=obj%meshSize)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_CreateGmshModel

END SUBMODULE GmshMethods

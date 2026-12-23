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

SUBMODULE(GnuPlot_Class) MultiPlotMethods
USE InputUtility, ONLY: Input

IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                                multiplot
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_multiplot
CHARACTER(*), PARAMETER :: myName = "obj_multiplot"
IF (obj%opts%showAnimation) THEN
  CALL e%RaiseError(modName//'::'//myName//' - '// &
    & '[ERROR] :: animation is not supported in multiplot mode')
END IF

obj%opts%multiplotDims(1) = dims(1)
obj%opts%multiplotDims(2) = dims(2)

obj%opts%style%shareX = Input(default=.FALSE., option=shareX)
obj%opts%style%shareY = Input(default=.FALSE., option=shareY)

obj%opts%setMultiplot = .TRUE.
obj%opts%multiplotIndex = 1

CALL obj%Initiate()

END PROCEDURE obj_multiplot

END SUBMODULE MultiPlotMethods

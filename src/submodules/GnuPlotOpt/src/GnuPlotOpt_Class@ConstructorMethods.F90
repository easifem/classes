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

SUBMODULE(GnuPlotOpt_Class) ConstructorMethods
USE BaseMethod, ONLY: Display
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                                 Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%DEALLOCATE()

obj%filename = TRIM(defaultOpt%filename)
obj%commandline = TRIM(defaultOpt%commandLine)

obj%isInitiated = .TRUE.

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Initiate

!----------------------------------------------------------------------------
!                                                                 Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Deallocate
CALL Help_ResetPlotOpts(obj%plotOpts)
CALL Help_ResetSplotOpts(obj%splotOpts)

obj%isInitiated = .FALSE.
obj%runAfterWrite = .TRUE.
obj%pauseAfterDraw = .FALSE.

CALL Help_ResetLabel(obj%title)
CALL Help_ResetAxis(obj%xaxis)
CALL Help_ResetAxis(obj%yaxis)
CALL Help_ResetAxis(obj%zaxis)
CALL Help_ResetAxis(obj%x2axis)
CALL Help_ResetAxis(obj%y2axis)
CALL Help_ResetAxis(obj%cbAxis)

obj%filename = ""
obj%output = ""
obj%commandline = ""

IF (ALLOCATED(obj%options)) DEALLOCATE (obj%options)
IF (ALLOCATED(obj%scripts)) DEALLOCATE (obj%scripts)

obj%useDefaultTerm = .TRUE.
obj%termType = TRIM(defaultOpt%termType)
obj%termFont = TRIM(defaultOpt%termFont)
obj%termFontSize = defaultOpt%termFontSize
obj%termSize = defaultOpt%termSize

obj%showAnimation = .FALSE.
obj%frameIndex = 0
obj%pauseSeconds = 0.0_DFP

obj%setMultiplot = .FALSE.
obj%multiplotDims = 0
obj%multiplotIndex = 0

obj%useDefaultPreset = .TRUE.
END PROCEDURE obj_Deallocate

!----------------------------------------------------------------------------
!                                                          Help_ResetPlotOpts
!----------------------------------------------------------------------------

! INTENT(OUT) frees the memory and sets the defaults of the type
SUBROUTINE Help_ResetPlotOpts(obj)
  TYPE(GnuPlotPlotOpts_), INTENT(OUT) :: obj
  obj%scaleData = .FALSE.
END SUBROUTINE Help_ResetPlotOpts

!----------------------------------------------------------------------------
!                                                         Help_ResetSplotOpts
!----------------------------------------------------------------------------

! INTENT(OUT) frees the memory and sets the defaults of the type
SUBROUTINE Help_ResetSplotOpts(obj)
  TYPE(GnuPlotSplotOpts_), INTENT(OUT) :: obj
  obj%fill = .FALSE.
END SUBROUTINE Help_ResetSplotOpts

!----------------------------------------------------------------------------
!                                                             Help_ResetLabel
!----------------------------------------------------------------------------

! INTENT(OUT) frees the memory and sets the defaults of the type
SUBROUTINE Help_ResetLabel(obj)
  TYPE(GnuPlotLabel_), INTENT(OUT) :: obj
  obj%isConfigured = .FALSE.
END SUBROUTINE Help_ResetLabel

!----------------------------------------------------------------------------
!                                                              Help_ResetAxis
!----------------------------------------------------------------------------

! INTENT(OUT) frees the memory and sets the defaults of the type
SUBROUTINE Help_ResetAxis(obj)
  TYPE(GnuPlotAxis_), INTENT(OUT) :: obj
  obj%label%isConfigured = .FALSE.
END SUBROUTINE Help_ResetAxis

!----------------------------------------------------------------------------
!                                                                 Finalize
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Finalize
CALL obj%DEALLOCATE()
END PROCEDURE obj_Finalize

!----------------------------------------------------------------------------
!                                                                 Display
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Display
CALL Display("GnuPlotOpt_Class", msg, unitno)
END PROCEDURE obj_Display

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE ConstructorMethods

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
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: ToString
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "GnuPlotOpt_Class"
#endif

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
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Deallocate()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL Help_ResetPlotOpts(obj%plotOpts)
CALL Help_ResetSplotOpts(obj%splotOpts)
CALL Help_ResetStyle(obj%style)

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

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Deallocate

!----------------------------------------------------------------------------
!                                                          Help_ResetPlotOpts
!----------------------------------------------------------------------------

! INTENT(OUT) frees the memory and sets the defaults of the type
SUBROUTINE Help_ResetPlotOpts(obj)
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "Help_ResetPlotOpts()"
#endif
  TYPE(GnuPlotPlotOpts_), INTENT(OUT) :: obj

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  obj%scaleData = .FALSE.

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE Help_ResetPlotOpts

!----------------------------------------------------------------------------
!                                                         Help_ResetSplotOpts
!----------------------------------------------------------------------------

! INTENT(OUT) frees the memory and sets the defaults of the type
SUBROUTINE Help_ResetSplotOpts(obj)
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "Help_ResetSplotOpts()"
#endif
  TYPE(GnuPlotSplotOpts_), INTENT(OUT) :: obj

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  obj%fill = .FALSE.

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE Help_ResetSplotOpts

!----------------------------------------------------------------------------
!                                                             Help_ResetStyle
!----------------------------------------------------------------------------

! INTENT(OUT) frees the memory and sets the defaults of the type, which
! are the values of the preset "default"
SUBROUTINE Help_ResetStyle(obj)
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "Help_ResetStyle()"
#endif
  TYPE(GnuPlotStyle_), INTENT(OUT) :: obj

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  obj%name = "default"
  obj%fontName = TRIM(defaultOpt%styleFont)
  obj%legendPosition = TRIM(defaultOpt%legendPosition)
  obj%panelLabelPosition = TRIM(defaultOpt%panelLabelPosition)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE Help_ResetStyle

!----------------------------------------------------------------------------
!                                                             Help_ResetLabel
!----------------------------------------------------------------------------

! INTENT(OUT) frees the memory and sets the defaults of the type
SUBROUTINE Help_ResetLabel(obj)
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "Help_ResetLabel()"
#endif
  TYPE(GnuPlotLabel_), INTENT(OUT) :: obj

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  obj%isConfigured = .FALSE.

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE Help_ResetLabel

!----------------------------------------------------------------------------
!                                                              Help_ResetAxis
!----------------------------------------------------------------------------

! INTENT(OUT) frees the memory and sets the defaults of the type
SUBROUTINE Help_ResetAxis(obj)
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "Help_ResetAxis()"
#endif
  TYPE(GnuPlotAxis_), INTENT(OUT) :: obj

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  obj%label%isConfigured = .FALSE.

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE Help_ResetAxis

!----------------------------------------------------------------------------
!                                                                 Finalize
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Finalize
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Finalize()"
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
END PROCEDURE obj_Finalize

!----------------------------------------------------------------------------
!                                                                 Display
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Display
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Display()"
#endif

LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL Display("GnuPlotOpt_Class", msg//" ", unitno)

CALL Display(obj%isInitiated, "isInitiated: ", unitno)
CALL Help_DisplayLine("filename", obj%filename%chars(), unitno)
CALL Help_DisplayLine("output", obj%output%chars(), unitno)
CALL Help_DisplayLine("commandline", obj%commandline%chars(), unitno)
CALL Display(obj%runAfterWrite, "runAfterWrite: ", unitno)
CALL Display(obj%pauseAfterDraw, "pauseAfterDraw: ", unitno)
CALL Display(obj%useDefaultPreset, "useDefaultPreset: ", unitno)

isok = obj%style%isActive
IF (isok) THEN
  IF (obj%style%name%LEN() .EQ. 0) THEN
    CALL Help_DisplayLine("preset", "default", unitno)
  ELSE
    CALL Help_DisplayLine("preset", obj%style%name%chars(), unitno)
  END IF
  CALL Display(obj%style%isColorMap, "isColorMap: ", unitno)
  CALL Display(obj%style%width, "width (cm): ", unitno)
  CALL Display(obj%style%panelHeight, "panelHeight (cm): ", unitno)
END IF

CALL Display(obj%useDefaultTerm, "useDefaultTerm: ", unitno)
isok = .NOT. obj%useDefaultTerm
IF (isok) THEN
  CALL Help_DisplayLine("termType", obj%termType%chars(), unitno)
  CALL Help_DisplayLine("termSize", TOSTRING(obj%termSize(1))//", "// &
                        TOSTRING(obj%termSize(2)), unitno)
  CALL Help_DisplayLine("termFont", obj%termFont%chars(), unitno)
  CALL Help_DisplayLine("termFontSize", TOSTRING(obj%termFontSize), &
                        unitno)
END IF

isok = ALLOCATED(obj%options)
IF (isok) CALL Help_DisplayStrings("options", obj%options, unitno)

isok = ALLOCATED(obj%scripts)
IF (isok) CALL Help_DisplayStrings("scripts", obj%scripts, unitno)

CALL Help_DisplayLabel("title", obj%title, unitno)
CALL Help_DisplayAxis("x", obj%xaxis, unitno)
CALL Help_DisplayAxis("x2", obj%x2axis, unitno)
CALL Help_DisplayAxis("y", obj%yaxis, unitno)
CALL Help_DisplayAxis("y2", obj%y2axis, unitno)
CALL Help_DisplayAxis("z", obj%zaxis, unitno)
CALL Help_DisplayAxis("cb", obj%cbAxis, unitno)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Display

!----------------------------------------------------------------------------
!                                                            Help_DisplayLine
!----------------------------------------------------------------------------

! Writes one line: name, colon, value
SUBROUTINE Help_DisplayLine(name, val, unitno)
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "Help_DisplayLine()"
#endif
  CHARACTER(*), INTENT(IN) :: name
  CHARACTER(*), INTENT(IN) :: val
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  CALL Display(name//": "//val, unitno)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE Help_DisplayLine

!----------------------------------------------------------------------------
!                                                         Help_DisplayStrings
!----------------------------------------------------------------------------

! Writes one line for each string
SUBROUTINE Help_DisplayStrings(name, vals, unitno)
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "Help_DisplayStrings()"
#endif
  CHARACTER(*), INTENT(IN) :: name
  TYPE(String), INTENT(IN) :: vals(:)
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno

  INTEGER(I4B) :: ii

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  DO ii = 1, SIZE(vals)
    CALL Help_DisplayLine(name//"("//TOSTRING(ii)//")", &
                          vals(ii)%chars(), unitno)
  END DO

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE Help_DisplayStrings

!----------------------------------------------------------------------------
!                                                           Help_DisplayLabel
!----------------------------------------------------------------------------

! Writes the text of a label, if it is configured
SUBROUTINE Help_DisplayLabel(name, label, unitno)
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "Help_DisplayLabel()"
#endif
  CHARACTER(*), INTENT(IN) :: name
  TYPE(GnuPlotLabel_), INTENT(IN) :: label
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno

  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  isok = label%isConfigured .AND. ALLOCATED(label%text)
  IF (isok) CALL Help_DisplayLine(name, label%text, unitno)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE Help_DisplayLabel

!----------------------------------------------------------------------------
!                                                            Help_DisplayAxis
!----------------------------------------------------------------------------

! Writes the label, scale and limits of an axis, if they are configured
SUBROUTINE Help_DisplayAxis(name, axis, unitno)
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "Help_DisplayAxis()"
#endif
  CHARACTER(*), INTENT(IN) :: name
  TYPE(GnuPlotAxis_), INTENT(IN) :: axis
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  CALL Help_DisplayLabel(name//" label", axis%label, unitno)

  IF (.NOT. axis%tick%isConfigured) THEN
#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
    RETURN
  END IF

  SELECT CASE (axis%tick%plotscale)
  CASE (1)
    CALL Help_DisplayLine(name//" scale", "auto", unitno)
  CASE (2)
    CALL Help_DisplayLine(name//" scale", "log, base "// &
                          TOSTRING(axis%tick%logBase), unitno)
  CASE DEFAULT
    CALL Help_DisplayLine(name//" scale", "linear", unitno)
  END SELECT

  ! lims is undefined when hasLims is false
  IF (axis%tick%hasLims) THEN
    CALL Help_DisplayLine(name//" limits", &
                          TOSTRING(axis%tick%lims(1))//", "// &
                          TOSTRING(axis%tick%lims(2)), unitno)
  END IF

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE Help_DisplayAxis

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE ConstructorMethods

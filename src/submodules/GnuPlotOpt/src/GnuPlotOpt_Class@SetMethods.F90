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

SUBMODULE(GnuPlotOpt_Class) SetMethods
USE InputUtility, ONLY: Input
USE String_Class, ONLY: Reallocate
USE String_Class, ONLY: StrJoin
USE StringUtility, ONLY: LowerCase
USE StringUtility, ONLY: UpperCase
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "GnuPlotOpt_Class"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                           set_filename
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetFilename
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetFilename()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%filename = TRIM(name)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetFilename

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetOutput
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetOutput()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%output = TRIM(name)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetOutput

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetCommandline
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetCommandline()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (LEN_TRIM(chars) .EQ. 0) THEN
  obj%commandline = ""
  obj%runAfterWrite = .FALSE.
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

obj%commandline = TRIM(chars)
obj%runAfterWrite = .TRUE.

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetCommandline

!----------------------------------------------------------------------------
!                                                                set_options
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetOptions
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetOptions()"
#endif

#ifdef DEBUG_VER
LOGICAL(LGT) :: isok
#endif
TYPE(String) :: tmpStr
LOGICAL(LGT) :: reset0, overwrite0
TYPE(string), ALLOCATABLE :: tmpTokens(:)
INTEGER(I4B) :: tsize, ii, maxIndex, currentSize

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (optionStr%LEN() .EQ. 0) THEN
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

reset0 = Input(default=.TRUE., option=reset)
overwrite0 = PRESENT(index)

IF (overwrite0) reset0 = .FALSE.

IF (reset0) THEN
  CALL optionStr%Split(tokens=obj%options, sep=";")
ELSE
  IF (overwrite0) THEN
    maxIndex = MAXVAL(index)
    currentSize = 0
    IF (ALLOCATED(obj%options)) currentSize = SIZE(obj%options)
    IF (maxIndex .GT. currentSize) THEN
      ALLOCATE (tmpTokens(currentSize))
      DO ii = 1, currentSize
        tmpTokens(ii) = obj%options(ii)
      END DO
      CALL Reallocate(obj%options, maxIndex)
      DO ii = 1, currentSize
        obj%options(ii) = tmpTokens(ii)
      END DO
      DEALLOCATE (tmpTokens)
    END IF

    CALL optionStr%Split(tokens=tmpTokens, sep=";")
    tsize = SIZE(tmpTokens)

#ifdef DEBUG_VER
    isok = SIZE(INDEX) .GE. tsize
    CALL AssertError1(isok, myName, &
                      "SIZE(index) is less than the number of options")
#endif

    tsize = MIN(tsize, SIZE(INDEX))
    DO ii = 1, tsize
      obj%options(INDEX(ii)) = tmpTokens(ii)
    END DO
  ELSE
    tmpStr = ""
    IF (ALLOCATED(obj%options)) tmpStr = StrJoin(obj%options, sep=";")
    tmpStr = tmpStr//";"//optionStr
    CALL tmpStr%Split(tokens=obj%options, sep=";")
  END IF
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetOptions

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetScripts
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetScripts()"
#endif

TYPE(String) :: tmpStr
LOGICAL(LGT) :: reset0

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (scriptStr%LEN() .EQ. 0) THEN
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

reset0 = Input(default=.TRUE., option=reset)

IF (reset0) THEN
  CALL scriptstr%Split(tokens=obj%scripts, sep=";")
ELSE
  tmpStr = ""
  IF (ALLOCATED(obj%scripts)) tmpStr = StrJoin(obj%scripts, sep=";")
  tmpStr = tmpStr//";"//scriptStr
  CALL tmpStr%Split(tokens=obj%scripts, sep=";")
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetScripts

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetTerm
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetTerm()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%useDefaultTerm = .FALSE.

obj%termType = Input(default=TRIM(defaultOpt%termType), option=termType)
obj%termSize = Input(default=defaultOpt%termSize, option=termSize)
obj%termFont = Input(default=defaultOpt%termFont, option=termFont)
obj%termFontSize = Input(default=defaultOpt%termFontSize, &
                         option=termFontSize)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetTerm

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetXLim
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetXLim()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%xaxis%tick%isConfigured = .TRUE.
obj%xaxis%tick%hasLims = .TRUE.
obj%xaxis%tick%lims = lims

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetXLim

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetX2Lim
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetX2Lim()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%x2axis%tick%isConfigured = .TRUE.
obj%x2axis%tick%hasLims = .TRUE.
obj%x2axis%tick%lims = lims

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetX2Lim

!----------------------------------------------------------------------------
!                                                                   set_ylim
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetYLim
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetYLim()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%yaxis%tick%isConfigured = .TRUE.
obj%yaxis%tick%hasLims = .TRUE.
obj%yaxis%tick%lims = lims

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetYLim

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetY2Lim
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetY2Lim()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%y2axis%tick%isConfigured = .TRUE.
obj%y2axis%tick%hasLims = .TRUE.
obj%y2axis%tick%lims = lims

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetY2Lim

!----------------------------------------------------------------------------
!                                                                   set_zlim
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetZLim
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetZLim()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%zaxis%tick%isConfigured = .TRUE.
obj%zaxis%tick%hasLims = .TRUE.
obj%zaxis%tick%lims = lims

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetZLim

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetCBLim
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetCBLim()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%cbAxis%tick%isConfigured = .TRUE.
obj%cbAxis%tick%hasLims = .TRUE.
obj%cbAxis%tick%lims = lims

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetCBLim

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetAxisLim
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetAxisLim()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

SELECT CASE (UpperCase(direction))
CASE ("X")
  CALL obj%SetXLim(lims)
CASE ("X2")
  CALL obj%SetX2Lim(lims)
CASE ("Y")
  CALL obj%SetYLim(lims)
CASE ("Y2")
  CALL obj%SetY2Lim(lims)
CASE ("Z")
  CALL obj%SetZLim(lims)
CASE ("CB")
  CALL obj%SetCBLim(lims)
CASE DEFAULT
#ifdef DEBUG_VER
  CALL e%RaiseWarning(modName//'::'//myName//' - '// &
                      '[INTERNAL ERROR] :: unknown direction for limits')
#endif
END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetAxisLim

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetXScale
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetXScale()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL Help_SetPlotScale(obj%xaxis%tick, scaleChar, logBase)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetXScale

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetX2Scale
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetX2Scale()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL Help_SetPlotScale(obj%x2axis%tick, scaleChar, logBase)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetX2Scale

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetYScale
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetYScale()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL Help_SetPlotScale(obj%yaxis%tick, scaleChar, logBase)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetYScale

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetY2Scale
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetY2Scale()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL Help_SetPlotScale(obj%y2axis%tick, scaleChar, logBase)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetY2Scale

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetZScale
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetZScale()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL Help_SetPlotScale(obj%zaxis%tick, scaleChar, logBase)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetZScale

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetCBScale
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetCBScale()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL Help_SetPlotScale(obj%cbAxis%tick, scaleChar, logBase)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetCBScale

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetPlotScale
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetPlotScale()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

SELECT CASE (UpperCase(direction))
CASE ("X")
  CALL obj%SetXScale(scaleChar, logBase)
CASE ("X2")
  CALL obj%SetX2Scale(scaleChar, logBase)
CASE ("Y")
  CALL obj%SetYScale(scaleChar, logBase)
CASE ("Y2")
  CALL obj%SetY2Scale(scaleChar, logBase)
CASE ("Z")
  CALL obj%SetZScale(scaleChar, logBase)
CASE ("CB")
  CALL obj%SetCBScale(scaleChar, logBase)
CASE DEFAULT
#ifdef DEBUG_VER
  CALL e%RaiseWarning(modName//'::'//myName//' - '// &
                      '[INTERNAL ERROR] :: unknown direction for plot scale')
#endif
END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetPlotScale

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE Help_SetPlotScale(obj, scaleChar, logBase)
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "Help_SetPlotScale()"
#endif
  TYPE(GnuPlotTick_), INTENT(INOUT) :: obj
  CHARACTER(*), INTENT(IN) :: scaleChar
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: logBase

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  SELECT CASE (UpperCase(scaleChar))
  CASE ("AUTO", "A")
    obj%isConfigured = .TRUE.
    obj%plotscale = 1_I4B
  CASE ("LOG", "L")
    obj%isConfigured = .TRUE.
    obj%plotscale = 2_I4B
    obj%logBase = Input(default=10_I4B, option=logBase)
  CASE DEFAULT
    obj%plotscale = 0_I4B  ! no scale
  END SELECT

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE Help_SetPlotScale

!----------------------------------------------------------------------------
!                                                             set_plottitle
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetTitle
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetTitle()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL Help_SetLabel(obj%title, title, color, fontSize, fontName, rotate)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetTitle

!----------------------------------------------------------------------------
!                                                                 set_xlabel
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetXLabel
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetXLabel()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL Help_SetLabel(obj%xaxis%label, label, color, fontSize, fontName, rotate)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetXLabel

!----------------------------------------------------------------------------
!                                                                set_x2label
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetX2Label
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetX2Label()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL Help_SetLabel(obj%x2axis%label, label, color, fontSize, fontName, rotate)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetX2Label

!----------------------------------------------------------------------------
!                                                                 set_ylabel
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetYLabel
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetYLabel()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL Help_SetLabel(obj%yaxis%label, label, color, fontSize, fontName, rotate)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetYLabel

!----------------------------------------------------------------------------
!                                                                set_y2label
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetY2Label
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetY2Label()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL Help_SetLabel(obj%y2axis%label, label, color, fontSize, fontName, rotate)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetY2Label

!----------------------------------------------------------------------------
!                                                                 set_zlabel
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetZLabel
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetZLabel()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL Help_SetLabel(obj%zaxis%label, label, color, fontSize, fontName, rotate)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetZLabel

!----------------------------------------------------------------------------
!                                                                 set_zlabel
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetCBLabel
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetCBLabel()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL Help_SetLabel(obj%cbAxis%label, label, color, fontSize, &
                   fontName, rotate)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetCBLabel

!----------------------------------------------------------------------------
!                                                                 set_label
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetAxisLabel
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetAxisLabel()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

SELECT CASE (UpperCase(direction))
CASE ("X")
  CALL obj%SetXLabel(label, color, fontSize, fontName, rotate)
CASE ("X2")
  CALL obj%SetX2Label(label, color, fontSize, fontName, rotate)
CASE ("Y")
  CALL obj%SetYLabel(label, color, fontSize, fontName, rotate)
CASE ("Y2")
  CALL obj%SetY2Label(label, color, fontSize, fontName, rotate)
CASE ("Z")
  CALL obj%SetZLabel(label, color, fontSize, fontName, rotate)
CASE ("CB")
  CALL obj%SetCBLabel(label, color, fontSize, fontName, rotate)
CASE DEFAULT
#ifdef DEBUG_VER
  CALL e%RaiseWarning(modName//'::'//myName//' - '// &
                      '[INTERNAL ERROR] :: unknown direction for label')
#endif
END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetAxisLabel

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE Help_SetLabel(obj, label, color, fontSize, fontName, rotate)
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "Help_SetLabel()"
#endif
  TYPE(GnuPlotLabel_), INTENT(INOUT) :: obj
  CHARACTER(*), INTENT(IN) :: label
  CHARACTER(*), OPTIONAL, INTENT(IN) :: color
  CHARACTER(*), OPTIONAL, INTENT(IN) :: fontName
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: fontSize
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: rotate

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  IF (LEN_TRIM(label) .EQ. 0) THEN
#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
    RETURN
  END IF

  obj%isConfigured = .TRUE.
  obj%text = TRIM(label)

  IF (PRESENT(color)) obj%color = color

  IF (PRESENT(fontName)) THEN
    obj%fontname = fontName
  ELSE
    IF (.NOT. ALLOCATED(obj%fontname)) THEN
      obj%fontname = ''
    END IF
  END IF

  IF (PRESENT(fontSize)) obj%fontsize = fontSize

  IF (PRESENT(rotate)) obj%rotate = rotate

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE Help_SetLabel

!----------------------------------------------------------------------------
!                                                       reset_to_defaults
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Reset
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Reset()"
#endif

LOGICAL(LGT) :: isInitiated

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

! Initiate sets all defaults, and also isInitiated
isInitiated = obj%isInitiated
CALL obj%Initiate()
obj%isInitiated = isInitiated

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Reset

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetUseDefaultPreset
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetUseDefaultPreset()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%useDefaultPreset = abool

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetUseDefaultPreset

!----------------------------------------------------------------------------
!                                                                  SetPreset
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetPreset
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetPreset()"
#endif
TYPE(GnuPlotStyle_) :: style
CHARACTER(:), ALLOCATABLE :: name0
REAL(DFP) :: width
LOGICAL(LGT) :: isColorMap

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

name0 = LowerCase(TRIM(ADJUSTL(name)))

SELECT CASE (name0)
CASE ("none")
  IF (obj%style%isColorMap) obj%splotOpts%paletteName = ""
  ! style has the default values of GnuPlotStyle_. Its strings stay
  ! empty, because gfortran does not free them at the end of the routine.
  obj%style = style
  obj%style%isActive = .FALSE.
  obj%style%isAuto = .FALSE.
  obj%style%name = name0
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
CASE ("default", "paper_graph_1", "paper_cmap_1")
  width = 9.0_DFP
CASE ("paper_graph_2", "paper_cmap_2")
  width = 14.0_DFP
CASE ("paper_graph_3", "paper_cmap_3")
  width = 19.0_DFP
CASE DEFAULT
#ifdef DEBUG_VER
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    '[INTERNAL ERROR] :: unknown preset '//name0)
#endif
  RETURN
END SELECT

isColorMap = INDEX(name0, "paper_cmap") .EQ. 1
IF (isColorMap) THEN
  obj%splotOpts%paletteName = "lapaz"
ELSE IF (obj%style%isColorMap) THEN
  obj%splotOpts%paletteName = ""
END IF

! style has the default values of GnuPlotStyle_: the values of
! paper_graph_1, with the curve colours of Okabe and Ito.
obj%style = style
obj%style%width = width
obj%style%isActive = .TRUE.
obj%style%isAuto = name0 .EQ. "default"
obj%style%isColorMap = isColorMap
obj%style%majorGrid = .NOT. isColorMap
obj%style%minorGrid = .NOT. isColorMap
obj%style%name = name0
obj%style%fontName = TRIM(defaultOpt%styleFont)
obj%style%legendPosition = TRIM(defaultOpt%legendPosition)
obj%style%panelLabelPosition = TRIM(defaultOpt%panelLabelPosition)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetPreset

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE SetMethods

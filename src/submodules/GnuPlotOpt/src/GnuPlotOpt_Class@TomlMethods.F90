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

SUBMODULE(GnuPlotOpt_Class) TomlMethods
USE Display_Method, ONLY: Display
USE GlobalData, ONLY: CHAR_LF
USE GlobalData, ONLY: stdout
USE InputUtility, ONLY: Input
USE StringUtility, ONLY: UpperCase
USE tomlf, ONLY: toml_array
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_len => len
USE tomlf, ONLY: toml_serialize
USE TomlUtility, ONLY: GetValue
USE TomlUtility, ONLY: GetValue_
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "GnuPlotOpt_Class"
#endif

CONTAINS

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE ImportPauseAfterDrawFromToml(obj, table)
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ImportPauseAfterDrawFromToml()"
#endif
  TYPE(GnuPlotOpt_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table

  INTEGER(I4B) :: stat, origin
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  CALL GetValue(table=table, key="pauseAfterDraw", &
                VALUE=obj%pauseAfterDraw, &
                default_value=.FALSE., &
                origin=origin, stat=stat, isfound=isok)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ImportPauseAfterDrawFromToml

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE ImportRunAfterWriteFromToml(obj, table)
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ImportRunAfterWriteFromToml()"
#endif
  TYPE(GnuPlotOpt_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table

  INTEGER(I4B) :: stat, origin
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  CALL GetValue(table=table, key="runAfterWrite", &
                VALUE=obj%runAfterWrite, &
                default_value=.TRUE., &
                origin=origin, stat=stat, isfound=isok)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ImportRunAfterWriteFromToml

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE ImportUseDefaultPresetFromToml(obj, table)
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ImportUseDefaultPresetFromToml()"
#endif
  TYPE(GnuPlotOpt_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table

  INTEGER(I4B) :: stat, origin
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  CALL GetValue(table=table, key="useDefaultPreset", &
                VALUE=obj%useDefaultPreset, &
                default_value=.TRUE., &
                origin=origin, stat=stat, isfound=isok)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ImportUseDefaultPresetFromToml

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE ImportScriptsFromToml(obj, table)
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ImportScriptsFromToml()"
#endif
  TYPE(GnuPlotOpt_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table

  INTEGER(I4B) :: stat, origin
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  ! array of strings will be imported
  CALL GetValue(table=table, key="scripts", &
                VALUE=obj%scripts, &
                origin=origin, stat=stat, isfound=isok)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ImportScriptsFromToml

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE ImportOptionsFromToml(obj, table)
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ImportOptionsFromToml()"
#endif
  TYPE(GnuPlotOpt_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table

  INTEGER(I4B) :: stat, origin
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  ! array of strings will be imported
  CALL GetValue(table=table, key="options", &
                VALUE=obj%options, &
                origin=origin, stat=stat, isfound=isok)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ImportOptionsFromToml

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE ImportCommandLineFromToml(obj, table)
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ImportCommandLineFromToml()"
#endif
  TYPE(GnuPlotOpt_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table

  INTEGER(I4B) :: stat, origin
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  CALL GetValue(table=table, key="commandline", &
                VALUE=obj%commandline, &
                default_value=defaultOpt%commandLine, &
                origin=origin, stat=stat, isfound=isok)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ImportCommandLineFromToml

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE ImportFileNameFromToml(obj, table)
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ImportFileNameFromToml()"
#endif
  TYPE(GnuPlotOpt_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table

  INTEGER(I4B) :: stat, origin
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  CALL GetValue(table=table, key="filename", &
                VALUE=obj%filename, &
                default_value=TRIM(defaultOpt%filename), &
                origin=origin, stat=stat, isfound=isok)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ImportFileNameFromToml

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE ImportOutputFromToml(obj, table)
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ImportOutputFromToml()"
#endif
  TYPE(GnuPlotOpt_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table

  INTEGER(I4B) :: stat, origin
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  CALL GetValue(table=table, key="output", &
                VALUE=obj%output, default_value="", &
                origin=origin, stat=stat, isfound=isok)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ImportOutputFromToml

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE ImportTickSettingsFromToml(obj, table)
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ImportTickSettingsFromToml()"
#endif
  TYPE(GnuPlotTick_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table

  INTEGER(I4B) :: stat, origin, tsize
  LOGICAL(LGT) :: isok
  TYPE(String) :: astr

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  obj%isConfigured = .TRUE.

  CALL GetValue(table=table, key="plotScale", &
                VALUE=astr, default_value="", &
                origin=origin, stat=stat, isfound=isok)
  IF (isok) CALL Help_SetPlotScaleFromChar(astr%chars())

  CALL GetValue(table=table, key="logBase", &
                VALUE=obj%logBase, default_value=10, &
                origin=origin, stat=stat, isfound=isok)

  CALL GetValue_(table=table, key="lims", &
                 VALUE=obj%lims, tsize=tsize, &
                 origin=origin, stat=stat, isfound=isok)
  IF (isok) obj%hasLims = .TRUE.

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

CONTAINS

  SUBROUTINE Help_SetPlotScaleFromChar(char)
#ifdef DEBUG_VER
    CHARACTER(*), PARAMETER :: myName = "Help_SetPlotScaleFromChar()"
#endif
    CHARACTER(*), INTENT(IN) :: char

#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[START] ')
#endif

    SELECT CASE (UpperCase(CHAR(1:1)))
    CASE ("A")  ! autoscale
      obj%plotscale = 1_I4B
    CASE ("L")  ! log scale
      obj%plotscale = 2_I4B
    CASE DEFAULT
      obj%plotscale = 0_I4B  ! no scale
    END SELECT

#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
  END SUBROUTINE Help_SetPlotScaleFromChar

END SUBROUTINE ImportTickSettingsFromToml

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE ImportLabelSettingsFromToml(obj, table)
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ImportLabelSettingsFromToml()"
#endif
  TYPE(GnuPlotLabel_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table

  INTEGER(I4B) :: stat, origin
  LOGICAL(LGT) :: isok
  TYPE(String) :: astr

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  obj%isConfigured = .TRUE.

  CALL GetValue(table=table, key="text", &
                VALUE=astr, default_value="", &
                origin=origin, stat=stat, isfound=isok)
  IF (isok) obj%text = astr%chars()

  astr = ""
  CALL GetValue(table=table, key="color", &
                VALUE=astr, default_value="", &
                origin=origin, stat=stat, isfound=isok)
  IF (isok) obj%color = astr%chars()

  astr = ""
  CALL GetValue(table=table, key="fontname", &
                VALUE=astr, default_value="", &
                origin=origin, stat=stat, isfound=isok)
  IF (isok) obj%fontname = astr%chars()

  CALL GetValue(table=table, key="fontsize", &
                VALUE=obj%fontsize, default_value=NOT_INITIALIZED, &
                origin=origin, stat=stat, isfound=isok)

  CALL GetValue(table=table, key="rotate", &
                VALUE=obj%rotate, default_value=NOT_INITIALIZED, &
                origin=origin, stat=stat, isfound=isok)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ImportLabelSettingsFromToml

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! This method should be called after ImportAxisNamesFromToml

SUBROUTINE ImportAxisSettingsFromToml(obj, table)
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ImportAxisSettingsFromToml()"
#endif
  CLASS(GnuPlotOpt_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table
  INTEGER(I4B) :: stat, origin

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  CALL Help_GetAxisSettings(obj%xaxis)

  CALL Help_GetAxisSettings(obj%x2axis)

  CALL Help_GetAxisSettings(obj%yaxis)

  CALL Help_GetAxisSettings(obj%y2axis)

  CALL Help_GetAxisSettings(obj%zaxis)

  CALL Help_GetAxisSettings(obj%cbAxis)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

CONTAINS

  SUBROUTINE Help_GetAxisSettings(ax)
#ifdef DEBUG_VER
    CHARACTER(*), PARAMETER :: myName = "Help_GetAxisSettings()"
#endif
    TYPE(GnuPlotAxis_), INTENT(INOUT) :: ax
    TYPE(toml_table), POINTER :: node
    TYPE(toml_table), POINTER :: label_node
    TYPE(toml_table), POINTER :: tick_node

#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[START] ')
#endif

    node => NULL()
    label_node => NULL()
    tick_node => NULL()

    CALL toml_get(table, ax%name%chars(), node, &
                  origin=origin, requested=.FALSE., stat=stat)
    IF (.NOT. ASSOCIATED(node)) THEN
#ifdef DEBUG_VER
      CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                              '[END] ')
#endif
      RETURN
    END IF

    CALL toml_get(node, "label", label_node, &
                  origin=origin, requested=.FALSE., stat=stat)
    IF (ASSOCIATED(label_node)) THEN
      CALL ImportLabelSettingsFromToml(ax%label, label_node)
    END IF

    CALL toml_get(node, "tick", tick_node, &
                  origin=origin, requested=.FALSE., stat=stat)
    IF (ASSOCIATED(tick_node)) THEN
      CALL ImportTickSettingsFromToml(ax%tick, tick_node)
    END IF

    tick_node => NULL()

#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
  END SUBROUTINE Help_GetAxisSettings

END SUBROUTINE ImportAxisSettingsFromToml

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE ImportAxisNamesFromToml(obj, table)
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ImportAxisNamesFromToml()"
#endif
  CLASS(GnuPlotOpt_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table
  INTEGER(I4B) :: stat, origin
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  CALL Help_GetAxisName(obj%xaxis, "x")

  CALL Help_GetAxisName(obj%x2axis, "x2")

  CALL Help_GetAxisName(obj%yaxis, "y")

  CALL Help_GetAxisName(obj%y2axis, "y2")

  CALL Help_GetAxisName(obj%zaxis, "z")

  CALL Help_GetAxisName(obj%cbAxis, "cb")

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

CONTAINS

  SUBROUTINE Help_GetAxisName(ax, direction)
#ifdef DEBUG_VER
    CHARACTER(*), PARAMETER :: myName = "Help_GetAxisName()"
#endif
    TYPE(GnuPlotAxis_), INTENT(INOUT) :: ax
    CHARACTER(*), INTENT(IN) :: direction

#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[START] ')
#endif

    CALL GetValue(table=table, key=direction//"AxisName", &
                  VALUE=ax%name, default_value=direction, &
                  origin=origin, stat=stat, isfound=isok)

#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
  END SUBROUTINE Help_GetAxisName

END SUBROUTINE ImportAxisNamesFromToml

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE ImportTermOptsFromToml(obj, table)
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ImportTermOptsFromToml()"
#endif
  CLASS(GnuPlotOpt_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table
  TYPE(toml_table), POINTER :: node
  INTEGER(I4B) :: stat, origin, tsize
  LOGICAL(LGT) :: isok

  CHARACTER(*), PARAMETER :: tomlName = "term"

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  CALL toml_get(table, tomlName, node, origin=origin, requested=.FALSE., &
                stat=stat)

  isok = ASSOCIATED(node)
  IF (.NOT. isok) THEN
#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
    RETURN
  END IF

  obj%useDefaultTerm = .FALSE.

  CALL GetValue(table=node, key="termType", VALUE=obj%termType, &
                default_value=TRIM(defaultOpt%termType), origin=origin, &
                stat=stat, isfound=isok)

  CALL GetValue_(table=node, key="termSize", VALUE=obj%termSize, &
                 origin=origin, stat=stat, isfound=isok, tsize=tsize)
  IF (.NOT. isok) obj%termSize = defaultOpt%termSize

  CALL GetValue(table=node, key="termFont", VALUE=obj%termFont, &
                default_value=defaultOpt%termFont, origin=origin, &
                stat=stat, isfound=isok)

  CALL GetValue(table=node, key="termFontSize", VALUE=obj%termFontSize, &
                default_value=defaultOpt%termFontSize, origin=origin, &
                stat=stat, isfound=isok)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ImportTermOptsFromToml

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE ImportPlotOptsFromToml(obj, table)
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ImportPlotOptsFromToml()"
#endif
  CLASS(GnuPlotOpt_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table
  INTEGER(I4B) :: stat, origin, tsize

  LOGICAL(LGT) :: isok
  TYPE(toml_table), POINTER :: node
  CHARACTER(*), PARAMETER :: tomlName = "plotOpts"
  TYPE(String), ALLOCATABLE :: tmpStrVec(:)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  CALL toml_get(table, tomlName, node, origin=origin, &
                requested=.FALSE., stat=stat)

  isok = ASSOCIATED(node)
  IF (.NOT. isok) THEN
#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
    RETURN
  END IF

  CALL GetValue(table=node, key="dataStyle", &
                VALUE=obj%plotOpts%dataStyle, &
                default_value=defaultOpt%dataStyle, &
                origin=origin, stat=stat, isfound=isok)
  ! A preset has its own data style
  IF (.NOT. isok .AND. obj%style%isActive) obj%plotOpts%dataStyle = ""

  CALL GetValue(table=node, key="dataScale", VALUE=tmpstrVec, &
                origin=origin, stat=stat, isFound=isok)

  obj%plotOpts%scaleData = .FALSE.
  IF (isok) THEN
    obj%plotOpts%scaleData = .TRUE.
    tsize = SIZE(tmpStrVec)
    IF (tsize .EQ. 1_I4B) THEN
      obj%plotOpts%dataScale = tmpStrVec(1)
    ELSE IF (tsize .LE. 3_I4B) THEN
      obj%plotOpts%dataScale(1:tsize) = tmpStrVec(1:tsize)
    END IF
  END IF

  node => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ImportPlotOptsFromToml

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE ImportSplotOptsFromToml(obj, table)
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ImportSplotOptsFromToml()"
#endif
  CLASS(GnuPlotOpt_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table
  INTEGER(I4B) :: stat, origin

  LOGICAL(LGT) :: isok
  TYPE(toml_table), POINTER :: node
  CHARACTER(*), PARAMETER :: tomlName = "splotOpts"
  REAL(DFP), ALLOCATABLE :: tempVec(:)
  CHARACTER(:), ALLOCATABLE :: paletteName

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  CALL toml_get(table, tomlName, node, origin=origin, &
                requested=.FALSE., stat=stat)

  isok = ASSOCIATED(node)
  IF (.NOT. isok) THEN
#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
    RETURN
  END IF

  CALL GetValue(table=node, key="fill", VALUE=obj%splotOpts%fill, &
                default_value=defaultOpt%fill, origin=origin, &
                stat=stat, isfound=isok)

  CALL GetValue(table=node, key="numLevels", VALUE=obj%splotOpts%numLevels, &
                default_value=defaultOpt%numLevels, origin=origin, &
                stat=stat, isfound=isok)

  CALL GetValue(table=node, key="levels", &
                VALUE=tempVec, origin=origin, stat=stat, isfound=isok)

  obj%splotOpts%discreteLevel = .FALSE.
  IF (isok) THEN
    obj%splotOpts%discreteLevel = .TRUE.
    obj%splotOpts%levels = tempVec
  ELSE
    IF (ALLOCATED(obj%splotOpts%levels)) DEALLOCATE (obj%splotOpts%levels)
  END IF

  ! A colour map preset has already set the palette
  paletteName = defaultOpt%paletteName
  IF (obj%style%isColorMap) paletteName = obj%splotOpts%paletteName%chars()

  CALL GetValue(table=node, key="paletteName", &
                VALUE=obj%splotOpts%paletteName, &
                default_value=paletteName, &
                origin=origin, stat=stat, isfound=isok)

  node => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ImportSplotOptsFromToml

!----------------------------------------------------------------------------
!                                                        ImportPresetFromToml
!----------------------------------------------------------------------------

! Selects the preset, if the table has the key preset
SUBROUTINE ImportPresetFromToml(obj, table)
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ImportPresetFromToml()"
#endif
  CLASS(GnuPlotOpt_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table

  INTEGER(I4B) :: stat, origin
  LOGICAL(LGT) :: isok
  TYPE(String) :: name

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  CALL GetValue(table=table, key="preset", VALUE=name, default_value="", &
                origin=origin, stat=stat, isfound=isok)
  IF (isok) CALL obj%SetPreset(name%chars())

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ImportPresetFromToml

!----------------------------------------------------------------------------
!                                                         ImportStyleFromToml
!----------------------------------------------------------------------------

! Reads the tables that change the active preset. A missing key keeps its
! value.
SUBROUTINE ImportStyleFromToml(obj, table)
  CHARACTER(*), PARAMETER :: myName = "ImportStyleFromToml()"
  CLASS(GnuPlotOpt_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table

  INTEGER(I4B) :: stat
  LOGICAL(LGT) :: isok, isStyle
  TYPE(toml_table), POINTER :: node
  TYPE(toml_array), POINTER :: array

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  isStyle = .FALSE.

  CALL Help_GetNode("size", node)
  IF (ASSOCIATED(node)) THEN
    CALL Help_GetReal(node, "width", obj%style%width)
    CALL Help_GetReal(node, "panelHeight", obj%style%panelHeight)
    CALL Help_GetReal(node, "rowGap", obj%style%rowGap)
    CALL Help_GetReal(node, "colGap", obj%style%colGap)
    CALL Help_GetReal(node, "leftMargin", obj%style%leftMargin)
  END IF

  CALL Help_GetNode("font", node)
  IF (ASSOCIATED(node)) THEN
    CALL Help_GetString(node, "name", obj%style%fontName)
    CALL Help_GetInt(node, "axisLabel", obj%style%axisLabelSize)
    CALL Help_GetInt(node, "tickLabel", obj%style%tickLabelSize)
    CALL Help_GetInt(node, "legend", obj%style%legendSize)
    CALL Help_GetInt(node, "panelLabel", obj%style%panelLabelSize)
  END IF

  CALL Help_GetNode("grid", node)
  IF (ASSOCIATED(node)) THEN
    CALL Help_GetBool(node, "major", obj%style%majorGrid)
    CALL Help_GetBool(node, "minor", obj%style%minorGrid)
  END IF

  CALL Help_GetNode("ticks", node)
  IF (ASSOCIATED(node)) THEN
    CALL Help_GetBool(node, "minor", obj%style%minorTicks)
    CALL Help_GetBool(node, "mirror", obj%style%mirrorTicks)
  END IF

  CALL Help_GetNode("legend", node)
  IF (ASSOCIATED(node)) &
    CALL Help_GetString(node, "position", obj%style%legendPosition)

  CALL Help_GetNode("panel", node)
  IF (ASSOCIATED(node)) &
    CALL Help_GetString(node, "labelPosition", &
                        obj%style%panelLabelPosition)

  array => NULL()
  CALL toml_get(table, "curve", array, requested=.FALSE., stat=stat)
  isok = ASSOCIATED(array)
  IF (isok) THEN
    isStyle = .TRUE.
    CALL Help_GetCurves(array)
  END IF

  isok = isStyle .AND. .NOT. obj%style%isActive
  IF (isok) THEN
    CALL e%RaiseWarning('GnuPlotOpt_Class::'//myName//' - '// &
                        '[WARNING] :: the tables size, font, grid, '// &
                        'ticks, legend, panel and curve need a preset; '// &
                        'they are ignored')
  END IF

  node => NULL()
  array => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

CONTAINS

  ! node is null if table does not have the sub-table name
  SUBROUTINE Help_GetNode(name, node)
    CHARACTER(*), INTENT(IN) :: name
    TYPE(toml_table), POINTER, INTENT(OUT) :: node

    INTEGER(I4B) :: stat0

    node => NULL()
    CALL toml_get(table, name, node, requested=.FALSE., stat=stat0)
    IF (ASSOCIATED(node)) isStyle = .TRUE.
  END SUBROUTINE Help_GetNode

  ! The parentheses make a copy, so that VALUE is not also the default
  SUBROUTINE Help_GetReal(node, key, val)
    TYPE(toml_table), INTENT(INOUT) :: node
    CHARACTER(*), INTENT(IN) :: key
    REAL(DFP), INTENT(INOUT) :: val

    CALL GetValue(table=node, key=key, VALUE=val, default_value=(val))
  END SUBROUTINE Help_GetReal

  SUBROUTINE Help_GetInt(node, key, val)
    TYPE(toml_table), INTENT(INOUT) :: node
    CHARACTER(*), INTENT(IN) :: key
    INTEGER(I4B), INTENT(INOUT) :: val

    CALL GetValue(table=node, key=key, VALUE=val, default_value=(val))
  END SUBROUTINE Help_GetInt

  SUBROUTINE Help_GetBool(node, key, val)
    TYPE(toml_table), INTENT(INOUT) :: node
    CHARACTER(*), INTENT(IN) :: key
    LOGICAL(LGT), INTENT(INOUT) :: val

    CALL GetValue(table=node, key=key, VALUE=val, default_value=(val))
  END SUBROUTINE Help_GetBool

  SUBROUTINE Help_GetString(node, key, val)
    TYPE(toml_table), INTENT(INOUT) :: node
    CHARACTER(*), INTENT(IN) :: key
    TYPE(String), INTENT(INOUT) :: val

    TYPE(String) :: temp
    LOGICAL(LGT) :: isFound

    CALL GetValue(table=node, key=key, VALUE=temp, default_value="", &
                  isFound=isFound)
    IF (isFound) val = temp
  END SUBROUTINE Help_GetString

  ! Entry ii of the array is for curve ii
  SUBROUTINE Help_GetCurves(array)
    TYPE(toml_array), INTENT(INOUT) :: array

    TYPE(toml_table), POINTER :: curve
    TYPE(String) :: color
    INTEGER(I4B) :: ii, tsize, stat0

    tsize = toml_len(array)

    IF (tsize .GT. GNUPLOT_MAX_CURVE_STYLES) THEN
      CALL e%RaiseWarning('GnuPlotOpt_Class::'//myName//' - '// &
                          '[WARNING] :: a preset has 5 curve styles; '// &
                          'the other curve tables are ignored')
      tsize = GNUPLOT_MAX_CURVE_STYLES
    END IF

    DO ii = 1, tsize
      curve => NULL()
      CALL toml_get(array, ii, curve, stat=stat0)
      IF (.NOT. ASSOCIATED(curve)) CYCLE

      CALL Help_GetString(curve, "title", obj%style%curveTitle(ii))
      CALL Help_GetReal(curve, "lineWidth", obj%style%curveWidth(ii))
      CALL Help_GetInt(curve, "dashType", obj%style%curveDash(ii))

      color = obj%style%curveColor(ii)
      CALL Help_GetString(curve, "color", color)
      obj%style%curveColor(ii) = color%chars()
    END DO

    curve => NULL()
  END SUBROUTINE Help_GetCurves

END SUBROUTINE ImportStyleFromToml

!----------------------------------------------------------------------------
!                                                          ImportFromToml1
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ImportFromToml1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ImportFromToml1()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

! The preset comes first, so that the other keys can change it
CALL ImportPresetFromToml(obj, table)
CALL ImportStyleFromToml(obj, table)

CALL ImportFileNameFromToml(obj, table)

CALL ImportOutputFromToml(obj, table)

CALL ImportCommandLineFromToml(obj, table)

CALL ImportTermOptsFromToml(obj, table)

CALL ImportUseDefaultPresetFromToml(obj, table)

CALL ImportOptionsFromToml(obj, table)

CALL ImportScriptsFromToml(obj, table)

CALL ImportAxisNamesFromToml(obj, table)

CALL ImportAxisSettingsFromToml(obj, table)

CALL ImportPlotOptsFromToml(obj, table)

CALL ImportSplotOptsFromToml(obj, table)

CALL ImportRunAfterWriteFromToml(obj, table)

CALL ImportPauseAfterDrawFromToml(obj, table)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ImportFromToml1

!----------------------------------------------------------------------------
!                                                          ImportFromToml2
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ImportFromToml2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ImportFromToml2()"
LOGICAL(LGT) :: isok
#endif

TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_table), POINTER :: node
INTEGER(I4B) :: origin, stat

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL GetValue(table=table, afile=afile, filename=filename)

#ifdef DEBUG_VER
isok = ALLOCATED(table)
CALL AssertError1(isok, myname, "table is not allocated from GetValue")
#endif

node => NULL()
CALL toml_get(table, tomlName, node, origin=origin, requested=.FALSE., &
              stat=stat)

#ifdef DEBUG_VER
isok = ASSOCIATED(node)
CALL AssertError1(isok, myname, &
                  'Cannot find '//tomlName//" table in config.")
#endif

CALL obj%ImportFromToml(table=node)

#ifdef DEBUG_VER
IF (Input(default=.FALSE., option=printToml)) THEN
  CALL Display(toml_serialize(node), myname//" GnuPlotOpt toml config: "// &
               CHAR_LF, unitno=stdout)
END IF
#endif

node => NULL()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ImportFromToml2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE TomlMethods

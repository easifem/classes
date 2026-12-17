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

SUBMODULE(GnuPlot_Class) PlotMethods
USE InputUtility, ONLY: Input
USE GridPointUtility, ONLY: Linspace
USE ReallocateUtility, ONLY: Reallocate
USE StringUtility, ONLY: PathDir
USE CSVFile_Class, ONLY: CSVFile_
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_plot1
CHARACTER(*), PARAMETER :: myName = "obj_plot1()"

INTEGER :: ii, nplot
LOGICAL(LGT) :: isok, isBlock, doplot(4)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

nplot = 0

doplot = .FALSE.
doplot(1) = Help_CheckInput(x1, y1)
IF (.NOT. doplot(1)) CALL e%RaiseError(modName//'::'//myName//' - '// &
  & '[ERROR] :: x1 and y1 must have the same size')
nplot = nplot + 1
CALL obj%SetPlotCommand(order=1, lspec=ls1, axes=axes1, &
                        dataBlockName=Help_DataName(obj, 1))

doplot(2) = Help_CheckInput(x2, y2)
IF (doplot(2)) THEN
  nplot = nplot + 1
  CALL obj%SetPlotCommand(order=nplot, lspec=ls2, axes=axes2, &
                          dataBlockName=Help_DataName(obj, nplot))
END IF
doplot(3) = Help_CheckInput(x3, y3)
IF (doplot(3)) THEN
  nplot = nplot + 1
  CALL obj%SetPlotCommand(order=nplot, lspec=ls3, axes=axes3, &
                          dataBlockName=Help_DataName(obj, nplot))
END IF
doplot(4) = Help_CheckInput(x4, y4)
IF (doplot(4)) THEN
  nplot = nplot + 1
  CALL obj%SetPlotCommand(order=nplot, lspec=ls4, axes=axes4, &
                          dataBlockName=Help_DataName(obj, nplot))
END IF

CALL obj%Initiate()

CALL obj%WritePlotSetup()

! Data blocks come before the plot command, inline data after it
isBlock = obj%opts%setMultiplot
IF (isBlock) CALL Help_WriteAllData()

isok = nplot .EQ. 1
IF (isok) THEN
  CALL obj%pltfile%WRITE(obj%plotCommand(1)%chars())
ELSE
  CALL obj%pltfile%WRITE(obj%plotCommand(1)%chars(), advance="NO")
  ! plotCommand holds only the given curves, without gaps
  DO ii = 2, nplot
    ! advance="NO" has already written a space
    CALL obj%pltfile%WRITE("\", advance="YES")
    CALL obj%pltfile%WRITE(obj%plotCommand(ii)%chars(), advance="NO")
  END DO
  CALL obj%pltfile%WRITE("", advance="YES")
END IF

IF (.NOT. isBlock) CALL Help_WriteAllData()

CALL obj%DEALLOCATE()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

CONTAINS

! Writes the data of the given curves, numbered without gaps
SUBROUTINE Help_WriteAllData()
  INTEGER(I4B) :: order

  order = 1
  CALL Help_WriteCurve(obj, order, x1, y1)
  IF (doplot(2)) THEN
    order = order + 1
    CALL Help_WriteCurve(obj, order, x2, y2)
  END IF
  IF (doplot(3)) THEN
    order = order + 1
    CALL Help_WriteCurve(obj, order, x3, y3)
  END IF
  IF (doplot(4)) THEN
    order = order + 1
    CALL Help_WriteCurve(obj, order, x4, y4)
  END IF
END SUBROUTINE Help_WriteAllData

FUNCTION Help_CheckInput(xdata, ydata) RESULT(isok)
  REAL(DFP), OPTIONAL, INTENT(IN) :: xdata(:), ydata(:)
  LOGICAL(LGT) :: isok

  LOGICAL(LGT) :: abool
  INTEGER(I4B) :: nx, ny

  abool = PRESENT(xdata) .AND. PRESENT(ydata)

  IF (abool) THEN
    nx = SIZE(xdata)
    ny = SIZE(ydata)

    isok = nx .EQ. ny
  ELSE
    isok = .FALSE.
  END IF

END FUNCTION Help_CheckInput

END PROCEDURE obj_plot1

!----------------------------------------------------------------------------
!                                                                 plot2
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_plot2
CHARACTER(*), PARAMETER :: myName = "obj_plot2"

INTEGER :: nx, ny, ns, number_of_curves, ii, jj
LOGICAL(LGT) :: isBlock
TYPE(String), ALLOCATABLE :: lspecs(:)

nx = SIZE(xv)
ny = SIZE(ymat, dim=1)
IF (.NOT. nx .EQ. ny) THEN
  CALL e%RaiseError(modName//'::'//myName//' - '// &
    & '[INTERNAL ERROR] :: The length of xv and ymat does not match')
END IF

CALL obj%Initiate()

CALL obj%WritePlotSetup()

number_of_curves = SIZE(ymat, dim=2)

IF (PRESENT(lspec)) THEN
  CALL lspec%Split(tokens=lspecs, sep=';')
  ns = SIZE(lspecs)
END IF

IF (PRESENT(lspec)) THEN

  CALL obj%SetPlotCommand(order=1, lspec=lspecs(1)%chars(), &
                          dataBlockName=Help_DataName(obj, 1))
  ns = SIZE(lspecs)
  ! cylce through line specification will happen,
  ! when the number of lspces is less than number of curves
  DO ii = 1, number_of_curves
    jj = MOD(ii - 1, ns) + 1
    CALL obj%SetPlotCommand(order=ii, lspec=lspecs(jj)%chars(), &
                            dataBlockName=Help_DataName(obj, ii))
  END DO
ELSE
  DO ii = 1, number_of_curves
    CALL obj%SetPlotCommand(order=ii, lspec="notitle", &
                            dataBlockName=Help_DataName(obj, ii))
  END DO
END IF

! Data blocks come before the plot command, inline data after it
isBlock = obj%opts%setMultiplot
IF (isBlock) THEN
  DO jj = 1, number_of_curves
    CALL Help_WriteCurve(obj, jj, xv, ymat(:, jj))
  END DO
END IF

! Write plot command and line styles and legend if any
DO ii = 1, number_of_curves - 1
  CALL obj%pltfile%WRITE(obj%plotCommand(ii)%chars()//' \')
END DO
CALL obj%pltfile%WRITE(obj%plotCommand(number_of_curves)%chars())

IF (.NOT. isBlock) THEN
  DO jj = 1, number_of_curves
    CALL Help_WriteCurve(obj, jj, xv, ymat(:, jj))
  END DO
END IF

CALL obj%DEALLOCATE()

END PROCEDURE obj_plot2

!----------------------------------------------------------------------------
!                                                                 plot3
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_plot3
CHARACTER(*), PARAMETER :: myName = "obj_plot3"
INTEGER(I4B) :: mx, nx, my, ny, ns, number_of_curves, &
                ii, jj
LOGICAL(LGT) :: isBlock
TYPE(String), ALLOCATABLE :: lspecs(:)

mx = SIZE(xmat, dim=1)
my = SIZE(ymat, dim=1)
IF (.NOT. mx .EQ. my) THEN
  CALL e%RaiseError(modName//'::'//myName//' - '// &
    & '[INTERNAL ERROR] :: The row length of xmat and ymat does not match')
END IF

nx = SIZE(xmat, dim=2)
ny = SIZE(ymat, dim=2)
IF (.NOT. nx .EQ. ny) THEN
  CALL e%RaiseError(modName//'::'//myName//' - '// &
    & '[INTERNAL ERROR] :: The column length of xmat and ymat does not match')
END IF

CALL obj%Initiate()

CALL obj%WritePlotSetup()

number_of_curves = SIZE(ymat, dim=2)

IF (PRESENT(lspec)) THEN
  CALL lspec%Split(tokens=lspecs, sep=';')
  ns = SIZE(lspecs)
END IF

IF (PRESENT(lspec)) THEN

  CALL obj%SetPlotCommand(order=1, lspec=lspecs(1)%chars(), &
                          dataBlockName=Help_DataName(obj, 1))
  ns = SIZE(lspecs)

  DO ii = 1, number_of_curves
    jj = MOD(ii - 1, ns) + 1
    CALL obj%SetPlotCommand(order=ii, lspec=lspecs(jj)%chars(), &
                            dataBlockName=Help_DataName(obj, ii))
  END DO
ELSE
  DO ii = 1, number_of_curves
    CALL obj%SetPlotCommand(order=ii, lspec="notitle", &
                            dataBlockName=Help_DataName(obj, ii))
  END DO
END IF

! Data blocks come before the plot command, inline data after it
isBlock = obj%opts%setMultiplot
IF (isBlock) THEN
  DO jj = 1, number_of_curves
    CALL Help_WriteCurve(obj, jj, xmat(:, jj), ymat(:, jj))
  END DO
END IF

DO ii = 1, number_of_curves - 1
  CALL obj%pltfile%WRITE(obj%plotCommand(ii)%chars()//" \")
END DO
CALL obj%pltfile%WRITE(obj%plotCommand(number_of_curves)%chars())

IF (.NOT. isBlock) THEN
  DO jj = 1, number_of_curves
    CALL Help_WriteCurve(obj, jj, xmat(:, jj), ymat(:, jj))
  END DO
END IF

CALL obj%DEALLOCATE()

END PROCEDURE obj_plot3

!----------------------------------------------------------------------------
!                                                               Help_DataName
!----------------------------------------------------------------------------

! Data source of curve number order: a named data block in a multiplot,
! because gnuplot does not support inline data there, else inline data
FUNCTION Help_DataName(obj, order) RESULT(ans)
  CLASS(GnuPlot_), INTENT(IN) :: obj
  INTEGER(I4B), INTENT(IN) :: order
  CHARACTER(:), ALLOCATABLE :: ans

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "Help_DataName()"

  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  IF (obj%opts%setMultiplot) THEN
    ans = "$data"//TOSTRING(order)
  ELSE
    ans = '"-"'
  END IF

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END FUNCTION Help_DataName

!----------------------------------------------------------------------------
!                                                             Help_WriteCurve
!----------------------------------------------------------------------------

! Writes the data of curve number order to the data source that
! Help_DataName gives
SUBROUTINE Help_WriteCurve(obj, order, x, y)
  CLASS(GnuPlot_), INTENT(INOUT) :: obj
  INTEGER(I4B), INTENT(IN) :: order
  REAL(DFP), INTENT(IN) :: x(:), y(:)

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "Help_WriteCurve()"

  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  IF (obj%opts%setMultiplot) THEN
    CALL obj%WriteDataBlock(x, y, blockName=Help_DataName(obj, order))
  ELSE
    CALL obj%WriteDataBlock(x, y)
  END IF

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE Help_WriteCurve

!----------------------------------------------------------------------------
!                                                                plotFunc1
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_plotFunc1
CHARACTER(*), PARAMETER :: myName = "obj_plotFunc1"
INTEGER(I4B) :: np0, ii
REAL(DFP), ALLOCATABLE :: x(:)
REAL(DFP), ALLOCATABLE :: y(:)

np0 = Input(default=50, option=np)

CALL Reallocate(x, np0)
CALL Reallocate(y, np0)

!Create set of xy data
x = Linspace(xMin, xMax, np0)

ii = yFunc%GetNumReturns()
IF (.NOT. ii .EQ. 1) THEN
  CALL e%RaiseError(modName//'::'//myName//' - '// &
    & '[INTERNAL ERROR] :: yFunc must be scalar function')
END IF

DO ii = 1, np0
  CALL yFunc%Get(y(ii), args=[x(ii)])
END DO

CALL Help_PlotCurve(obj, x, y, lspec)

DEALLOCATE (x, y)

END PROCEDURE obj_plotFunc1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_plotFunc2
CHARACTER(*), PARAMETER :: myName = "obj_plotFunc2"
INTEGER(I4B) :: np0, ii
REAL(DFP), ALLOCATABLE :: y(:)

np0 = SIZE(xVec)

CALL Reallocate(y, np0)

ii = yFunc%GetNumReturns()
IF (.NOT. ii .EQ. 1) THEN
  CALL e%RaiseError(modName//'::'//myName//' - '// &
    & '[INTERNAL ERROR] :: yFunc must be scalar function')
END IF

DO ii = 1, np0
  CALL yFunc%Get(y(ii), args=[xVec(ii)])
END DO

CALL Help_PlotCurve(obj, xVec, y, lspec)

DEALLOCATE (y)

END PROCEDURE obj_plotFunc2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_plotFunc3
INTEGER(I4B) :: np0, ii
REAL(DFP), ALLOCATABLE :: x(:), y(:)
REAL(DFP) :: args(2)
LOGICAL(LGT) :: isXFunc, isYFunc

isXFunc = PRESENT(xFunc)
IF (isXFunc) isXFunc = ASSOCIATED(xFunc)

isYFunc = PRESENT(yFunc)
IF (isYFunc) isYFunc = ASSOCIATED(yFunc)

IF (.NOT. isXFunc .AND. .NOT. isYFunc) THEN
  CALL obj%plot(argVec1, argVec2)
  RETURN
END IF

np0 = SIZE(argVec1)

IF (isXFunc .AND. isYFunc) THEN
  CALL Reallocate(x, np0)
  CALL Reallocate(y, np0)

  DO ii = 1, np0
    args = [argVec1(ii), argVec2(ii)]
    CALL xFunc%Get(x(ii), args=args)
    CALL yFunc%Get(y(ii), args=args)
  END DO

  CALL Help_PlotCurve(obj, x, y, lspec)

ELSE IF (isXFunc) THEN
  CALL Reallocate(x, np0)

  DO ii = 1, np0
    args = [argVec1(ii), argVec2(ii)]
    CALL xFunc%Get(x(ii), args=args)
  END DO

  CALL Help_PlotCurve(obj, x, argVec2, lspec)

ELSE

  CALL Reallocate(y, np0)

  DO ii = 1, np0
    args = [argVec1(ii), argVec2(ii)]
    CALL yFunc%Get(y(ii), args=args)
  END DO

  CALL Help_PlotCurve(obj, argVec1, y, lspec)

END IF

IF (ALLOCATED(x)) DEALLOCATE (x)
IF (ALLOCATED(y)) DEALLOCATE (y)

END PROCEDURE obj_plotFunc3

!----------------------------------------------------------------------------
!                                                              Help_PlotCurve
!----------------------------------------------------------------------------

! Plots one curve; without lspec gnuplot uses its default line style
SUBROUTINE Help_PlotCurve(obj, x, y, lspec)
  CLASS(GnuPlot_), INTENT(INOUT) :: obj
  REAL(DFP), INTENT(IN) :: x(:), y(:)
  TYPE(String), OPTIONAL, INTENT(IN) :: lspec

  IF (PRESENT(lspec)) THEN
    CALL obj%plot(x1=x, y1=y, ls1=lspec%chars())
  ELSE
    CALL obj%plot(x1=x, y1=y)
  END IF

END SUBROUTINE Help_PlotCurve

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_plotData1
CHARACTER(:), ALLOCATABLE :: xlabel0, ylabel0
REAL(DFP) :: xlim0(2), ylim0(2)

! settings of the user, restored after the plot
CHARACTER(:), ALLOCATABLE :: oldFilename, oldOutput, oldTermType, &
                             oldTermFont
INTEGER(I4B) :: oldTermSize(2), oldTermFontSize
LOGICAL(LGT) :: oldUseDefaultTerm
TYPE(GnuPlotAxis_) :: oldXAxis, oldYAxis

oldFilename = obj%opts%filename%chars()
oldOutput = obj%opts%output%chars()
oldUseDefaultTerm = obj%opts%useDefaultTerm
oldTermType = obj%opts%termType%chars()
oldTermFont = obj%opts%termFont%chars()
oldTermSize = obj%opts%termSize
oldTermFontSize = obj%opts%termFontSize
oldXAxis = obj%opts%xaxis
oldYAxis = obj%opts%yaxis

! obj_Initiate adds .plt to the file name
CALL obj%opts%SetFilename(filename)
CALL obj%opts%SetOutput(filename//".png")
IF (obj%opts%useDefaultTerm) THEN
  CALL obj%opts%SetTerm(termType="pngcairo")
ELSE
  obj%opts%termType = "pngcairo"
END IF

IF (PRESENT(xlim)) THEN
  xlim0 = xlim
ELSE
  xlim0 = Help_GetDataLim(xDATA)
END IF

IF (PRESENT(ylim)) THEN
  ylim0 = ylim
ELSE
  ylim0 = Help_GetDataLim(yDATA)
END IF

xlabel0 = Input(default="x", option=xlabel)
ylabel0 = Input(default="y", option=ylabel)

CALL obj%opts%SetXlim(xlim0)
CALL obj%opts%SetYlim(ylim0)
CALL obj%opts%SetXLabel(xlabel0)
CALL obj%opts%SetYLabel(ylabel0)
CALL obj%plot(x1=xDATA(:), y1=yDATA(:), ls1="w l")

obj%opts%filename = oldFilename
obj%opts%output = oldOutput
obj%opts%useDefaultTerm = oldUseDefaultTerm
obj%opts%termType = oldTermType
obj%opts%termFont = oldTermFont
obj%opts%termSize = oldTermSize
obj%opts%termFontSize = oldTermFontSize
obj%opts%xaxis = oldXAxis
obj%opts%yaxis = oldYAxis

END PROCEDURE obj_plotData1

!----------------------------------------------------------------------------
!                                                             Help_GetDataLim
!----------------------------------------------------------------------------

! Range of the data, widened by 10 percent on each side. For constant
! data the width is zero; then 10 percent of the value is used, or 0.1
! when the value is zero.
FUNCTION Help_GetDataLim(vals) RESULT(ans)
  REAL(DFP), INTENT(IN) :: vals(:)
  REAL(DFP) :: ans(2)

  REAL(DFP) :: width

  ans = [MINVAL(vals), MAXVAL(vals)]
  width = ans(2) - ans(1)
  IF (width .LE. 0.0_DFP) width = ABS(ans(1))
  IF (width .LE. 0.0_DFP) width = 1.0_DFP
  ans(1) = ans(1) - 0.1_DFP * width
  ans(2) = ans(2) + 0.1_DFP * width

END FUNCTION Help_GetDataLim

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_AddPlot
CHARACTER(*), PARAMETER :: myName = "obj_AddPlot()"

LOGICAL(LGT) :: isok, append0
CHARACTER(:), ALLOCATABLE :: dataFilePath, path
TYPE(String) :: dataFileName0

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

append0 = Input(default=.TRUE., option=append)

dataFileName0 = Input(default="data", option=dataFileName)

isok = SIZE(x) .EQ. SIZE(y)
IF (.NOT. isok) THEN
  CALL e%raiseWarning(modName//'::'//myName//' - '// &
  & '[WARNING] :: x and y have different sizes. Return with doing nothing')
  RETURN
END IF

obj%addPlotCount = obj%addPlotCount + 1

path = PathDir(obj%opts%filename%chars())
dataFilePath = path//"/"//dataFileName0//tostring(obj%addPlotCount)//".csv"

CALL obj%SetPlotCommand(order=obj%addPlotCount, lspec=ls, &
                        axes=axes, &
                        dataBlockName='"'//dataFilePath//'"')

CALL obj%Initiate()

isok = obj%addPlotCount .EQ. 1
IF (isok) THEN
  CALL obj%WritePlotSetup()
  CALL obj%pltfile%WRITE('set datafile separator ","')
  CALL obj%pltfile%WriteBlank()
END IF

! Here datafile is created
CALL Help_WriteDataFile(dataFilePath, x, y)
IF (append0) THEN
  CALL obj%pltfile%WRITE(obj%plotCommand(obj%addPlotCount)%chars(), &
                         advance="NO")
  ! advance="NO" has already written a space
  CALL obj%pltfile%WRITE("\", advance="YES")
ELSE
  CALL obj%pltfile%WRITE(obj%plotCommand(obj%addPlotCount)%chars())
END IF

IF (.NOT. append0) THEN
  obj%addPlotCount = 0
  CALL obj%DEALLOCATE()
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_AddPlot

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE Help_WriteDataFile(fileName, x, y)
  CHARACTER(*), INTENT(IN) :: fileName
  REAL(DFP), INTENT(IN) :: x(:), y(:)

  TYPE(CSVFile_) :: datafile
  INTEGER(I4B) :: ii

  CALL datafile%Initiate(filename=fileName, status="REPLACE", &
                         action="WRITE", delimiter=",")
  CALL datafile%OPEN()

  DO ii = 1, SIZE(x)
    CALL datafile%WRITE([x(ii), y(ii)], orient="ROW")
  END DO

  CALL datafile%DEALLOCATE()

END SUBROUTINE Help_WriteDataFile

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE PlotMethods

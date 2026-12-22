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

SUBMODULE(VTKPlot_Class) StructuredGridMethods
USE GlobalData, ONLY: LGT
USE GridPointUtility, ONLY: MeshGrid
USE VTKFile_Class, ONLY: VTKFile_, VTK_BINARY, VTK_StructuredGrid

IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                                      Plot
!----------------------------------------------------------------------------

MODULE PROCEDURE vts_plot_x1y1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "vts_plot_x1y1()"
#endif
REAL(DFP) :: z(1)
REAL(DFP), ALLOCATABLE :: xx(:, :, :), yy(:, :, :), zz(:, :, :)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

z = 0.0_DFP
CALL MeshGrid(x=xx, y=yy, z=zz, xgv=x, ygv=y, zgv=z)
CALL obj%plot(x=xx, y=yy, z=zz, filename=filename)
DEALLOCATE (xx, yy, zz)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE vts_plot_x1y1

!----------------------------------------------------------------------------
!                                                                      Plot
!----------------------------------------------------------------------------

MODULE PROCEDURE vts_plot_x1y1z1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "vts_plot_x1y1z1()"
#endif
REAL(DFP), ALLOCATABLE :: xx(:, :, :), yy(:, :, :), zz(:, :, :)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL MeshGrid(x=xx, y=yy, z=zz, xgv=x, ygv=y, zgv=z)
CALL obj%plot(x=xx, y=yy, z=zz, filename=filename)
DEALLOCATE (xx, yy, zz)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE vts_plot_x1y1z1

!----------------------------------------------------------------------------
!                                                                      Plot
!----------------------------------------------------------------------------

MODULE PROCEDURE vts_plot_x1y1z1w1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "vts_plot_x1y1z1w1()"
LOGICAL(LGT) :: isok
#endif
INTEGER(I4B) :: nx1, nx2, ny1, ny2, nz1, nz2
TYPE(VTKFile_) :: aVTKfile
REAL(DFP), ALLOCATABLE :: xx(:, :, :), yy(:, :, :), zz(:, :, :)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL MeshGrid(x=xx, y=yy, z=zz, xgv=x, ygv=y, zgv=z)

#ifdef DEBUG_VER
isok = ALL(SHAPE(xx) .EQ. SHAPE(yy)) .AND. ALL(SHAPE(yy) .EQ. SHAPE(zz))
CALL AssertError1(isok, myName, &
                  'Shape of xx, yy, and zz should be the same.')
IF (.NOT. isok) THEN
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

nx1 = 0; nx2 = SIZE(xx, 1) - 1
ny1 = 0; ny2 = SIZE(xx, 2) - 1
nz1 = 0; nz2 = SIZE(xx, 3) - 1

CALL aVTKfile%InitiateVTKFile( &
  filename=filename, &
  mode="NEW", &
  DataFormat=VTK_BINARY, &
  DataStructureType=VTK_StructuredGrid, &
  WholeExtent=[nx1, nx2, ny1, ny2, nz1, nz2])

CALL aVTKfile%WritePiece(extent=[nx1, nx2, ny1, ny2, nz1, nz2])
CALL aVTKfile%WritePoints(x=xx, y=yy, z=zz)

CALL aVTKfile%WriteDataArray( &
  location=String("node"), &
  action=String("open"))

CALL aVTKfile%WriteDataArray( &
  name=String(TRIM(label)), &
  x=w)

CALL aVTKfile%WriteDataArray( &
  location=String("node"), &
  action=String("close"))

CALL aVTKfile%WritePiece()
CALL aVTKfile%DEALLOCATE()

DEALLOCATE (xx, yy, zz)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE vts_plot_x1y1z1w1

!----------------------------------------------------------------------------
!                                                                      Plot
!----------------------------------------------------------------------------

MODULE PROCEDURE vts_plot_x3y3z3w2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "vts_plot_x3y3z3w2()"
LOGICAL(LGT) :: isok
#endif
INTEGER(I4B) :: nx1, nx2, ny1, ny2, nz1, nz2, ii
TYPE(VTKFile_) :: aVTKfile

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = ALL(SHAPE(x) .EQ. SHAPE(y)) .AND. ALL(SHAPE(y) .EQ. SHAPE(z))
CALL AssertError1(isok, myName, &
                  'Shape of x, y, and z should be the same.')
IF (.NOT. isok) THEN
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF

isok = SIZE(label) .EQ. SIZE(w, 2)
CALL AssertError1(isok, myName, &
                  'Size of label should be same as size(w,2).')
IF (.NOT. isok) THEN
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

nx1 = 0; nx2 = SIZE(x, 1) - 1
ny1 = 0; ny2 = SIZE(x, 2) - 1
nz1 = 0; nz2 = SIZE(x, 3) - 1

CALL aVTKfile%InitiateVTKFile( &
  filename=filename, &
  mode="NEW", &
  DataFormat=VTK_BINARY, &
  DataStructureType=VTK_StructuredGrid, &
  WholeExtent=[nx1, nx2, ny1, ny2, nz1, nz2])

CALL aVTKfile%WritePiece(extent=[nx1, nx2, ny1, ny2, nz1, nz2])
CALL aVTKfile%WritePoints(x=x, y=y, z=z)

CALL aVTKfile%WriteDataArray( &
  location=String("node"), &
  action=String("open"))

DO ii = 1, SIZE(w, 2)
  CALL aVTKfile%WriteDataArray( &
    name=label(ii), &
    x=w(:, ii))
END DO

CALL aVTKfile%WriteDataArray( &
  location=String("node"), &
  action=String("close"))

CALL aVTKfile%WritePiece()
CALL aVTKfile%DEALLOCATE()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE vts_plot_x3y3z3w2

!----------------------------------------------------------------------------
!                                                                      Plot
!----------------------------------------------------------------------------

MODULE PROCEDURE vts_plot_x2y2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "vts_plot_x2y2()"
#endif
REAL(DFP), DIMENSION(SIZE(x, 1), SIZE(x, 2), 1) :: xx, yy, zz

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

xx(:, :, 1) = x
yy(:, :, 1) = y
zz = 0.0_DFP
CALL obj%plot(x=xx, y=yy, z=zz, filename=filename)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE vts_plot_x2y2

!----------------------------------------------------------------------------
!                                                                      Plot
!----------------------------------------------------------------------------

MODULE PROCEDURE vts_plot_x2y2w2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "vts_plot_x2y2w2()"
#endif
REAL(DFP), DIMENSION(SIZE(x, 1), SIZE(x, 2), 1) :: xx, yy, zz, ww

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

xx(:, :, 1) = x
yy(:, :, 1) = y
ww(:, :, 1) = w
zz = 0.0_DFP
CALL obj%plot(x=xx, y=yy, z=zz, w=ww, label=label, filename=filename)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE vts_plot_x2y2w2

!----------------------------------------------------------------------------
!                                                                      Plot
!----------------------------------------------------------------------------

MODULE PROCEDURE vts_plot_x2y2w2b
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "vts_plot_x2y2w2b()"
#endif
REAL(DFP), DIMENSION(SIZE(x, 1), SIZE(x, 2), 1) :: xx, yy, zz

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

xx(:, :, 1) = x
yy(:, :, 1) = y
zz = 0.0_DFP
CALL obj%plot(x=xx, y=yy, z=zz, w=w, label=label, filename=filename)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE vts_plot_x2y2w2b

!----------------------------------------------------------------------------
!                                                                      Plot
!----------------------------------------------------------------------------

MODULE PROCEDURE vts_plot_x2y2w3
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "vts_plot_x2y2w3()"
#endif
REAL(DFP), DIMENSION(SIZE(x, 1), SIZE(x, 2), 1) :: xx, yy, zz
REAL(DFP), DIMENSION(SIZE(w, 1), SIZE(w, 2), 1, SIZE(w, 3)) :: ww

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

xx(:, :, 1) = x
yy(:, :, 1) = y
ww(:, :, 1, :) = w
zz = 0.0_DFP
CALL obj%plot(x=xx, y=yy, z=zz, w=ww, label=label, filename=filename)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE vts_plot_x2y2w3

!----------------------------------------------------------------------------
!                                                                      Plot
!----------------------------------------------------------------------------

MODULE PROCEDURE vts_plot_x3y3z3
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "vts_plot_x3y3z3()"
LOGICAL(LGT) :: isok
#endif
INTEGER(I4B) :: nx1, nx2, ny1, ny2, nz1, nz2
TYPE(VTKFile_) :: aVTKfile

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = ALL(SHAPE(x) .EQ. SHAPE(y)) .AND. ALL(SHAPE(y) .EQ. SHAPE(z))
CALL AssertError1(isok, myName, &
                  'Shape of x, y, and z should be the same.')
IF (.NOT. isok) THEN
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

nx1 = 0; nx2 = SIZE(x, 1) - 1
ny1 = 0; ny2 = SIZE(x, 2) - 1
nz1 = 0; nz2 = SIZE(x, 3) - 1
CALL aVTKfile%InitiateVTKFile( &
  filename=filename, &
  mode="NEW", &
  DataFormat=VTK_BINARY, &
  DataStructureType=VTK_StructuredGrid, &
  WholeExtent=[nx1, nx2, ny1, ny2, nz1, nz2])
CALL aVTKfile%WritePiece(extent=[nx1, nx2, ny1, ny2, nz1, nz2])
CALL aVTKfile%WritePoints(x=x, y=y, z=z)
CALL aVTKfile%WritePiece()
CALL aVTKfile%DEALLOCATE()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE vts_plot_x3y3z3

!----------------------------------------------------------------------------
!                                                                      Plot
!----------------------------------------------------------------------------

MODULE PROCEDURE vts_plot_x3y3z3w3
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "vts_plot_x3y3z3w3()"
LOGICAL(LGT) :: isok
#endif
INTEGER(I4B) :: nx1, nx2, ny1, ny2, nz1, nz2
TYPE(VTKFile_) :: aVTKfile
REAL(DFP), ALLOCATABLE :: temp(:)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = ALL(SHAPE(x) .EQ. SHAPE(y)) .AND. ALL(SHAPE(y) .EQ. SHAPE(z))
CALL AssertError1(isok, myName, &
                  'Shape of x, y, and z should be the same.')
IF (.NOT. isok) THEN
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

nx1 = 0; nx2 = SIZE(x, 1) - 1
ny1 = 0; ny2 = SIZE(x, 2) - 1
nz1 = 0; nz2 = SIZE(x, 3) - 1
CALL aVTKfile%InitiateVTKFile( &
  filename=filename, &
  mode="NEW", &
  DataFormat=VTK_BINARY, &
  DataStructureType=VTK_StructuredGrid, &
  WholeExtent=[nx1, nx2, ny1, ny2, nz1, nz2])
CALL aVTKfile%WritePiece(extent=[nx1, nx2, ny1, ny2, nz1, nz2])
CALL aVTKfile%WritePoints(x=x, y=y, z=z)

CALL aVTKfile%WriteDataArray( &
  location=String("node"), &
  action=String("open"))

temp = RESHAPE(w, [SIZE(w)])
CALL aVTKfile%WriteDataArray( &
  name=String(TRIM(label)), &
  x=temp)
IF (ALLOCATED(temp)) DEALLOCATE (temp)

CALL aVTKfile%WriteDataArray( &
  location=String("node"), &
  action=String("close"))

CALL aVTKfile%WritePiece()
CALL aVTKfile%DEALLOCATE()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE vts_plot_x3y3z3w3

!----------------------------------------------------------------------------
!                                                                      Plot
!----------------------------------------------------------------------------

MODULE PROCEDURE vts_plot_x3y3z3w4
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "vts_plot_x3y3z3w4()"
LOGICAL(LGT) :: isok
#endif
INTEGER(I4B) :: nx1, nx2, ny1, ny2, nz1, nz2, ii
TYPE(VTKFile_) :: aVTKfile
REAL(DFP), ALLOCATABLE :: temp(:)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = ALL(SHAPE(x) .EQ. SHAPE(y)) .AND. ALL(SHAPE(y) .EQ. SHAPE(z))
CALL AssertError1(isok, myName, &
                  'Shape of x, y, and z should be the same.')
IF (.NOT. isok) THEN
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF

isok = SIZE(label) .EQ. SIZE(w, 4)
CALL AssertError1(isok, myName, &
                  'The size of label should be same as size(w, 4)')
IF (.NOT. isok) THEN
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

nx1 = 0; nx2 = SIZE(x, 1) - 1
ny1 = 0; ny2 = SIZE(x, 2) - 1
nz1 = 0; nz2 = SIZE(x, 3) - 1

CALL aVTKfile%InitiateVTKFile( &
  filename=filename, &
  mode="NEW", &
  DataFormat=VTK_BINARY, &
  DataStructureType=VTK_StructuredGrid, &
  WholeExtent=[nx1, nx2, ny1, ny2, nz1, nz2])

CALL aVTKfile%WritePiece(extent=[nx1, nx2, ny1, ny2, nz1, nz2])
CALL aVTKfile%WritePoints(x=x, y=y, z=z)

CALL aVTKfile%WriteDataArray( &
  location=String("node"), &
  action=String("open"))

DO ii = 1, SIZE(label)
  temp = RESHAPE(w(:, :, :, ii), [SIZE(x)])
  CALL aVTKfile%WriteDataArray( &
    name=String(label(ii)%chars()), &
    x=temp)
END DO

IF (ALLOCATED(temp)) DEALLOCATE (temp)

CALL aVTKfile%WriteDataArray( &
  location=String("node"), &
  action=String("close"))

CALL aVTKfile%WritePiece()
CALL aVTKfile%DEALLOCATE()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE vts_plot_x3y3z3w4

!----------------------------------------------------------------------------
!                                                                      Plot
!----------------------------------------------------------------------------

MODULE PROCEDURE vts_plot_x1y1f
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "vts_plot_x1y1f()"
#endif
REAL(DFP), ALLOCATABLE :: xx(:, :, :), yy(:, :, :), zz(:, :, :)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL MeshGrid(x=xx, y=yy, z=zz, xgv=x, ygv=y, zgv=[0.0_DFP])
CALL obj%plot(x=xx, y=yy, z=zz, f=f, filename=filename)
DEALLOCATE (xx, yy, zz)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE vts_plot_x1y1f

!----------------------------------------------------------------------------
!                                                                      Plot
!----------------------------------------------------------------------------

MODULE PROCEDURE vts_plot_x2y2f
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "vts_plot_x2y2f()"
#endif
REAL(DFP), DIMENSION(SIZE(x, 1), SIZE(x, 2), 1) :: xx, yy, zz

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

xx(:, :, 1) = x
yy(:, :, 1) = y
zz = 0.0_DFP
CALL obj%plot(x=xx, y=yy, z=zz, f=f, filename=filename)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE vts_plot_x2y2f

!----------------------------------------------------------------------------
!                                                                      Plot
!----------------------------------------------------------------------------

MODULE PROCEDURE vts_plot_x3y3z3f
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "vts_plot_x3y3z3f()"
LOGICAL(LGT) :: isok
#endif
REAL(DFP) :: arg(3)
REAL(DFP), DIMENSION(SIZE(x, 1), SIZE(x, 2), SIZE(x, 3)) :: func
INTEGER(I4B) :: nx1, nx2, ny1, ny2, nz1, nz2, ii, jj, kk
TYPE(VTKFile_) :: aVTKfile
PROCEDURE(iface_SpaceFunction), POINTER :: f0

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = ASSOCIATED(f)
CALL AssertError1(isok, myName, &
                  'function is not associated')
IF (.NOT. isok) THEN
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF

isok = ALL(SHAPE(x) .EQ. SHAPE(y)) .AND. ALL(SHAPE(y) .EQ. SHAPE(z))
CALL AssertError1(isok, myName, &
                  'Shape of x, y, and z should be the same.')
IF (.NOT. isok) THEN
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

! gfortran loses the interface of the dummy procedure f in a MODULE
! PROCEDURE body and calls it without the array descriptor of arg.
! A local pointer with the explicit interface avoids this (#1188).
f0 => f

nx1 = 0; nx2 = SIZE(x, 1) - 1
ny1 = 0; ny2 = SIZE(x, 2) - 1
nz1 = 0; nz2 = SIZE(x, 3) - 1

CALL aVTKfile%InitiateVTKFile( &
  filename=filename, &
  mode="NEW", &
  DataFormat=VTK_BINARY, &
  DataStructureType=VTK_StructuredGrid, &
  WholeExtent=[nx1, nx2, ny1, ny2, nz1, nz2])

CALL aVTKfile%WritePiece(extent=[nx1, nx2, ny1, ny2, nz1, nz2])
CALL aVTKfile%WritePoints(x=x, y=y, z=z)

CALL aVTKfile%WriteDataArray( &
  location=String("node"), &
  action=String("open"))

DO kk = 1, SIZE(x, 3)
  DO jj = 1, SIZE(x, 2)
    DO ii = 1, SIZE(x, 1)
      arg(1) = x(ii, jj, kk)
      arg(2) = y(ii, jj, kk)
      arg(3) = z(ii, jj, kk)
      func(ii, jj, kk) = f0(arg)
    END DO
  END DO
END DO

CALL aVTKfile%WriteDataArray( &
  name=String("f"), &
  x=func, &
  numberOfComponents=1)

CALL aVTKfile%WriteDataArray( &
  location=String("node"), &
  action=String("close"))

CALL aVTKfile%WritePiece()
CALL aVTKfile%DEALLOCATE()
f0 => NULL()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE vts_plot_x3y3z3f

!----------------------------------------------------------------------------
!                                                                      Plot
!----------------------------------------------------------------------------

MODULE PROCEDURE vts_surface_x1y1f
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "vts_surface_x1y1f()"
#endif
REAL(DFP), ALLOCATABLE :: xx(:, :, :), yy(:, :, :), zz(:, :, :)
REAL(DFP) :: arg(3)
INTEGER(I4B) :: ii, jj, kk
PROCEDURE(iface_SpaceFunction), POINTER :: f0

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

! gfortran loses the interface of the dummy procedure f in a MODULE
! PROCEDURE body and calls it without the array descriptor of arg.
! A local pointer with the explicit interface avoids this (#1188).
f0 => f

CALL MeshGrid(x=xx, y=yy, z=zz, xgv=x, ygv=y, zgv=[0.0_DFP])

DO kk = 1, SIZE(xx, 3)
  DO jj = 1, SIZE(xx, 2)
    DO ii = 1, SIZE(xx, 1)
      arg(1) = xx(ii, jj, kk)
      arg(2) = yy(ii, jj, kk)
      arg(3) = zz(ii, jj, kk)
      zz(ii, jj, kk) = f0(arg)
    END DO
  END DO
END DO

CALL obj%plot(x=xx, y=yy, z=zz, filename=filename)
DEALLOCATE (xx, yy, zz)
f0 => NULL()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE vts_surface_x1y1f

!----------------------------------------------------------------------------
!                                                                      Plot
!----------------------------------------------------------------------------

MODULE PROCEDURE vts_surface_x2y2f
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "vts_surface_x2y2f()"
#endif
REAL(DFP), DIMENSION(SIZE(x, 1), SIZE(x, 2), 1) :: xx, yy, zz
REAL(DFP) :: arg(3)
INTEGER(I4B) :: ii, jj, kk
PROCEDURE(iface_SpaceFunction), POINTER :: f0

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

! gfortran loses the interface of the dummy procedure f in a MODULE
! PROCEDURE body and calls it without the array descriptor of arg.
! A local pointer with the explicit interface avoids this (#1188).
f0 => f

xx(:, :, 1) = x
yy(:, :, 1) = y
! f gets the point [x, y, 0], as in vts_surface_x1y1f (#1184).
zz = 0.0_DFP
DO kk = 1, SIZE(xx, 3)
  DO jj = 1, SIZE(xx, 2)
    DO ii = 1, SIZE(xx, 1)
      arg(1) = xx(ii, jj, kk)
      arg(2) = yy(ii, jj, kk)
      arg(3) = zz(ii, jj, kk)
      zz(ii, jj, kk) = f0(arg)
    END DO
  END DO
END DO
CALL obj%plot(x=xx, y=yy, z=zz, filename=filename)
f0 => NULL()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE vts_surface_x2y2f

!----------------------------------------------------------------------------
!                                                              Include error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE StructuredGridMethods

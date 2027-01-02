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

!> author: Shion Shimizu
! date: 2026-12-01
! summary: Implementation of the input and output methods of
!   `MaterialPointProperty_`
!
! The group of the hdf5 file holds the datasets of the field, as the parent
! class writes them, and `IntR1/nips` (the points of every element). One
! group `material<i>` per solid material holds its model and the names of
! the parameters. It also holds which values vary and its first point with
! the values there.

SUBMODULE(MaterialPointProperty_Class) IOMethods
USE BaseType, ONLY: math => TypeMathOpt
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: ToString
USE ExceptionHandler_Class, ONLY: e

IMPLICIT NONE

! not only in a debug build: RaiseOldFile raises its error always
CHARACTER(*), PARAMETER :: modName = "MaterialPointProperty_Class"

CONTAINS

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Display
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Display()"
#endif

INTEGER(I4B) :: imat

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL Display(msg, unitNo=unitNo)
CALL Display(obj%IsInitiated(), "isInitiated: ", unitNo=unitNo)
IF (.NOT. ALLOCATED(obj%mat)) THEN
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

mat_loop: DO imat = 1, SIZE(obj%mat)
  CALL Display(obj%mat(imat)%matName%chars()//": model "// &
               obj%mat(imat)%modelName%chars()//", "// &
               ToString(obj%mat(imat)%tProps)//" parameters", &
               unitNo=unitNo)
  CALL Display(obj%IsVarying(imat), "  varies in space: ", unitNo=unitNo)
  IF (ALLOCATED(obj%mat(imat)%firstValue)) THEN
    CALL Display(obj%mat(imat)%firstValue, "  values at the first point: ", &
                 unitNo=unitNo)
  END IF
END DO mat_loop

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Display

!----------------------------------------------------------------------------
!                                                                     Export
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Export
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Export()"
#endif

CHARACTER(:), ALLOCATABLE :: g, mg
INTEGER(I4B) :: imat

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

g = GroupPath(group)
CALL obj%MeshField_%Export(hdf5=hdf5, group=g(1:LEN(g) - 1))
CALL hdf5%WRITE(dsetname=g//"IntR0/tMaterials", vals=SIZE(obj%mat))
CALL hdf5%WRITE(dsetname=g//"IntR1/nips", vals=obj%nips)

mat_loop: DO imat = 1, SIZE(obj%mat)
  mg = g//"material"//ToString(imat)//"/"
  CALL hdf5%WRITE(dsetname=mg//"StringR0/modelName", &
                  vals=obj%mat(imat)%modelName)
  CALL hdf5%WRITE(dsetname=mg//"StringR1/propName", &
                  vals=obj%mat(imat)%propName)
  CALL hdf5%WRITE(dsetname=mg//"BoolR0/isInputVarying", &
                  vals=obj%mat(imat)%isInputVarying)
  CALL hdf5%WRITE(dsetname=mg//"BoolR0/isPropsVarying", &
                  vals=obj%mat(imat)%isPropsVarying)
  CALL hdf5%WRITE(dsetname=mg//"RealR1/firstPoint", &
                  vals=obj%mat(imat)%firstPoint)
  CALL hdf5%WRITE(dsetname=mg//"RealR1/firstValue", &
                  vals=obj%mat(imat)%firstValue)
END DO mat_loop

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Export

!----------------------------------------------------------------------------
!                                                                ImportProps
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ImportProps
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ImportProps()"
#endif

CHARACTER(:), ALLOCATABLE :: g
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = ALLOCATED(obj%mat)
CALL AssertError1(isok, myName, "call SetMaterials first.")
#endif

g = GroupPath(group)
isok = IsSameMaterials(obj=obj, hdf5=hdf5, g=g)

IF (isok) THEN
  CALL ElementMaterial(obj=obj, mesh=mesh)
  isok = IsSamePoints(obj=obj, hdf5=hdf5, g=g, nips=nips)
END IF

IF (isok) THEN
  CALL ReadField(obj=obj, hdf5=hdf5, g=g, mesh=mesh)
  CALL CheckFirstPoint(obj=obj, materials=materials, &
                       source=FileGroup(hdf5, g))
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ImportProps

!----------------------------------------------------------------------------
!                                                                     IMPORT
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Import
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Import()"
#endif

CHARACTER(:), ALLOCATABLE :: g
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = ALLOCATED(obj%mat)
CALL AssertError1(isok, myName, "call SetMaterials first.")
#endif

g = GroupPath(group)
isok = IsSameMaterials(obj=obj, hdf5=hdf5, g=g)
IF (isok) THEN
  IF (PRESENT(mesh)) CALL ElementMaterial(obj=obj, mesh=mesh)
  CALL ReadField(obj=obj, hdf5=hdf5, g=g, mesh=mesh)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Import

!----------------------------------------------------------------------------
!                                                                  GroupPath
!----------------------------------------------------------------------------

!> The group with a slash at the end

FUNCTION GroupPath(group) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: group
  CHARACTER(:), ALLOCATABLE :: ans

  ans = TRIM(group)
  IF (LEN(ans) .EQ. 0) THEN
    ans = "/"
  ELSE IF (ans(LEN(ans):LEN(ans)) .NE. "/") THEN
    ans = ans//"/"
  END IF
END FUNCTION GroupPath

!----------------------------------------------------------------------------
!                                                                  FileGroup
!----------------------------------------------------------------------------

!> The group and the name of the hdf5 file, for the messages

FUNCTION FileGroup(hdf5, g) RESULT(ans)
  TYPE(HDF5File_), INTENT(IN) :: hdf5
  CHARACTER(*), INTENT(IN) :: g
  CHARACTER(:), ALLOCATABLE :: ans

  TYPE(String) :: fileName, fileExt

  fileName = hdf5%GetFileName()
  fileExt = hdf5%GetFileExt()
  ans = "group "//g//" of the hdf5 file "//fileName%chars()// &
        fileExt%chars()
END FUNCTION FileGroup

!----------------------------------------------------------------------------
!                                                               RaiseOldFile
!----------------------------------------------------------------------------

!> Configuration error: the hdf5 file does not fit the solid materials or
! the mesh, for the reason `msg`

SUBROUTINE RaiseOldFile(msg)
  CHARACTER(*), INTENT(IN) :: msg

  CHARACTER(*), PARAMETER :: myName = "RaiseOldFile()"

  ! no [START]/[END] messages: a body of at most 3 statements

  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    '[CONFIG ERROR] :: '//msg//'. The file is out of '// &
                    'date. Write it again, for example with a new '// &
                    'pre-processing run.')
END SUBROUTINE RaiseOldFile

!----------------------------------------------------------------------------
!                                                            IsSameMaterials
!----------------------------------------------------------------------------

!> True if the group has the field and as many materials, and each material
! has the same model, the same names of the parameters and the same kind of
! inputs. A configuration error otherwise.

FUNCTION IsSameMaterials(obj, hdf5, g) RESULT(ans)
  CLASS(MaterialPointProperty_), INTENT(IN) :: obj
  TYPE(HDF5File_), INTENT(INOUT) :: hdf5
  CHARACTER(*), INTENT(IN) :: g
  LOGICAL(LGT) :: ans

  INTEGER(I4B) :: tMaterials, imat

  ! the old files of the kernels have the field in the subgroup props
  ans = hdf5%PathExists(g//"IntR1/nips") .AND. &
        hdf5%PathExists(g//"StringR0/fieldType")
  IF (.NOT. ans) THEN
    CALL RaiseOldFile("no parameters in "//FileGroup(hdf5, g))
    RETURN
  END IF

  CALL hdf5%READ(dsetname=g//"IntR0/tMaterials", vals=tMaterials)
  ans = tMaterials .EQ. SIZE(obj%mat)

  mat_loop: DO imat = 1, SIZE(obj%mat)
    IF (.NOT. ans) EXIT mat_loop
    ans = IsSameRecord(hdf5=hdf5, mg=g//"material"//ToString(imat)//"/", &
                       rec=obj%mat(imat))
  END DO mat_loop

  IF (.NOT. ans) THEN
    CALL RaiseOldFile("the materials, their models, the names of the "// &
                      "parameters or the properties that vary in space "// &
                      "differ from the ones in "//FileGroup(hdf5, g))
  END IF
END FUNCTION IsSameMaterials

!----------------------------------------------------------------------------
!                                                               IsSameRecord
!----------------------------------------------------------------------------

!> True if the group of a material in the file has the model, the names of
! the parameters and the kind of inputs of the record

FUNCTION IsSameRecord(hdf5, mg, rec) RESULT(ans)
  TYPE(HDF5File_), INTENT(INOUT) :: hdf5
  CHARACTER(*), INTENT(IN) :: mg
  TYPE(MaterialPointRecord_), INTENT(IN) :: rec
  LOGICAL(LGT) :: ans

  LOGICAL(LGT) :: isInputVarying
  TYPE(String) :: astr
  TYPE(String), ALLOCATABLE :: names(:)

  CALL hdf5%READ(dsetname=mg//"StringR0/modelName", vals=astr)
  CALL hdf5%READ(dsetname=mg//"StringR1/propName", vals=names)
  CALL hdf5%READ(dsetname=mg//"BoolR0/isInputVarying", vals=isInputVarying)
  ans = TRIM(astr%chars()) .EQ. TRIM(rec%modelName%chars()) .AND. &
        IsSameStrings(names, rec%propName) .AND. &
        (isInputVarying .EQV. rec%isInputVarying)
END FUNCTION IsSameRecord

!----------------------------------------------------------------------------
!                                                              IsSameStrings
!----------------------------------------------------------------------------

!> Two lists of strings are the same if they have the same size and the
! same strings, without trailing blanks

FUNCTION IsSameStrings(a, b) RESULT(ans)
  TYPE(String), INTENT(IN) :: a(:), b(:)
  LOGICAL(LGT) :: ans

  INTEGER(I4B) :: ii

  ans = SIZE(a) .EQ. SIZE(b)
  IF (.NOT. ans) RETURN
  str_loop: DO ii = 1, SIZE(a)
    ans = ans .AND. (TRIM(a(ii)%chars()) .EQ. TRIM(b(ii)%chars()))
  END DO str_loop
END FUNCTION IsSameStrings

!----------------------------------------------------------------------------
!                                                               IsSamePoints
!----------------------------------------------------------------------------

!> True if the points of the elements in the file are those of the mesh:
! `nips(iel)` points for an element with a solid material, none for the
! other elements; a configuration error otherwise

FUNCTION IsSamePoints(obj, hdf5, g, nips) RESULT(ans)
  CLASS(MaterialPointProperty_), INTENT(IN) :: obj
  TYPE(HDF5File_), INTENT(INOUT) :: hdf5
  CHARACTER(*), INTENT(IN) :: g
  INTEGER(I4B), INTENT(IN) :: nips(:)
  LOGICAL(LGT) :: ans

  INTEGER(I4B) :: iel, expected
  INTEGER(I4B), ALLOCATABLE :: fileNips(:)

  CALL hdf5%READ(dsetname=g//"IntR1/nips", vals=fileNips)
  ans = SIZE(fileNips) .EQ. SIZE(obj%elemMat) .AND. &
        SIZE(nips) .EQ. SIZE(obj%elemMat)

  iel_loop: DO iel = 1, SIZE(obj%elemMat)
    IF (.NOT. ans) EXIT iel_loop
    expected = 0
    IF (obj%elemMat(iel) .GT. 0) expected = nips(iel)
    ans = fileNips(iel) .EQ. expected
  END DO iel_loop

  IF (.NOT. ans) THEN
    CALL RaiseOldFile("the elements or their quadrature points differ "// &
                      "from the ones in "//FileGroup(hdf5, g))
  END IF
END FUNCTION IsSamePoints

!----------------------------------------------------------------------------
!                                                                  ReadField
!----------------------------------------------------------------------------

!> Read the field, the points of the elements and the values of the records

SUBROUTINE ReadField(obj, hdf5, g, mesh)
  CLASS(MaterialPointProperty_), INTENT(INOUT) :: obj
  TYPE(HDF5File_), INTENT(INOUT) :: hdf5
  CHARACTER(*), INTENT(IN) :: g
  CLASS(AbstractMesh_), TARGET, OPTIONAL, INTENT(IN) :: mesh

  INTEGER(I4B) :: imat

  ! the parent component: IMPORT deallocates the field, not the records
  CALL obj%MeshField_%IMPORT(hdf5=hdf5, group=g(1:LEN(g) - 1), mesh=mesh)
  CALL hdf5%READ(dsetname=g//"IntR1/nips", vals=obj%nips)

  mat_loop: DO imat = 1, SIZE(obj%mat)
    CALL ReadRecord(hdf5=hdf5, mg=g//"material"//ToString(imat)//"/", &
                    rec=obj%mat(imat))
  END DO mat_loop
END SUBROUTINE ReadField

!----------------------------------------------------------------------------
!                                                                 ReadRecord
!----------------------------------------------------------------------------

!> Which values of a material vary, and its first point with its values

SUBROUTINE ReadRecord(hdf5, mg, rec)
  TYPE(HDF5File_), INTENT(INOUT) :: hdf5
  CHARACTER(*), INTENT(IN) :: mg
  TYPE(MaterialPointRecord_), INTENT(INOUT) :: rec

  REAL(DFP), ALLOCATABLE :: xij(:)

  CALL hdf5%READ(dsetname=mg//"BoolR0/isPropsVarying", &
                 vals=rec%isPropsVarying)
  CALL hdf5%READ(dsetname=mg//"RealR1/firstValue", vals=rec%firstValue)
  CALL hdf5%READ(dsetname=mg//"RealR1/firstPoint", vals=xij)
  rec%firstPoint = xij(1:3)
  DEALLOCATE (xij)
END SUBROUTINE ReadRecord

!----------------------------------------------------------------------------
!                                                              Include error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE IOMethods

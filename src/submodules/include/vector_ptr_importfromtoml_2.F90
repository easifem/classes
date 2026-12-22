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
!

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-06
! summary: This macro is used for importing a vector of pointers
!
! Changes:
!   - 2026-12-22: printToml prints each table of the array. Before,
!     it was ignored (#964).
!
! Example Interface is given below
!
! MODULE SUBROUTINE obj_ImportFromToml2( &
!   obj, tomlName, afile, filename, printToml)
!   TYPE(GmshPointPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
!   CHARACTER(*), INTENT(IN) :: tomlName
!   TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
!   CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
!   LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
! END SUBROUTINE obj_ImportFromToml2
!
! In the submodule you should define myName in dver
!
! Submodule should contain the following use statements
!
! USE BaseType, ONLY: math => TypeMathOpt
! USE Display_Method, ONLY: Display
! USE Display_Method, ONLY: ToString
! USE tomlf, ONLY: toml_get => get_value
! USE tomlf, ONLY: toml_len => len
! USE tomlf, ONLY: toml_array
! USE tomlf, ONLY: toml_serialize
! USE TomlUtility, ONLY: GetValue
!
! If printToml is present and true, each table of the array tomlName
! is printed on the screen. toml_serialize cannot print an array of
! tables as a whole: it stops with a segmentation fault.
!
! Make sure to define _IMPORT_FROM_TOML_ in the calling program
! For example GmshPointImportFromToml

LOGICAL(LGT) :: isok
TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_array), POINTER :: array
TYPE(toml_table), POINTER :: node
INTEGER(I4B) :: origin, stat, ii

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL GetValue(table=table, afile=afile, filename=filename)

#ifdef DEBUG_VER
isok = ALLOCATED(table)
CALL AssertError1(isok, myName, "table is not allocated from GetValue")
#endif

isok = PRESENT(printToml)
IF (isok) isok = printToml
IF (isok) THEN
  array => NULL()
  CALL toml_get(table, tomlName, array, origin=origin, &
                requested=math%no, stat=stat)
  isok = ASSOCIATED(array)
  IF (isok) THEN
    DO ii = 1, toml_len(array)
      node => NULL()
      CALL toml_get(array, ii, node, stat=stat)
      IF (ASSOCIATED(node)) &
        CALL Display(toml_serialize(node), "toml config = "//tomlName// &
                     "("//ToString(ii)//")"//NEW_LINE('a'))
    END DO
  END IF
  node => NULL()
  array => NULL()
END IF

CALL _IMPORT_FROM_TOML_( &
  obj=obj, table=table, tomlName=tomlName)

DEALLOCATE (table)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

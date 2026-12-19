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

#ifdef DEBUG_VER
!----------------------------------------------------------------------------
!                                                             CheckPropNames
!----------------------------------------------------------------------------

!> Every material is associated and has every property `propNames(:)`,
! and every such function is scalar, constant or a function of space
! (Initiate8, Set8)

SUBROUTINE CheckPropNames(material, propNames, myName)
  CLASS(AbstractMaterialPointer_), INTENT(INOUT) :: material(:)
  TYPE(String), INTENT(IN) :: propNames(:)
  CHARACTER(*), INTENT(IN) :: myName

  TYPE(UserFunction_), POINTER :: func
  INTEGER(I4B) :: imat, kk, argType
  LOGICAL(LGT) :: isok

  mat_loop: DO imat = 1, SIZE(material)
    isok = ASSOCIATED(material(imat)%ptr)
    CALL AssertError1(isok, myName, 'material('//ToString(imat)// &
                      ')%ptr is not associated')
    IF (.NOT. isok) RETURN

    prop_loop: DO kk = 1, SIZE(propNames)
      isok = material(imat)%ptr%IsMaterialPresent(propNames(kk)%chars())
      CALL AssertError1(isok, myName, 'property '//propNames(kk)%chars() &
                        //' not found in material('//ToString(imat)//')')
      IF (.NOT. isok) CYCLE prop_loop

      func => material(imat)%ptr%GetMaterialPointer(propNames(kk)%chars())
      isok = func%GetReturnType() .EQ. fevaropt%scalar
      CALL AssertError1(isok, myName, 'property '//propNames(kk)%chars() &
                        //' of material('//ToString(imat)// &
                        ') should be scalar')
      argType = func%GetArgType()
      isok = argType .EQ. fevaropt%constant .OR. &
             argType .EQ. fevaropt%space
      CALL AssertError1(isok, myName, 'property '//propNames(kk)%chars() &
                        //' of material('//ToString(imat)// &
                        ') should be constant or a function of space')
    END DO prop_loop
  END DO mat_loop
  func => NULL()
END SUBROUTINE CheckPropNames
#endif

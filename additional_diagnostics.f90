! $Id$
!
!  Special module that defines additional diagnostics
!
!  17-Feb-2026: Kishore G. Coded.
!
!** AUTOMATIC CPARAM.INC GENERATION ****************************
! Declare (for generation of special_dummies.inc) the number of f array
! variables and auxiliary variables added by this module
!
! CPARAM logical, parameter :: lspecial = .true.
!
! MVAR CONTRIBUTION 0
! MAUX CONTRIBUTION 0
!
!***************************************************************
!
module Special
!
  use Cdata
  use General, only: keep_compiler_quiet
  use Messages, only: svn_id, fatal_error
!
  implicit none
!
  include './special.h'
!
! Diagnostic variables
!
! dl is the material line element (which we compute as abs(B)/rho)
  integer :: idiag_dl2lm=0; idiag_dl4lm=0; idiag_dl6lm=0; idiag_dl8lm=0
  integer :: idiag_dl10lm=0; idiag_dl12lm=0
!
  contains
!***********************************************************************
  subroutine pencil_criteria_special
!
    lpenc_diagnos(i_b2)=.true.
    lpenc_diagnos(i_rho1)=.true.
!
  endsubroutine pencil_criteria_special
!***********************************************************************
  subroutine dspecial_dt(f,df,p)
!
    real, dimension (mx,my,mz,mfarray) :: f
    real, dimension (mx,my,mz,mvar) :: df
    type (pencil_case) :: p
!
    intent(in) :: f,p
    intent(inout) :: df
!
    call calc_diagnostics_special(f,p)
    call keep_compiler_quiet(df)
!
  endsubroutine dspecial_dt
!***********************************************************************
  subroutine calc_diagnostics_special(f,p)
!
    use Diagnostics
!
    real, dimension(mx,my,mz,mfarray) :: f
    type (pencil_case) :: p
!
    real, dimension(nx) :: br2
!
    if (.not.ldiagnos) return
!
    call keep_compiler_quiet(f)
!
    if (idiag_dl2lm/=0 .or. idiag_dl4lm/=0 .or. idiag_dl6lm/=0 .or. &
      idiag_dl8lm/=0 .or. idiag_dl10lm/=0  .or. idiag_dl12lm/=0 &
      ) then
      br2 = p%b2*p%rho1**2
      call sum_mn_name(br2, idiag_dl2lm, llog10=.true.)
      call sum_mn_name(br2**2, idiag_dl4lm, llog10=.true.)
      call sum_mn_name(br2**3, idiag_dl6lm, llog10=.true.)
      call sum_mn_name(br2**4, idiag_dl8lm, llog10=.true.)
      call sum_mn_name(br2**5, idiag_dl10lm, llog10=.true.)
      call sum_mn_name(br2**6, idiag_dl12lm, llog10=.true.)
    endif
!
  endsubroutine calc_diagnostics_special
!***********************************************************************
  subroutine rprint_special(lreset,lwrite)
!
    use Diagnostics
!
    logical :: lreset,lwrite
    integer :: iname
!
    if (lreset) then
      idiag_dl2lm=0
      idiag_dl4lm=0
      idiag_dl6lm=0
      idiag_dl8lm=0
      idiag_dl10lm=0
      idiag_dl12lm=0
    endif
!
    do iname=1,nname
      call parse_name(iname,cname(iname),cform(iname),'dl2lm',idiag_dl2lm)
      call parse_name(iname,cname(iname),cform(iname),'dl4lm',idiag_dl4lm)
      call parse_name(iname,cname(iname),cform(iname),'dl6lm',idiag_dl6lm)
      call parse_name(iname,cname(iname),cform(iname),'dl8lm',idiag_dl8lm)
      call parse_name(iname,cname(iname),cform(iname),'dl10lm',idiag_dl10lm)
      call parse_name(iname,cname(iname),cform(iname),'dl12lm',idiag_dl12lm)
    enddo
!
  endsubroutine rprint_special
!********************************************************************
!************        DO NOT DELETE THE FOLLOWING       **************
!********************************************************************
!**  This is an automatically generated include file that creates  **
!**  copies dummy routines from nospecial.f90 for any Special      **
!**  routines not implemented in this file                         **
!**                                                                **
  include './special_dummies.inc'
!********************************************************************
endmodule Special

! $Id$
!
!  Special module that damps the vector potential above a configurable depth.
!
!  16-Jun-2025: Kishore G. Coded.
!  13-Oct-2025: Kishore G. Added diagnostics for the energy removed by the damping function.
!  18-Oct-2025: Kishore G. Added aa as requested diagnostic pencil.
!  19-Oct-2025: Kishore G. Fixed dimensions of gtau1_prof; called calc_diagnostics_special in dspecial_dt; add intents.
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
  use Cparam
  use Cdata
  use General, only: keep_compiler_quiet
  use Messages, only: svn_id, fatal_error, not_implemented
!
  implicit none
!
  include 'special.h'
!
  real :: spl_z=0 !depth above which to damp
  real :: spl_tau1=1 !inverse timescale to damp vector potential over
  real :: spl_w=0 !width over which the damping should be turned on
!
  integer :: idiag_edampaamz=0    !XYAVG_DOC: magnetic energy injected by the damping function
!
  real, dimension (mz) :: tau1_prof
  real, dimension (nz) :: gtau1_prof
!
! run parameters
  namelist /special_run_pars/ &
    spl_z, spl_tau1, spl_w
!
  contains
! !***********************************************************************
    subroutine initialize_special(f)
!
      use Deriv, only: der_z
      use Sub, only: step
!
      real, dimension (mx,my,mz,mfarray), intent(in) :: f
!
      tau1_prof = spl_tau1 * step(z, spl_z, spl_w)
      call der_z(tau1_prof, gtau1_prof)
!
    endsubroutine initialize_special
!***********************************************************************
    subroutine pencil_criteria_special
!
      lpenc_requested(i_aa)=.true.
!
      if (idiag_edampaamz/=0) then
        lpenc_diagnos(i_aa)=.true.
        lpenc_diagnos(i_bb)=.true.
        lpenc_diagnos(i_b2)=.true.
      endif
!
    endsubroutine pencil_criteria_special
!***********************************************************************
    subroutine read_special_run_pars(iostat)
!
      use File_io, only: parallel_unit
!
      integer, intent(out) :: iostat
!
      read(parallel_unit, NML=special_run_pars, IOSTAT=iostat)
!
    endsubroutine read_special_run_pars
!***********************************************************************
    subroutine write_special_run_pars(unit)
!
      integer, intent(in) :: unit
!
      write(unit, NML=special_run_pars)
!
    endsubroutine write_special_run_pars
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
!
    endsubroutine dspecial_dt
!***********************************************************************
    subroutine special_calc_magnetic(f,df,p)
!
      real, dimension (mx,my,mz,mfarray), intent(in) :: f
      real, dimension (mx,my,mz,mvar), intent(inout) :: df
      type (pencil_case), intent(in) :: p
!
      call keep_compiler_quiet(f)
!
      df(l1:l2,m,n,iax) = df(l1:l2,m,n,iax) - tau1_prof(n)*p%aa(:,1)
      df(l1:l2,m,n,iay) = df(l1:l2,m,n,iay) - tau1_prof(n)*p%aa(:,2)
      df(l1:l2,m,n,iaz) = df(l1:l2,m,n,iaz) - tau1_prof(n)*p%aa(:,3)
!
    endsubroutine special_calc_magnetic
!***********************************************************************
    subroutine calc_diagnostics_special(f,p)
!
      use Diagnostics
!
      real, dimension(mx,my,mz,mvar), intent(in) :: f
      type (pencil_case), intent(in) :: p
!
      if (l1davgfirst) then
        call xysum_mn_name_z(&
          - mu01*p%b2*tau1_prof(n) &
          - mu01*(p%aa(:,1)*p%bb(:,2) - p%aa(:,2)*p%bb(:,1))*gtau1_prof(n-n1+1) &
          ,idiag_edampaamz)
      endif
!
    endsubroutine calc_diagnostics_special
!***********************************************************************
    subroutine rprint_special(lreset,lwrite)
!
      use Diagnostics, only: parse_name
!
      logical, intent(in) :: lreset,lwrite
!
      integer :: inamez
!
      if (lreset) then
        idiag_edampaamz=0
      endif
!
      do inamez=1,nnamez
        call parse_name(inamez,cnamez(inamez),cformz(inamez),&
          'edampaamz',idiag_edampaamz)
      enddo
!
    endsubroutine rprint_special
!***********************************************************************
!************        DO NOT DELETE THE FOLLOWING       **************
!********************************************************************
!**  This is an automatically generated include file that creates  **
!**  copies dummy routines from nospecial.f90 for any Special      **
!**  routines not implemented in this file                         **
!**                                                                **
    include 'special_dummies.inc'
!********************************************************************
endmodule Special

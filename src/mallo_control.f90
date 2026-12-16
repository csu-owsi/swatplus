      subroutine mallo_control (imallo)
      
      use manure_allocation_module
      use hru_module
      use basin_module
      use time_module
      use plant_module
      use soil_module
      use organic_mineral_mass_module
      use conditional_module
      use mgt_operations_module, only : chemapp_db
      
      implicit none 
      
      !external :: actions, conditions, pl_fert
      external :: actions, conditions, pl_manure

      integer, intent (in) :: imallo     !water allocation object number
      integer :: itrn = 0                   !water demand object number
      integer :: isrc = 0                   !source object number
      integer :: j = 0                      !hru number
      integer :: id = 0                     !decision table number
      !integer :: ifrt = 0                   !number in fertilizer.frt
      integer :: imanu = 0                  !number in manure_db.frt
      integer :: ifertop = 0                !number in chem_app file
      real :: frt_kg = 0.                   !kg/ha  |manure applied
      real :: man_t = 0.                    !t      |manure needed for the hru (app_t_ha * area)
      integer :: iauto = 0                  !none   |hru decision-table slot of the manure demand table
      integer :: iac = 0                    !none   |action number in that table

      isrc = 0
      frt_kg = 0.

      !! zero demand, withdrawal, and unmet for entire allocation object
      mallo(imallo)%tot = malloz
      
      !!!add manure produced on the first day of the month
      !if (time%day_mo == 1) then
      !  mallo(imallo)%src(isrc)%bal_d%stor = mallo(imallo)%src(isrc)%bal_d%stor +   &
      !                                mallo(imallo)%src(isrc)%prod_mon(time%day_mo)
      !  mallo(imallo)%src(isrc)%bal_d%prod = mallo(imallo)%src(isrc)%prod_mon(time%day_mo)
      !end if
      !! FG - add each source's production for the month (src is allocated from 1,
      !! so src(0) was out of bounds; prod_mon is by month, not day of month)
      if (time%day_mo == 1) then
        do isrc = 1, mallo(imallo)%src_obs
          mallo(imallo)%src(isrc)%bal_d%stor = mallo(imallo)%src(isrc)%bal_d%stor +   &
                                        mallo(imallo)%src(isrc)%prod_mon(time%mo)
          !! storage cannot exceed its capacity
          if (mallo(imallo)%src(isrc)%stor_max > 0.) mallo(imallo)%src(isrc)%bal_d%stor =      &
              Min (mallo(imallo)%src(isrc)%bal_d%stor, mallo(imallo)%src(isrc)%stor_max)
          mallo(imallo)%src(isrc)%bal_d%prod = mallo(imallo)%src(isrc)%prod_mon(time%mo)
        end do
      end if
      
      !!loop through each demand object for manure demand
      do itrn = 1, mallo(imallo)%trn_obs
        !! check decision table for manure application
        if (mallo(imallo)%trn(itrn)%dtbl /= "null" .and. mallo(imallo)%trn(itrn)%dtbl_num /= 0) then
          j = mallo(imallo)%trn(itrn)%ob_num
          id = mallo(imallo)%trn(itrn)%dtbl_num
          d_tbl => dtbl_lum(id)
          !call conditions (j, id)
          !call actions (j, itrn, id)
          !! FG - conditions and actions take the hru's own decision-table slot
          !! (pcom(j)%dtbl), not the dtbl_lum number; hru_dtbl_actions_init gives
          !! the manure-demand table slot man_trn_iauto
          call conditions (j, hru(j)%man_trn_iauto)
          call actions (j, itrn, hru(j)%man_trn_iauto)
        end if
      end do
 
      !!!loop through each demand object again and subtract from source if available
      !do itrn = 1, mallo(imallo)%trn_obs
      !  if (mallo(imallo)%trn(itrn)%manure_amt%app_t_ha > 0. .and.      &
      !              frt_kg > mallo(imallo)%src(isrc)%bal_d%stor) then
      !    isrc = mallo(imallo)%trn(itrn)%manure_amt%src_obj         !source object
      !    ifrt = mallo(imallo)%src(isrc)%fertdb                     !fertilizer type from fert data base
      !    frt_kg = mallo(imallo)%trn(itrn)%manure_amt%app_t_ha      !amount applied in kg/ha
      !    ifertop = mallo(imallo)%trn(itrn)%manure_amt%app_method   !surface application fraction from chem app data base
      !    ihru = mallo(imallo)%trn(itrn)%ob_num                        !hru number
      !    call pl_fert (ifrt, frt_kg, ifertop)
      !    mallo(imallo)%trn(itrn)%manure_amt = manure_amtz
      !    
      !    !! subtract manure from source
      !    mallo(imallo)%src(isrc)%bal_d%stor = mallo(imallo)%src(isrc)%bal_d%stor - frt_kg
      !    mallo(imallo)%src(isrc)%bal_d%withdr = frt_kg
      !    
      !    !! set daily withdrawal and source
      !    mallo(imallo)%trn(itrn)%withdr(isrc) = frt_kg
      !
      !    if (pco%mgtout == "y") then
      !      write (2612, *) j, time%yrc, time%mo, time%day_mo, fertdb(ifrt)%fertnm, "    MANU",       &
      !            phubase(j),pcom(j)%plcur(ipl)%phuacc, soil(j)%sw, pl_mass(j)%tot(ipl)%m,            &
      !            pl_mass(j)%abg_rsd_tot%m, sol_sumno3(j), sol_sumsolp(j), frt_kg, fertno3, fertnh3,        &
      !            fertorgn, fertsolp, fertorgp
      !    endif
      !  end if
      !
      !end do

      !! FG - loop through each demand object again and apply the manure if the
      !! source holds enough.  the old test (frt_kg > stor, with frt_kg = 0) was
      !! never true, so no manure was ever applied.  storage is in tons and the
      !! demand in t/ha, so the hru needs app_t_ha * area_ha tons.  manure goes
      !! through pl_manure (with its carbon and rtof split) like a manu operation,
      !! not through pl_fert.
      do itrn = 1, mallo(imallo)%trn_obs
        if (mallo(imallo)%trn(itrn)%manure_amt%app_t_ha > 0.) then
          isrc = mallo(imallo)%trn(itrn)%manure_amt%src_obj         !source object
          ihru = mallo(imallo)%trn(itrn)%ob_num                     !hru number
          if (isrc < 1 .or. isrc > mallo(imallo)%src_obs) cycle
          man_t = mallo(imallo)%trn(itrn)%manure_amt%app_t_ha * hru(ihru)%area_ha
          if (man_t <= mallo(imallo)%src(isrc)%bal_d%stor) then
            imanu = mallo(imallo)%src(isrc)%imanu                   !manure type from manure data base
            frt_kg = 1000. * mallo(imallo)%trn(itrn)%manure_amt%app_t_ha   !t/ha -> kg/ha
            ifertop = mallo(imallo)%trn(itrn)%manure_amt%app_method !surface application fraction from chem app data base
            if (imanu > 0) call pl_manure (imanu, frt_kg, chemapp_db(ifertop)%surf_frac)

            !! count the application against the action's limit (const2), as
            !! the other decision-table actions do when they act
            iauto = hru(ihru)%man_trn_iauto
            iac = mallo(imallo)%trn(itrn)%manure_amt%iac
            if (iauto > 0 .and. iac > 0) then
              pcom(ihru)%dtbl(iauto)%num_actions(iac) = pcom(ihru)%dtbl(iauto)%num_actions(iac) + 1
              pcom(ihru)%dtbl(iauto)%days_act(iac) = 1
            end if
            mallo(imallo)%trn(itrn)%manure_amt = manure_amtz

            !! subtract manure from source (tons)
            mallo(imallo)%src(isrc)%bal_d%stor = mallo(imallo)%src(isrc)%bal_d%stor - man_t
            mallo(imallo)%src(isrc)%bal_d%withdr = mallo(imallo)%src(isrc)%bal_d%withdr + man_t

            !! set daily withdrawal and source
            mallo(imallo)%trn(itrn)%withdr(isrc) = man_t

            if (pco%mgtout == "y" .and. imanu > 0) then
              ipl = 1                                               !as for the manu operation
              write (2612, *) ihru, time%yrc, time%mo, time%day_mo, manure_db(imanu)%name, "    MANU",  &
                  phubase(ihru), pcom(ihru)%plcur(ipl)%phuacc, soil(ihru)%sw, pl_mass(ihru)%tot(ipl)%m,     &
                  pl_mass(ihru)%abg_rsd_tot%m, sol_sumno3(ihru), sol_sumsolp(ihru), frt_kg, fertno3,     &
                  fertnh3, fertorgn, fertsolp, fertorgp
            endif
          end if
        end if

      end do
        
      return
      end subroutine mallo_control
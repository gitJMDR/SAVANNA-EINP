      subroutine scsrun(ppt,s,runoff)
c the SCS curve number procedure is used to compute runoff
c s is the retention parameter, ppt is precip in mm, runoff is in mm
c pexcs is ppt-runoff
      include 'arraysiz.inc'
      include 'slprm.inc'
      include 'state.inc'
c translate to inches, store soil water contents
      pptin=ppt/25.4
c compute q1 and rainfall excess in inches
      tt=pptin-.2*s
      if(tt.le.0.)then
        runoff=0.
      else if(tt.gt.0.)then
        q1=tt**2/(pptin+.8*s)
        runoff=q1*25.4
      end if
      return
      end

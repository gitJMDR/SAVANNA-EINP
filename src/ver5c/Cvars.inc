      common /cvars1/tcons(nsphx),tconsd(nsphx),tconsn(nsphx),
     -delwtdt(nsphx),cwtkg(nsphx),tintk(4,nsphx),
     -fhmlk(nsphx),yldmlk(nsphx),rqtot(10,nsphx),cond(nsphx),
     -prfhbg(nsphx),frout(14,nsphx),fmekgt(3,nsphx),
     -hrbcon(nsphx,nsppx,nfacx,nsubx), ebalcurr(4,nsphx),
     -tinspg(nsptx,nsphx),tinspd(nsptx,nsphx),tinspw(nsptx,nsphx),
     -tinspc(nsptx,nsphx),cagcon(nsphx,nsppx,nfacx,nsubx),
     -spcons(nsptx,nsphx),spconsd(nsptx,nsphx),spconsn(nsptx,nsphx),
     -snowanimal(nsphx),tminanimal(nsphx),tmaxanimal(nsphx),
     -crustanimal(nsphx)
            
      common /cvars2/ hpopt(nsphx),hpopdn(nsphx),hpoptoff(nsphx),
     -hpopdat(nsphx),ipopfix(nsphx),ipopmult,hpopmult(nsphx)

      common /cvars3/ condimm(nsphx),rmigrate(12,nsphx),migrate(nsphx)

      common /cvars4/immevent(nsphx),immigryr(10,nsphx),
     -immigrmon(10,nsphx),immigrm(10,nsphx),immigrf(10,nsphx),
     -immigrage(10,nsphx),immigrate(nsphx)

      common /cvars5/ nsrcpop,npopsrc(nsphx),nsnkpop(nsphx),
     -npopsnk(nsphx,nsphx),rtransf(5,nsphx,nsphx)

abstract Demo = Grammar [Phr,Utt,S,Cl,NP,VP,VPSlash,CN,N,V2,Det,Quant,Num,Temp,Pol,Comp,PredVP,DetCN,DetQuant,IndefArt,DefArt,NumSg,UseN,ComplSlash,SlashV2a,UseComp,CompCN,UseCl,PPos,every_Det] ** {
flags startcat = Phr ;
fun
  Sentence : S -> Phr ;
  Past, Present : Temp ;
  swede_N, scandinavian_N, nobel_prize_N : N ;
  win_V2 : V2 ;
}

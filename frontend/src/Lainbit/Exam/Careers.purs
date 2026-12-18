module Lainbit.Exam.Careers (careerName, paperBanca) where

import Prelude

import Data.Array as Array
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe, maybe)
import Data.Tuple (Tuple(..))

careerName :: String -> Maybe String
careerName exam = Map.lookup exam names

paperBanca :: String -> Int -> Maybe String
paperBanca exam year = _.banca <$> Array.find covers papers
  where
  covers paper = maybe false (Array.elem year) (Map.lookup exam paper.years)

papers :: Array { banca :: String, years :: Map String (Array Int) }
papers =
  [ { banca: "Avança SP", years: avancaYears }
  , { banca: "Cesgranrio", years: cesgranrioYears }
  , { banca: "FGV", years: fgvYears }
  , { banca: "Fundatec", years: fundatecYears }
  , { banca: "IBADE", years: ibadeYears }
  , { banca: "Igeduc", years: igeducYears }
  , { banca: "Selecon", years: seleconYears }
  ]

names :: Map String String
names = Map.fromFoldable
  [ Tuple "abinadministracao" "ABIN (Oficial Técnico, Área 1)"
  , Tuple "abinagente" "ABIN (Agente)"
  , Tuple "abinarquivologia" "ABIN (Oficial Técnico, Área 10)"
  , Tuple "abindireito" "ABIN (Oficial Técnico, Área 2)"
  , Tuple "abineconomia" "ABIN (Oficial, Área 2)"
  , Tuple "abinoficial" "ABIN (Oficial)"
  , Tuple "abinpolitica" "ABIN (Oficial, Área 3)"
  , Tuple "abinpsicologia" "ABIN (Oficial Técnico, Área 3)"
  , Tuple "abreuelimaassistente" "Pref. Abreu e Lima (Assistente Social)"
  , Tuple "abreuelimacontrole" "Pref. Abreu e Lima (Técnico em Controle Interno)"
  , Tuple "abreuelimaenfermagem" "Pref. Abreu e Lima (Técnico em Enfermagem)"
  , Tuple "abreuelimaprocurador" "Pref. Abreu e Lima (Procurador)"
  , Tuple "acrelandiaacagenteendemias" "Pref. Acrelândia (Agente de Endemias)"
  , Tuple "acrelandiaaceducadorfisico" "Pref. Acrelândia (Educador Físico)"
  , Tuple "acrelandiaacprocurador" "Pref. Acrelândia (Procurador)"
  , Tuple "adabfiscal" "ADAB (Fiscal Agropecuário)"
  , Tuple "adabtecnico" "ADAB (Técnico em Fiscalização)"
  , Tuple "adaparprassistente" "ADAPAR-PR (Assistente)"
  , Tuple "adaparprfiscal" "ADAPAR-PR (Fiscal)"
  , Tuple "aebanalista" "AEB (Analista)"
  , Tuple "aebbelojardimpeauxadm" "AEB Belo Jardim (Auxiliar Administrativo)"
  , Tuple "aebbelojardimpeprofadm" "AEB Belo Jardim (Professor de Administração)"
  , Tuple "aebbelojardimpepsicologia" "AEB Belo Jardim (Professor de Psicologia)"
  , Tuple "aebcooperacao" "AEB (Analista, Cooperação Internacional)"
  , Tuple "aebtecnologista" "AEB (Tecnologista, Desenvolvimento Tecnológico)"
  , Tuple "aebtecnologistati" "AEB (Tecnologista, Tecnologia da Informação)"
  , Tuple "agemgprocurador" "AGE-MG (Procurador do Estado)"
  , Tuple "agenersaanalista" "AGENERSA (Analista Técnico)"
  , Tuple "agenersaassistente" "AGENERSA (Assistente Técnico)"
  , Tuple "agenersaespecialista" "AGENERSA (Especialista em Regulação)"
  , Tuple "ageparadministracao" "AGEPAR (Especialista em Regulação, Administração)"
  , Tuple "ageparcontabilidade" "AGEPAR (Especialista em Regulação, Contabilidade)"
  , Tuple "agepardireito" "AGEPAR (Especialista em Regulação, Direito)"
  , Tuple "agepareconomia" "AGEPAR (Especialista em Regulação, Economia)"
  , Tuple "agepareletrica" "AGEPAR (Especialista em Regulação, Engenharia Elétrica)"
  , Tuple "agergsadvogado" "AGERGS (Técnico Superior, Advogado)"
  , Tuple "agergsauxadministrador" "AGERGS (Auxiliar Técnico, Administrador)"
  , Tuple "agergscontador" "AGERGS (Técnico Superior, Contador)"
  , Tuple "agergseconomista" "AGERGS (Técnico Superior, Economista)"
  , Tuple "agerioadvogado" "AgeRio (Advogado)"
  , Tuple "ageriocontador" "AgeRio (Contabilidade)"
  , Tuple "ageriofinancas" "AgeRio (Crédito, Risco e Finanças)"
  , Tuple "ageriogestao" "AgeRio (Gestão e Planejamento)"
  , Tuple "ageriotecnico" "AgeRio (Assistente Administrativo)"
  , Tuple "agermtadministracao" "AGER-MT (Analista Regulador, Administração)"
  , Tuple "agermtadministrador" "AGER-MT (Administrador)"
  , Tuple "agermtanalista" "AGER-MT (Analista)"
  , Tuple "agermtcontabeis" "AGER-MT (Analista Regulador, Ciências Contábeis)"
  , Tuple "agermtcontador" "AGER-MT (Contador)"
  , Tuple "agermtdireito" "AGER-MT (Direito)"
  , Tuple "agermteconomia" "AGER-MT (Analista Regulador, Economia)"
  , Tuple "agermtinspetor" "AGER-MT (Inspetor Regulador)"
  , Tuple "agermttecnico" "AGER-MT (Técnico)"
  , Tuple "agerromagenteadministrativo" "AGERROM (Agente Administrativo)"
  , Tuple "agerromfiscalregulacao" "AGERROM (Fiscal de Regulação)"
  , Tuple "agesanadministrativo" "AGESAN-RS (Agente Administrativo)"
  , Tuple "agesancontrole" "AGESAN-RS (Agente de Controle Financeiro)"
  , Tuple "aguaboamtadvogadoassistencia" "Pref. Água Boa (Advogado de Assistência Jurídica)"
  , Tuple "aguaboamtagenteadministrativo" "Pref. Água Boa (Agente Administrativo)"
  , Tuple "aguaboamtagentecontratacao" "Pref. Água Boa (Agente de Contratação)"
  , Tuple "aguaboamtagentesaude" "Pref. Água Boa (Agente Administrativo, Saúde)"
  , Tuple "aguaboamtassistenteprocuradoria" "Pref. Água Boa (Assistente de Procuradoria)"
  , Tuple "aguaboamtatendente" "Pref. Água Boa (Atendente)"
  , Tuple "aguaboamtcamaraadvogado" "Pref. Água Boa (Advogado, Câmara Municipal)"
  , Tuple "aguaboamtcamaraagente" "Pref. Água Boa (Agente Administrativo, Câmara Municipal)"
  , Tuple "aguaboamtencanador" "Pref. Água Boa (Encanador)"
  , Tuple "aguaboamtprocurador" "Pref. Água Boa (Procurador do Município)"
  , Tuple "aguaboamttecnicoeducacional" "Pref. Água Boa (Técnico Administrativo Educacional)"
  , Tuple "aguadeivotiadvogado" "Água de Ivoti (Advogado)"
  , Tuple "aguadeivotiagenteadm" "Água de Ivoti (Agente Administrativo)"
  , Tuple "aguadeivotiagenteoper" "Água de Ivoti (Agente Operacional)"
  , Tuple "aguadeivoticontador" "Água de Ivoti (Contador)"
  , Tuple "aguadeivotitecnicocont" "Água de Ivoti (Técnico Contábil)"
  , Tuple "aguadvogado" "AGU (Advogado da União)"
  , Tuple "aguasantaagenteendemias" "Pref. Água Santa (Agente de Combate a Endemias)"
  , Tuple "aguasantaassistsocial" "Pref. Água Santa (Assistente Social)"
  , Tuple "aguasantamotorista" "Pref. Água Santa (Motorista)"
  , Tuple "agudoagenteendemias" "Pref. Agudo (Agente de Combate a Endemias)"
  , Tuple "agudocontador" "Pref. Agudo (Contador)"
  , Tuple "agudofiscalambiental" "Pref. Agudo (Fiscal Ambiental)"
  , Tuple "agudofiscaltributos" "Pref. Agudo (Fiscal de Tributos Municipais)"
  , Tuple "agupfnprocurador" "AGU (Procurador da Fazenda)"
  , Tuple "aguprocurador" "AGU (Procurador Federal)"
  , Tuple "albaadministrador" "ALBA (Técnico Superior, Administração)"
  , Tuple "albaassessor" "ALBA (Técnico Superior, Assessoria Legislativa)"
  , Tuple "albaauditor" "ALBA (Auditor)"
  , Tuple "albacontabilidade" "ALBA (Técnico, Contabilidade)"
  , Tuple "albacontador" "ALBA (Técnico Superior, Contábeis)"
  , Tuple "albarevisor" "ALBA (Técnico Superior, Revisão)"
  , Tuple "albatecnico" "ALBA (Técnico, Administrativa)"
  , Tuple "alceadministrador" "AL-CE (Administrador)"
  , Tuple "alceanalista" "AL-CE (Analista)"
  , Tuple "alcearquiteto" "AL-CE (Analista Legislativo, Arquitetura e Urbanismo)"
  , Tuple "alceconsultor" "AL-CE (Consultor)"
  , Tuple "alcecontador" "AL-CE (Contador)"
  , Tuple "alcecontrole" "AL-CE (Controle Interno)"
  , Tuple "alcedireito" "AL-CE (Direito)"
  , Tuple "alceeconomista" "AL-CE (Economista)"
  , Tuple "alceinformatica" "AL-CE (Analista Legislativo, Informática)"
  , Tuple "alcejornalista" "AL-CE (Analista Legislativo, Jornalismo)"
  , Tuple "alcepsicologo" "AL-CE (Analista Legislativo, Psicologia)"
  , Tuple "alcerevisor" "AL-CE (Revisor)"
  , Tuple "alcetecnico" "AL-CE (Técnico)"
  , Tuple "aleamagente" "ALE-AM (Agente Legislativo)"
  , Tuple "aleamanalista" "ALE-AM (Analista Legislativo)"
  , Tuple "aleamassessor" "ALE-AM (Assessor Jurídico)"
  , Tuple "aleamcontador" "ALE-AM (Contador)"
  , Tuple "aleamcontrole" "ALE-AM (Analista de Controle)"
  , Tuple "aleamprocurador" "ALE-AM (Procurador)"
  , Tuple "aleamsistemas" "ALE-AM (Analista de Sistema)"
  , Tuple "alemaadministrador" "ALEMA (Administrador)"
  , Tuple "alemaadvogado" "ALEMA (Advogado)"
  , Tuple "alemaagente" "ALEMA (Agente Legislativo)"
  , Tuple "alemaauxiliar" "ALE-MA (Auxiliar Legislativo)"
  , Tuple "alemaconsultor" "ALEMA (Consultor Legislativo)"
  , Tuple "alemaconsultororcamento" "ALE-MA (Consultor, Orçamento)"
  , Tuple "alemaconsultortributario" "ALE-MA (Consultor, Tributário)"
  , Tuple "alemacontador" "ALEMA (Contador)"
  , Tuple "alemacontrolador" "ALEMA (Controlador)"
  , Tuple "alemaeconomista" "ALEMA (Economista)"
  , Tuple "alemafinancas" "ALEMA (Finanças Públicas)"
  , Tuple "alemarevisor" "ALEMA (Revisor)"
  , Tuple "alemarh" "ALEMA (Recursos Humanos)"
  , Tuple "alepadministrador" "ALEP (Analista, Administrador)"
  , Tuple "alepadvogado" "ALEP (Analista, Advogado)"
  , Tuple "alepassessor" "ALEP (Analista, Assessor Legislativo)"
  , Tuple "alepcontador" "ALEP (Analista, Contador)"
  , Tuple "alepeconomista" "ALEP (Analista, Economista)"
  , Tuple "alepprocurador" "ALEP (Procurador)"
  , Tuple "aleprevisor" "ALEP (Analista, Revisor)"
  , Tuple "aleptecnico" "ALEP (Técnico Legislativo)"
  , Tuple "aleptecnicoadm" "ALEP (Técnico, Administrativo)"
  , Tuple "aleptecnicocontabil" "ALEP (Técnico, Contabilidade)"
  , Tuple "alerjcontador" "ALERJ (Especialista, Contábeis)"
  , Tuple "alerjdebates" "ALERJ (Especialista, Registro de Debates)"
  , Tuple "alerjelaboracao" "ALERJ (Elaboração Legislativa)"
  , Tuple "alerjespecialista" "ALERJ (Especialista Legislativo)"
  , Tuple "alerjespecialistamedio" "ALERJ (Especialista Legislativo, Nível III)"
  , Tuple "alerjorcamento" "ALERJ (Orçamento e Finanças)"
  , Tuple "alerjprocurador" "ALERJ (Procurador)"
  , Tuple "alerjrecursoshumanos" "ALERJ (Recursos Humanos)"
  , Tuple "aleroadvocacia" "ALE-RO (Analista, Apoio à Advocacia)"
  , Tuple "aleroadvogado" "ALE-RO (Advogado)"
  , Tuple "aleroanalista" "ALE-RO (Analista Legislativo)"
  , Tuple "aleroanalistacontabil" "ALE-RO (Analista, Contabilidade)"
  , Tuple "aleroanalistaestatistica" "ALE-RO (Analista, Estatística)"
  , Tuple "aleroanalistaprocesso" "ALE-RO (Analista, Processo Legislativo)"
  , Tuple "aleroanalistarevisao" "ALE-RO (Analista, Redação e Revisão)"
  , Tuple "aleroanalistati" "ALE-RO (Analista, TI)"
  , Tuple "aleroareaadministrativa" "ALE-RO (Analista, Área Administrativa)"
  , Tuple "aleroassistente" "ALE-RO (Assistente Legislativo)"
  , Tuple "aleroassistentecontabil" "ALE-RO (Assistente, Contabilidade)"
  , Tuple "aleroassistenteeletro" "ALE-RO (Assistente, Eletroeletrônica)"
  , Tuple "aleroassistenteinformatica" "ALE-RO (Assistente, Informática)"
  , Tuple "aleroconsultor" "ALE-RO (Consultor Legislativo)"
  , Tuple "aleroconsultororcamento" "ALE-RO (Consultor, Orçamento)"
  , Tuple "alerocontabilidade" "ALE-RO (Analista, Contabilidade)"
  , Tuple "aleroestatistica" "ALE-RO (Analista, Estatística)"
  , Tuple "aleromatematica" "ALE-RO (Analista, Matemática)"
  , Tuple "aleroprocessolegislativo" "ALE-RO (Analista, Processo Legislativo)"
  , Tuple "alerorevisor" "ALE-RO (Analista, Redação e Revisão)"
  , Tuple "alerotecnicocontabil" "ALE-RO (Técnico em Contabilidade)"
  , Tuple "alerotecnicoinformatica" "ALE-RO (Técnico em Informática)"
  , Tuple "alescadministrador" "ALESC (Administrador)"
  , Tuple "alescanalista" "ALESC (Analista Legislativo)"
  , Tuple "alesccontador" "ALESC (Contador)"
  , Tuple "alescdireito" "ALESC (Analista, Direito)"
  , Tuple "alesceconomista" "ALESC (Economista)"
  , Tuple "aletoadministrador" "ALETO (Analista, Administração)"
  , Tuple "aletoanalista" "ALETO (Analista Legislativo)"
  , Tuple "aletocontador" "ALETO (Analista, Contábeis)"
  , Tuple "aletodireito" "ALETO (Analista, Direito)"
  , Tuple "aletoeconomista" "ALETO (Analista, Economia)"
  , Tuple "aletojuridico" "ALETO (Analista, Técnico Jurídico)"
  , Tuple "aletopolicial" "ALETO (Policial Legislativo)"
  , Tuple "aletoprocurador" "ALETO (Procurador Jurídico)"
  , Tuple "aletorevisor" "ALETO (Analista, Revisão)"
  , Tuple "aletotecnico" "ALETO (Técnico Legislativo)"
  , Tuple "almtalmoxarife" "AL-MT (Nível Fundamental)"
  , Tuple "almtcontador" "AL-MT (Contador)"
  , Tuple "almtoperador" "AL-MT (Nível Médio Técnico)"
  , Tuple "almtprocurador" "AL-MT (Procurador Legislativo)"
  , Tuple "almttecnico" "AL-MT (Técnico Legislativo)"
  , Tuple "almttecnicosuperior" "AL-MT (Técnico Legislativo Superior)"
  , Tuple "alprevadministrativa" "AL Previdência (Analista, Administrativa)"
  , Tuple "alprevcontabil" "AL Previdência (Analista, Contábil)"
  , Tuple "alprevfinanceira" "AL Previdência (Analista, Financeira)"
  , Tuple "alprevinformatica" "AL Previdência (Analista, Tecnologia da Informação)"
  , Tuple "alprevjuridica" "AL Previdência (Analista, Jurídica)"
  , Tuple "alprevservicosocial" "AL Previdência (Analista, Serviço Social)"
  , Tuple "alrsadministrador" "AL-RS (Analista Legislativo, Administrador)"
  , Tuple "alrsagentelegislativo" "AL-RS (Agente Legislativo)"
  , Tuple "alrsagentepolicia" "AL-RS (Agente de Polícia Legislativa)"
  , Tuple "alrsconsultor" "AL-RS (Analista Legislativo, Consultor)"
  , Tuple "alrscontador" "AL-RS (Analista Legislativo, Contador)"
  , Tuple "alrsprocurador" "AL-RS (Procurador)"
  , Tuple "alrstecnicolegislativo" "AL-RS (Técnico Legislativo)"
  , Tuple "altoalegreparecisagentetrib" "Pref. Alto Alegre dos Parecis (Agente Administrativo Tributário)"
  , Tuple "altoalegreparecisauditorfiscal" "Pref. Alto Alegre dos Parecis (Auditor Fiscal)"
  , Tuple "altoalegreroagente" "Pref. Alto Alegre dos Parecis (Agente Administrativo)"
  , Tuple "altoalegreroauditor" "Pref. Alto Alegre dos Parecis (Auditor Interno)"
  , Tuple "altoalegrerocontrolador" "Pref. Alto Alegre dos Parecis (Controlador Interno)"
  , Tuple "altoalegrerocoveiro" "Pref. Alto Alegre dos Parecis (Coveiro)"
  , Tuple "altoaraguaiamtcontador" "Pref. Alto Araguaia (Contador)"
  , Tuple "altoaraguaiamtcontadorprev" "Pref. Alto Araguaia (Contador, Previdência)"
  , Tuple "altoaraguaiamtcoveiro" "Pref. Alto Araguaia (Coveiro)"
  , Tuple "altoaraguaiamtgestaoescolar" "Pref. Alto Araguaia (Técnico em Gestão Escolar)"
  , Tuple "amazuladvogado" "AMAZUL (Advogado)"
  , Tuple "amazulanalista" "AMAZUL (Analista de Administração)"
  , Tuple "amazulassistente" "AMAZUL (Assistente Administrativo)"
  , Tuple "amazulauditor" "AMAZUL (Auditor)"
  , Tuple "amazulcontador" "AMAZUL (Contador)"
  , Tuple "amazulestatistico" "AMAZUL (Estatístico)"
  , Tuple "amazulnegocios" "AMAZUL (Analista de Negócios)"
  , Tuple "amazulrh" "AMAZUL (Analista de Recursos Humanos)"
  , Tuple "amazulsecretariado" "AMAZUL (Técnico de Secretariado)"
  , Tuple "amazultecnicocontabil" "AMAZUL (Técnico em Contabilidade)"
  , Tuple "anacformacao" "ANAC (Curso de Formação)"
  , Tuple "anaformacao" "ANA (Curso de Formação)"
  , Tuple "anateldados" "Anatel (Especialista, Ciência de Dados)"
  , Tuple "anateleconomia" "Anatel (Especialista, Economia)"
  , Tuple "anatelformacao" "Anatel (Curso de Formação)"
  , Tuple "andreazzaroagenteadm" "Pref. Ministro Andreazza (Agente Administrativo)"
  , Tuple "andreazzaroauditor" "Pref. Ministro Andreazza (Auditor de Controle Interno)"
  , Tuple "andreazzaroportaria" "Pref. Ministro Andreazza (Agente de Portaria)"
  , Tuple "angrabercarista" "Pref. Angra dos Reis (Berçarista)"
  , Tuple "angradesportos" "Pref. Angra dos Reis (Especialista em Desportos)"
  , Tuple "angradocente" "Pref. Angra dos Reis (Docente I, Conhecimentos Gerais)"
  , Tuple "angradocentearte" "Pref. Angra dos Reis (Docente II, Conhecimentos Gerais)"
  , Tuple "angrainspetor" "Pref. Angra dos Reis (Inspetor de Alunos)"
  , Tuple "angramonitor" "Pref. Angra dos Reis (Monitor de Educação Especial)"
  , Tuple "anm" "ANM"
  , Tuple "anmcomunicacao" "ANM (Especialista, Comunicação)"
  , Tuple "anmcontabilidade" "ANM (Analista, Contabilidade)"
  , Tuple "anmcorrecional" "ANM (Especialista, Engenharia de Minas Correcional)"
  , Tuple "anmdireito" "ANM (Analista, Direito)"
  , Tuple "anmeconomia" "ANM (Analista, Administração, Economia, Contabilidade e Direito)"
  , Tuple "anmespecialista" "ANM (Especialista)"
  , Tuple "anmespecialistadireito" "ANM (Especialista, Direito)"
  , Tuple "anmespecialistaeconomia" "ANM (Especialista, Economia ou Contabilidade)"
  , Tuple "anmfiscalizacao" "ANM (Especialista, Fiscalização e Receitas)"
  , Tuple "anmformacao" "ANM (Curso de Formação)"
  , Tuple "anmgovernanca" "ANM (Especialista, Gestão e Governança)"
  , Tuple "anmgovernancati" "ANM (Especialista, Governança de TI)"
  , Tuple "anmoutorga" "ANM (Especialista, Direito e Outorga)"
  , Tuple "anmpedagogia" "ANM (Analista, Pedagogia)"
  , Tuple "anmqualquerarea" "ANM (Analista, Qualquer Área de Formação)"
  , Tuple "anmsegurancatrabalho" "ANM (Analista, Engenharia Civil)"
  , Tuple "ansaadministracao" "ANSA (Administração)"
  , Tuple "ansaadministracaocontrole" "ANSA (Administração e Controle)"
  , Tuple "ansaadvocacia" "ANSA (Advocacia)"
  , Tuple "ansacontabilidade" "ANSA (Contabilidade)"
  , Tuple "ansalogistica" "ANSA (Logística de Transporte)"
  , Tuple "ansameioambiente" "ANSA (Meio Ambiente)"
  , Tuple "ansasegurancatrabalho" "ANSA (Segurança do Trabalho)"
  , Tuple "ansasuprimento" "ANSA (Suprimento de Bens e Serviços)"
  , Tuple "antteconomia" "ANTT (Especialista, Economia)"
  , Tuple "anttformacao" "ANTT (Curso de Formação)"
  , Tuple "anvisaespecialista" "Anvisa (Especialista em Regulação)"
  , Tuple "anvisatecnico" "Anvisa (Técnico)"
  , Tuple "apexanalista" "Apex-Brasil (Analista)"
  , Tuple "apexanalistacontabil" "Apex-Brasil (Analista Contábil)"
  , Tuple "apexassistente" "ApexBrasil (Assistente Administrativo)"
  , Tuple "apexauditoria" "Apex-Brasil (Auditoria)"
  , Tuple "apexbrasilanalista" "Apex-Brasil (Analista)"
  , Tuple "apexbrasilcontabil" "Apex-Brasil (Analista Contábil)"
  , Tuple "apexcontabil" "Apex-Brasil (Contabilidade)"
  , Tuple "apexgestao" "Apex-Brasil (Gestão)"
  , Tuple "apexmarketing" "ApexBrasil (Analista, Marketing)"
  , Tuple "apexnegocios" "ApexBrasil (Analista, Negócios Internacionais)"
  , Tuple "apexpessoal" "Apex-Brasil (Administração de Pessoal)"
  , Tuple "aracariguamaspguardacivil" "Pref. Araçariguama (Guarda Civil Municipal)"
  , Tuple "aracruzesacupunturista" "Pref. Aracruz (Acupunturista)"
  , Tuple "aracruzesagentesaude" "Pref. Aracruz (Agente Administrativo de Saúde)"
  , Tuple "aracruzesauditoradministrativo" "Pref. Aracruz (Auditor de Controle Interno, Administrativo)"
  , Tuple "aracruzesauditorcontabil" "Pref. Aracruz (Auditor de Controle Interno, Contabilidade)"
  , Tuple "aracruzesauxiliarsaudebucal" "Pref. Aracruz (Auxiliar de Saúde Bucal)"
  , Tuple "aracruzescontroleanimal" "Pref. Aracruz (Oficial de Controle Animal)"
  , Tuple "aracruzesinstrutorlibras" "Pref. Aracruz (Instrutor de Libras)"
  , Tuple "aracruzesinterpretelibras" "Pref. Aracruz (Tradutor e Intérprete de Libras)"
  , Tuple "aracruzesmedicocardiologista" "Pref. Aracruz (Médico Cardiologista)"
  , Tuple "aracruzesprofessorciencias" "Pref. Aracruz (Professor de Ciências)"
  , Tuple "araricaagenteadm" "Pref. Araricá (Agente Administrativo)"
  , Tuple "araricaagentepatrimonio" "Pref. Araricá (Agente de Controle de Patrimônio Público)"
  , Tuple "araricacontador" "Pref. Araricá (Contador)"
  , Tuple "araricadesenhista" "Pref. Araricá (Desenhista)"
  , Tuple "araricaprocurador" "Pref. Araricá (Procurador do Município)"
  , Tuple "arcoverdepeguarda" "Pref. Arcoverde (Guarda Municipal)"
  , Tuple "arroiosaladvogado" "Pref. Arroio do Sal (Advogado)"
  , Tuple "arroiosalagenteadm" "Pref. Arroio do Sal (Agente Administrativo)"
  , Tuple "arroiosalagenteendemias" "Pref. Arroio do Sal (Agente de Combate a Endemias)"
  , Tuple "arroiosalauxiliaradm" "Pref. Arroio do Sal (Auxiliar de Administração)"
  , Tuple "arroiosalcontador" "Pref. Arroio do Sal (Contador)"
  , Tuple "arroiosalcontrolador" "Pref. Arroio do Sal (Controlador Interno)"
  , Tuple "arroiosaleletricista" "Pref. Arroio do Sal (Eletricista)"
  , Tuple "arroiosaltecnicocontabil" "Pref. Arroio do Sal (Técnico em Contabilidade)"
  , Tuple "arsaladministrador" "ARSAL (Administrador)"
  , Tuple "arsalanalista" "ARSAL (Analista)"
  , Tuple "arsaldireito" "ARSAL (Direito)"
  , Tuple "arsaleconomista" "ARSAL (Analista de Regulação, Economia)"
  , Tuple "arsalengenheirocivil" "ARSAL (Analista de Regulação, Engenharia Civil)"
  , Tuple "bagealmoxarife" "Pref. Bagé (Almoxarife)"
  , Tuple "bageatendenteinfantil" "Pref. Bagé (Atendente de Educação Infantil)"
  , Tuple "bageauditor" "Pref. Bagé (Auditor)"
  , Tuple "bageauditorinterno" "Pref. Bagé (Auditor de Controle Interno)"
  , Tuple "bageauxiliaradm" "Pref. Bagé (Auxiliar Administrativo)"
  , Tuple "bagecalceteiro" "Pref. Bagé (Calceteiro)"
  , Tuple "bagecontador" "Pref. Bagé (Contador)"
  , Tuple "bageengseguranca" "Pref. Bagé (Engenheiro de Segurança do Trabalho)"
  , Tuple "bagefiscaltributos" "Pref. Bagé (Fiscal de Tributos)"
  , Tuple "bagegeomensor" "Pref. Bagé (Geomensor)"
  , Tuple "bageguardacivil" "Pref. Bagé (Guarda Civil)"
  , Tuple "bageguardamunicipal" "Pref. Bagé (Guarda Municipal)"
  , Tuple "bagemotoristaviatura" "Pref. Bagé (Motorista de Viatura Pesada)"
  , Tuple "bageprofadministracao" "Pref. Bagé (Professor de Administração)"
  , Tuple "bageprofdireito" "Pref. Bagé (Professor de Direito)"
  , Tuple "bageronda" "Pref. Bagé (Ronda)"
  , Tuple "balnpinhalrsadvogado" "Pref. Balneário Pinhal (Advogado)"
  , Tuple "balnpinhalrsassistente" "Pref. Balneário Pinhal (Assistente Administrativo)"
  , Tuple "balnpinhalrsauxiliar" "Pref. Balneário Pinhal (Auxiliar de Cozinha)"
  , Tuple "balnpinhalrscontador" "Pref. Balneário Pinhal (Contador)"
  , Tuple "balnpinhalrscontrole" "Pref. Balneário Pinhal (Agente de Controle Interno)"
  , Tuple "balnpinhalrsfiscaltrib" "Pref. Balneário Pinhal (Fiscal Tributário)"
  , Tuple "balnpinhalrsoperario" "Pref. Balneário Pinhal (Operário)"
  , Tuple "balnpinhalrsorientador" "Pref. Balneário Pinhal (Orientador Educacional)"
  , Tuple "balnpinhalrsprofessor" "Pref. Balneário Pinhal (Professor I)"
  , Tuple "banesetecnico" "Banese (Técnico Bancário)"
  , Tuple "banesetecnicoti" "Banese (Técnico Bancário, Desenvolvimento)"
  , Tuple "banestesanalista" "Banestes (Analista)"
  , Tuple "banestesanalistati" "Banestes (Analista de TI)"
  , Tuple "banestessecuritario" "Banestes (Assistente Securitário)"
  , Tuple "banestestecnico" "Banestes (Técnico Bancário)"
  , Tuple "banrisultecnico" "Banrisul (Técnico em TI)"
  , Tuple "banrisulti" "Banrisul (TI)"
  , Tuple "barracoqueirosfundamental" "Pref. Barra dos Coqueiros (Nível Fundamental)"
  , Tuple "barradosulcmauxiliar" "CM Balneário Barra do Sul (Auxiliar Legislativo)"
  , Tuple "barradosulcmtecnico" "CM Balneário Barra do Sul (Técnico Legislativo)"
  , Tuple "barradosulscadvogado" "Pref. Balneário Barra do Sul (Advogado Municipal)"
  , Tuple "barradosulsccontabil" "Pref. Balneário Barra do Sul (Analista Contábil)"
  , Tuple "barradosulsccontrole" "Pref. Balneário Barra do Sul (Analista de Controle Interno)"
  , Tuple "barradosulscfiscal" "Pref. Balneário Barra do Sul (Fiscal Municipal)"
  , Tuple "barradosulscfiscalfaz" "Pref. Balneário Barra do Sul (Fiscal da Fazenda)"
  , Tuple "barradosulsclicitacoes" "Pref. Balneário Barra do Sul (Analista de Licitações)"
  , Tuple "barradosulscpessoas" "Pref. Balneário Barra do Sul (Analista de Gestão de Pessoas)"
  , Tuple "barrafranciscoesfiscalposturas" "Pref. Barra de São Francisco (Agente Fiscal de Posturas)"
  , Tuple "barrafranciscoesmotorista" "Pref. Barra de São Francisco (Motorista de Ambulância)"
  , Tuple "barragarcasmtauditor" "Pref. Barra do Garças (Auditor de Controle Interno)"
  , Tuple "barragarcasmtcontador" "Pref. Barra do Garças (Contador)"
  , Tuple "barrasaofranciscoesguarda" "Pref. Barra de São Francisco (Guarda Civil Municipal)"
  , Tuple "barrasfranciscoesagenteprocon" "Pref. Barra de São Francisco (Agente de Fiscalização, Procon)"
  , Tuple "barrasfranciscoesanalistati" "Pref. Barra de São Francisco (Analista de Tecnologia da Informação)"
  , Tuple "barrasfranciscoesauditorfiscal" "Pref. Barra de São Francisco (Auditor-Fiscal de Tributos Municipais)"
  , Tuple "barrasfranciscoesauditorinterno" "Pref. Barra de São Francisco (Auditor Público Interno, Administração ou Economia)"
  , Tuple "barrasfranciscoescontador" "Pref. Barra de São Francisco (Contador)"
  , Tuple "barrasfranciscoesfiscalposturas" "Pref. Barra de São Francisco (Agente Fiscal de Posturas)"
  , Tuple "barrasfranciscoesprocurador" "Pref. Barra de São Francisco (Procurador Municipal)"
  , Tuple "barrasfranciscoesprotecaosocial" "Pref. Barra de São Francisco (Agente de Proteção Social)"
  , Tuple "barrasfranciscoessupervisor" "Pref. Barra de São Francisco (Supervisor Administrativo)"
  , Tuple "basatecnicocientifico" "Basa (Técnico Científico)"
  , Tuple "bbtsanalista" "BBTS (Analista)"
  , Tuple "bbtstecnico" "BBTS (Técnico)"
  , Tuple "bcbanalista" "BCB (Analista, Curso de Formação)"
  , Tuple "bdmganalista" "BDMG (Analista)"
  , Tuple "belojardimpeguardamunicipal" "Pref. Belo Jardim (Guarda Municipal)"
  , Tuple "bentorsagentetributario" "Pref. Bento Gonçalves (Agente Tributário)"
  , Tuple "bentorscontador" "Pref. Bento Gonçalves (Contador)"
  , Tuple "bentorseletricista" "Pref. Bento Gonçalves (Eletricista)"
  , Tuple "bentorsfiscalobras" "Pref. Bento Gonçalves (Fiscal de Obras e Posturas)"
  , Tuple "bentorsfiscaltributario" "Pref. Bento Gonçalves (Fiscal Tributário)"
  , Tuple "bentorstecnicocontabil" "Pref. Bento Gonçalves (Técnico em Contabilidade)"
  , Tuple "bentorstecnicotributario" "Pref. Bento Gonçalves (Técnico Tributário)"
  , Tuple "bentorstesoureiro" "Pref. Bento Gonçalves (Tesoureiro)"
  , Tuple "bnbanalista" "BNB (Analista Bancário)"
  , Tuple "bnbespecialista" "BNB (Especialista Técnico)"
  , Tuple "bndesadministrador" "BNDES (Administração)"
  , Tuple "bndesadvogado" "BNDES (Direito)"
  , Tuple "bndescienciadados" "BNDES (Ciência de Dados)"
  , Tuple "bndescontador" "BNDES (Ciências Contábeis)"
  , Tuple "bndeseconomista" "BNDES (Economia)"
  , Tuple "bomjesusrsassistente" "Pref. Bom Jesus (Assistente Administrativo)"
  , Tuple "bomjesusrsauxiliar" "Pref. Bom Jesus (Auxiliar Administrativo)"
  , Tuple "bomjesusrsfiscal" "Pref. Bom Jesus (Fiscal Tributário)"
  , Tuple "bomjesusrsoficial" "Pref. Bom Jesus (Oficial Administrativo)"
  , Tuple "bomjesusrstecnico" "Pref. Bom Jesus (Técnico em Contabilidade)"
  , Tuple "bragarsagente" "Pref. Braga (Agente Administrativo)"
  , Tuple "bragarsauditor" "Pref. Braga (Auditor Fiscal de Tributos)"
  , Tuple "bragarsoficial" "Pref. Braga (Oficial Administrativo)"
  , Tuple "bragarsprocurador" "Pref. Braga (Procurador do Município)"
  , Tuple "bragarsservicos" "Pref. Braga (Agente de Serviços Gerais)"
  , Tuple "bragarstesoureiro" "Pref. Braga (Tesoureiro)"
  , Tuple "brdeadministrador" "BRDE (Analista de Projetos, Administrador)"
  , Tuple "brdeassistente" "BRDE (Assistente Administrativo)"
  , Tuple "brdecontador" "BRDE (Analista de Projetos, Contador)"
  , Tuple "brdedireito" "BRDE (Analista de Projetos, Direito)"
  , Tuple "brdeeconomista" "BRDE (Analista de Projetos, Economista)"
  , Tuple "buricarscontrole" "Pref. Boa Vista do Buricá (Agente de Controle Interno)"
  , Tuple "buricarsmotorista" "Pref. Boa Vista do Buricá (Motorista)"
  , Tuple "buricarsoperador" "Pref. Boa Vista do Buricá (Operador de Máquinas)"
  , Tuple "buricarsprocurador" "Pref. Boa Vista do Buricá (Procurador Jurídico)"
  , Tuple "buricarsprofessorartes" "Pref. Boa Vista do Buricá (Professor de Artes)"
  , Tuple "buricarstecnicocontabil" "Pref. Boa Vista do Buricá (Técnico em Contabilidade)"
  , Tuple "cabreuvaspassistentedesenv" "Pref. Cabreúva (Assistente de Desenvolvimento Educacional)"
  , Tuple "cabreuvaspassistentesocial" "Pref. Cabreúva (Assistente Social)"
  , Tuple "cacapavarsadvogado" "Pref. Caçapava do Sul (Advogado)"
  , Tuple "cacapavarsagente" "Pref. Caçapava do Sul (Agente Administrativo)"
  , Tuple "cacapavarsauxiliar" "Pref. Caçapava do Sul (Agente Administrativo Auxiliar)"
  , Tuple "cacapavarsprofessor" "Pref. Caçapava do Sul (Professor de Anos Iniciais)"
  , Tuple "cacapavarstecnico" "Pref. Caçapava do Sul (Técnico em Contabilidade)"
  , Tuple "caesbadministrador" "CAESB (Administrador)"
  , Tuple "caesbadvogado" "CAESB (Advogado)"
  , Tuple "caesbassistente" "CAESB (Assistente)"
  , Tuple "caesbcontador" "CAESB (Contador)"
  , Tuple "caesbestatistico" "CAESB (Estatístico)"
  , Tuple "caesboperador" "CAESB (Operador)"
  , Tuple "cagepaadministrador" "CAGEPA (Administrador)"
  , Tuple "cagepaadvogado" "CAGEPA (Advogado)"
  , Tuple "cagepaassistentesocial" "CAGEPA (Assistente Social)"
  , Tuple "cagepaatuario" "CAGEPA (Atuário)"
  , Tuple "cagepacontador" "CAGEPA (Contador)"
  , Tuple "cagepatecnico" "CAGEPA (Técnico)"
  , Tuple "cagersauditor" "CAGE-RS (Auditor do Estado)"
  , Tuple "cagersauditortarde" "CAGE-RS (Auditor do Estado, Prova 2)"
  , Tuple "caixaadvogado" "Caixa (Advogado)"
  , Tuple "caixaarquiteto" "Caixa (Arquiteto)"
  , Tuple "calcadopeassistentesocial" "Pref. Calçado (Assistente Social)"
  , Tuple "calcadopecontroleinterno" "Pref. Calçado (Agente de Controle Interno)"
  , Tuple "calcadopemotorista" "Pref. Calçado (Motorista)"
  , Tuple "calcadopeprofessorinfantil" "Pref. Calçado (Professor de Educação Infantil)"
  , Tuple "camaramaceioanalista" "Câmara de Maceió (Analista)"
  , Tuple "camaramaceioapoio" "Câmara de Maceió (Apoio Administrativo)"
  , Tuple "camaramaceioapoiolegislativo" "Câmara de Maceió (Apoio Legislativo)"
  , Tuple "camaramaceiolegislativo" "Câmara de Maceió (Analista Legislativo)"
  , Tuple "camaramaceioprocurador" "Câmara de Maceió (Procurador)"
  , Tuple "camarapolicial" "Câmara dos Deputados (Policial Legislativo Federal)"
  , Tuple "camarasalvadoradministrativo" "CM Salvador (Analista, Administrativa)"
  , Tuple "camarasalvadoradvogado" "CM Salvador (Advogado Legislativo)"
  , Tuple "camarasalvadorassistente" "CM Salvador (Assistente Legislativo)"
  , Tuple "camarasalvadorcontratos" "CM Salvador (Analista, Licitação e Contratos)"
  , Tuple "camarasalvadorcontroladoria" "CM Salvador (Analista, Controladoria)"
  , Tuple "camarasalvadordesenvolvimento" "CM Salvador (Analista, Desenvolvimento de Pessoas)"
  , Tuple "camarasalvadorlegislativo" "CM Salvador (Analista, Área Legislativa)"
  , Tuple "camarasalvadorouvidoria" "CM Salvador (Analista, Ouvidoria)"
  , Tuple "camarasalvadorpessoas" "CM Salvador (Analista, Gestão de Pessoas)"
  , Tuple "camarasalvadorqualidade" "CM Salvador (Analista, Gestão da Qualidade)"
  , Tuple "camarasalvadortaquigrafia" "CM Salvador (Analista, Taquigrafia)"
  , Tuple "camarasalvadortramitacao" "CM Salvador (Analista, Tramitação)"
  , Tuple "campobomrsassistente" "Pref. Campo Bom (Assistente Administrativo)"
  , Tuple "campobomrsauxiliar" "Pref. Campo Bom (Auxiliar Administrativo Escolar)"
  , Tuple "campobomrscontador" "Pref. Campo Bom (Contador)"
  , Tuple "campobomrscozinha" "Pref. Campo Bom (Serviços de Cozinha)"
  , Tuple "campobomrsmanutencao" "Pref. Campo Bom (Atividades Gerais de Manutenção)"
  , Tuple "campobomrsprocurador" "Pref. Campo Bom (Procurador)"
  , Tuple "campobomrstecnico" "Pref. Campo Bom (Técnico em Contabilidade)"
  , Tuple "campobomrstesouraria" "Pref. Campo Bom (Assistente de Tesouraria)"
  , Tuple "campobomrstesoureiro" "Pref. Campo Bom (Tesoureiro)"
  , Tuple "campobomrstransito" "Pref. Campo Bom (Fiscal de Trânsito)"
  , Tuple "camposborgesrsassistente" "Pref. Campos Borges (Assistente Social)"
  , Tuple "camposborgesrsmecanico" "Pref. Campos Borges (Mecânico)"
  , Tuple "camposborgesrsmotorista" "Pref. Campos Borges (Motorista)"
  , Tuple "camposborgesrsoficial" "Pref. Campos Borges (Oficial Administrativo)"
  , Tuple "canaaadministrativo" "Pref. Canaã dos Carajás (Agente Administrativo)"
  , Tuple "canaaagente" "Pref. Canaã dos Carajás (Agente de Serviços, Médio)"
  , Tuple "canaacontrole" "Pref. Canaã dos Carajás (Analista de Controle Interno)"
  , Tuple "canaaenfermeiro" "Pref. Canaã dos Carajás (Enfermeiro, Conhecimentos Gerais)"
  , Tuple "canaafundamental" "Pref. Canaã dos Carajás (Agente de Serviços, Fundamental)"
  , Tuple "canaageral" "Pref. Canaã dos Carajás (Agente de Serviços Gerais)"
  , Tuple "canaapedagogo" "Pref. Canaã dos Carajás (Pedagogo, Conhecimentos Gerais)"
  , Tuple "canaaprocurador" "Pref. Canaã dos Carajás (Procurador)"
  , Tuple "canaaprofessor" "Pref. Canaã dos Carajás (Professor, Conhecimentos Gerais)"
  , Tuple "canaasaude" "Pref. Canaã dos Carajás (Farmacêutico, Conhecimentos Gerais)"
  , Tuple "canaaseguranca" "Pref. Canaã dos Carajás (Segurança Patrimonial)"
  , Tuple "canaatecnico" "Pref. Canaã dos Carajás (Agente de Serviços Técnicos)"
  , Tuple "capaocanoarsadvogado" "Pref. Capão da Canoa (Advogado)"
  , Tuple "capaocanoarsagente" "Pref. Capão da Canoa (Agente Administrativo)"
  , Tuple "capaocanoarsfiscal" "Pref. Capão da Canoa (Fiscal)"
  , Tuple "capaocanoarsinstalador" "Pref. Capão da Canoa (Instalador Hidráulico)"
  , Tuple "capaocanoarsreceita" "Pref. Capão da Canoa (Agente Fiscal da Receita Municipal)"
  , Tuple "capaocanoarstecnicoadm" "Pref. Capão da Canoa (Técnico em Administração)"
  , Tuple "capaocanoarstecnicocont" "Pref. Capão da Canoa (Técnico em Contabilidade)"
  , Tuple "capesestatistico" "Capes (Analista, Estatística)"
  , Tuple "capivarirsadvogado" "Pref. Capivari do Sul (Advogado)"
  , Tuple "capivarirsagenteadm" "Pref. Capivari do Sul (Agente Administrativo Auxiliar)"
  , Tuple "capivarirsauditortrib" "Pref. Capivari do Sul (Auditor Tributário)"
  , Tuple "capivarirscontador" "Pref. Capivari do Sul (Contador)"
  , Tuple "capivarirscontrole" "Pref. Capivari do Sul (Auditor de Controle Interno)"
  , Tuple "capivarirsservicos" "Pref. Capivari do Sul (Auxiliar de Serviços Gerais)"
  , Tuple "capivarirstecnicorh" "Pref. Capivari do Sul (Técnico em Recursos Humanos)"
  , Tuple "capivarirstesoureiro" "Pref. Capivari do Sul (Tesoureiro)"
  , Tuple "caraguatatubaadvogado" "Pref. Caraguatatuba (Advogado)"
  , Tuple "caraguatatubaagente" "Pref. Caraguatatuba (Agente Administrativo)"
  , Tuple "caraguatatubaauxiliar" "Pref. Caraguatatuba (Auxiliar de Serviços Gerais)"
  , Tuple "caraguatatubacontabilidade" "Pref. Caraguatatuba (Técnico em Contabilidade)"
  , Tuple "caraguatatubacontador" "Pref. Caraguatatuba (Contador)"
  , Tuple "caraguatatubacontrolador" "Pref. Caraguatatuba (Controlador Interno)"
  , Tuple "caraguatatubafiscal" "Pref. Caraguatatuba (Fiscal Municipal)"
  , Tuple "caraguatatubamotorista" "Pref. Caraguatatuba (Motorista)"
  , Tuple "caraguatatubapeb" "Pref. Caraguatatuba (Professor, Conhecimentos Gerais)"
  , Tuple "caraguatatubaposturas" "Pref. Caraguatatuba (Fiscal de Posturas)"
  , Tuple "caraguatatubaprocurador" "Pref. Caraguatatuba (Procurador)"
  , Tuple "caraguatatubatributos" "Pref. Caraguatatuba (Fiscal de Tributos)"
  , Tuple "cariacicaesguarda" "Pref. Cariacica (Guarda Municipal)"
  , Tuple "carlosbarbosarsauditor" "Pref. Carlos Barbosa (Auditor Tributário)"
  , Tuple "carlosbarbosarscontador" "Pref. Carlos Barbosa (Contador)"
  , Tuple "carlosbarbosarsenferm" "Pref. Carlos Barbosa (Técnico em Enfermagem)"
  , Tuple "carlosbarbosarsproc" "Pref. Carlos Barbosa (Procurador)"
  , Tuple "caruaruadministracao" "CM Caruaru (Analista, Administração)"
  , Tuple "caruarucontabilidade" "CM Caruaru (Analista, Contabilidade)"
  , Tuple "caruarudireito" "CM Caruaru (Analista, Direito)"
  , Tuple "caruarutecnico" "CM Caruaru (Técnico Legislativo)"
  , Tuple "casadamoedadesigner" "Casa da Moeda (Analista de Produção)"
  , Tuple "casadamoedatecnico" "Casa da Moeda (Técnico de Segurança)"
  , Tuple "casteloesapoioescolar" "Pref. Castelo (Operador de Apoio Escolar)"
  , Tuple "casteloesauditor" "Pref. Castelo (Auditor Público Interno)"
  , Tuple "casteloescontador" "Pref. Castelo (Contador)"
  , Tuple "casteloesfiscalobras" "Pref. Castelo (Agente Fiscal de Obras)"
  , Tuple "casteloesfiscaltributos" "Pref. Castelo (Agente Fiscal de Tributos)"
  , Tuple "casteloesoperadoradm" "Pref. Castelo (Operador de Serviços Administrativos)"
  , Tuple "casteloesprocurador" "Pref. Castelo (Procurador Municipal)"
  , Tuple "casteloesprofessor" "Pref. Castelo (Professor)"
  , Tuple "casteloessecretarioescolar" "Pref. Castelo (Secretário Escolar)"
  , Tuple "caubradvogado" "CAU-BR (Advogado)"
  , Tuple "caubranalista" "CAU-BR (Analista Técnico)"
  , Tuple "caubrassistente" "CAU-BR (Assistente Administrativo)"
  , Tuple "caubrassistenteti" "CAU-BR (Assistente de TI)"
  , Tuple "caubrcontador" "CAU-BR (Contador)"
  , Tuple "caubrfinanceiro" "CAU-BR (Assistente Financeiro)"
  , Tuple "caubrti" "CAU-BR (Analista de TI)"
  , Tuple "caumgadvogado" "CAU-MG (Advogado)"
  , Tuple "caumgassistente" "CAU-MG (Assistente Administrativo)"
  , Tuple "caumgcontador" "CAU-MG (Contador)"
  , Tuple "caumgfiscalizacao" "CAU-MG (Assistente de Fiscalização)"
  , Tuple "cauroarquiteto" "CAU-RO (Arquiteto e Urbanista)"
  , Tuple "cauroauxiliar" "CAU-RO (Auxiliar Administrativo)"
  , Tuple "caursadministrador" "CAU-RS (Administrador)"
  , Tuple "caursassessorjuridico" "CAU-RS (Assessor Jurídico)"
  , Tuple "caursassistente" "CAU-RS (Assistente de Atendimento e Fiscalização)"
  , Tuple "caurscontador" "CAU-RS (Contador)"
  , Tuple "caursfinanceiro" "CAU-RS (Analista Financeiro)"
  , Tuple "cbmaloficial" "CBM-AL (Oficial)"
  , Tuple "cbmalsoldado" "CBM-AL (Soldado)"
  , Tuple "cbmamoficial" "CBM-AM (Oficial)"
  , Tuple "cbmamsoldado" "CBM-AM (Soldado)"
  , Tuple "cbmcetenente" "CBM-CE (Tenente, Curso de Formação)"
  , Tuple "cbmerjcadete" "CBMERJ (Cadete)"
  , Tuple "cbmmapraca" "CBM-MA (Praça Combatente)"
  , Tuple "cbmpacfo" "CBM-PA (Oficial)"
  , Tuple "cbmpasoldado" "CBM-PA (Soldado)"
  , Tuple "cbmroengenheiro" "CBM-RO (Engenheiro)"
  , Tuple "cbmrooficial" "CBM-RO (Oficial)"
  , Tuple "cbmtocadete" "CBM-TO (Cadete)"
  , Tuple "cbmtopraca" "CBM-TO (Praça)"
  , Tuple "cdanalista" "Câmara dos Deputados (Analista)"
  , Tuple "cdeputadoscoff" "Câmara dos Deputados (Consultor de Orçamento)"
  , Tuple "cdeputadosconsultorarea1" "Câmara dos Deputados (Consultor, Área I)"
  , Tuple "cdeputadosconsultorarea10" "Câmara dos Deputados (Consultor, Área X)"
  , Tuple "cdeputadosconsultorarea12" "Câmara dos Deputados (Consultor, Área XII)"
  , Tuple "cdeputadosconsultorarea13" "Câmara dos Deputados (Consultor, Área XIII)"
  , Tuple "cdeputadosconsultorarea14" "Câmara dos Deputados (Consultor, Área XIV)"
  , Tuple "cdeputadosconsultorarea15" "Câmara dos Deputados (Consultor, Área XV)"
  , Tuple "cdeputadosconsultorarea16" "Câmara dos Deputados (Consultor, Área XVI)"
  , Tuple "cdeputadosconsultorarea17" "Câmara dos Deputados (Consultor, Área XVII)"
  , Tuple "cdeputadosconsultorarea19" "Câmara dos Deputados (Consultor, Área XIX)"
  , Tuple "cdeputadosconsultorarea2" "Câmara dos Deputados (Consultor, Área II)"
  , Tuple "cdeputadosconsultorarea20" "Câmara dos Deputados (Consultor, Área XX)"
  , Tuple "cdeputadosconsultorarea21" "Câmara dos Deputados (Consultor, Área XXI)"
  , Tuple "cdeputadosconsultorarea22" "Câmara dos Deputados (Consultor, Área XXII)"
  , Tuple "cdeputadosconsultorarea3" "Câmara dos Deputados (Consultor, Área III)"
  , Tuple "cdeputadosconsultorarea4" "Câmara dos Deputados (Consultor, Área IV)"
  , Tuple "cdeputadosconsultorarea5" "Câmara dos Deputados (Consultor, Área V)"
  , Tuple "cdeputadosconsultorarea7" "Câmara dos Deputados (Consultor, Área VII)"
  , Tuple "cdeputadosconsultorarea8" "Câmara dos Deputados (Consultor, Área VIII)"
  , Tuple "cdeputadosconsultorarea9" "Câmara dos Deputados (Consultor, Área IX)"
  , Tuple "cdeputadosconsultorgerais" "Câmara dos Deputados (Consultor Legislativo)"
  , Tuple "cdeputadoscontador" "Câmara dos Deputados (Contador)"
  , Tuple "cdeputadosgerais" "Câmara dos Deputados (Analista Legislativo)"
  , Tuple "cdeputadosinformatica" "Câmara dos Deputados (Informática Legislativa)"
  , Tuple "cdeputadosmaterial" "Câmara dos Deputados (Material e Patrimônio)"
  , Tuple "cdeputadossaude" "Câmara dos Deputados (Analista, Saúde e Assistência)"
  , Tuple "cdeputadostecnica" "Câmara dos Deputados (Técnico Legislativo, Específica)"
  , Tuple "cdeputadostecnicagerais" "Câmara dos Deputados (Técnico Legislativo)"
  , Tuple "cdtecnico" "Câmara dos Deputados (Técnico)"
  , Tuple "ceasarsadministrador" "Ceasa-RS (Administrador)"
  , Tuple "ceasarsadvogado" "Ceasa-RS (Advogado)"
  , Tuple "ceasarsagronomo" "Ceasa-RS (Engenheiro Agrônomo)"
  , Tuple "ceasarscontador" "Ceasa-RS (Contador)"
  , Tuple "ceasarsteccontabil" "Ceasa-RS (Técnico em Contabilidade)"
  , Tuple "ceeedadministrador" "CEEE-D (Administrador)"
  , Tuple "ceeedadvogado" "CEEE-D (Advogado)"
  , Tuple "ceeedassistentecomercial" "CEEE-D (Assistente Administrativo, Comercial)"
  , Tuple "ceeedassistenteservicos" "CEEE-D (Assistente Administrativo, Serviços Administrativos)"
  , Tuple "ceeedcontador" "CEEE-D (Contador)"
  , Tuple "ceeedeconomista" "CEEE-D (Economista)"
  , Tuple "ceeedtecnicocontabil" "CEEE-D (Técnico em Contabilidade)"
  , Tuple "ceeedteleatendimento" "CEEE-D (Assistente Administrativo, Teleatendimento)"
  , Tuple "cerquilhospagenteendemias" "Pref. Cerquilho (Agente de Controle de Endemias)"
  , Tuple "cerquilhospagenteescolar" "Pref. Cerquilho (Agente de Organização Escolar)"
  , Tuple "cerquilhospagenteoperacional" "Pref. Cerquilho (Agente Operacional)"
  , Tuple "cerquilhospalmoxarife" "Pref. Cerquilho (Almoxarife)"
  , Tuple "cerquilhospauxiliarescritorio" "Pref. Cerquilho (Auxiliar de Escritório)"
  , Tuple "cerquilhospauxiliarlimpeza" "Pref. Cerquilho (Auxiliar de Limpeza)"
  , Tuple "cerquilhospcontador" "Pref. Cerquilho (Contador)"
  , Tuple "cerquilhospcozinheira" "Pref. Cerquilho (Cozinheira)"
  , Tuple "cerquilhospeletricistaautos" "Pref. Cerquilho (Eletricista de Autos)"
  , Tuple "cerquilhospfiscalobrasposturas" "Pref. Cerquilho (Fiscal de Obras e Posturas)"
  , Tuple "cerquilhospfiscalrendas" "Pref. Cerquilho (Fiscal de Rendas)"
  , Tuple "cerquilhospguardacivil" "Pref. Cerquilho (Guarda Civil Municipal)"
  , Tuple "cerquilhosplavador" "Pref. Cerquilho (Lavador)"
  , Tuple "cerquilhospmerendeiraservente" "Pref. Cerquilho (Merendeira Servente)"
  , Tuple "cerquilhospmotoristapesados" "Pref. Cerquilho (Motorista de Veículos Pesados)"
  , Tuple "cerquilhospoperarioservgerais" "Pref. Cerquilho (Operário de Serviços Gerais)"
  , Tuple "cerquilhosppebinfantil" "Pref. Cerquilho (PEB, Educação Infantil / Creche)"
  , Tuple "cerquilhosppebpreescola" "Pref. Cerquilho (PEB, Pré-escola)"
  , Tuple "cerquilhospprocuradorjur" "Pref. Cerquilho (Procurador Jurídico Municipal)"
  , Tuple "cerquilhosptesoureiro" "Pref. Cerquilho (Tesoureiro Geral do Município)"
  , Tuple "cerrograndecmdiretor" "CM Cerro Grande (Diretor Administrativo)"
  , Tuple "cerrograndersagente" "Pref. Cerro Grande (Agente Administrativo)"
  , Tuple "cerrograndersauditor" "Pref. Cerro Grande (Auditor Fiscal)"
  , Tuple "cerrogranderscontador" "Pref. Cerro Grande (Contador)"
  , Tuple "cerrograndersmonitor" "Pref. Cerro Grande (Monitor de Ensino)"
  , Tuple "cerrograndersoficial" "Pref. Cerro Grande (Oficial Administrativo)"
  , Tuple "cerrograndersprocurador" "Pref. Cerro Grande (Procurador Jurídico)"
  , Tuple "cgealanalista" "CGE-AL (Analista)"
  , Tuple "cgeceauditor" "CGE-CE (Auditor)"
  , Tuple "cgeceauditorcontrolesocial" "CGE-CE (Auditor, Controle Social)"
  , Tuple "cgeceauditorcorreicao" "CGE-CE (Auditor, Correição)"
  , Tuple "cgeceauditorformacao" "CGE-CE (Auditor de Controle Interno, Curso de Formação)"
  , Tuple "cgemaauditor" "CGE-MA (Auditor do Estado)"
  , Tuple "cgemaauditorbasicos" "CGE-MA (Auditor do Estado, Básicos)"
  , Tuple "cgepbauditor" "CGE-PB (Auditor de Contas Públicas)"
  , Tuple "cgepbgovernamental" "CGE-PB (Auditor Governamental)"
  , Tuple "cgepbobras" "CGE-PB (Auditor de Obras)"
  , Tuple "cgerjauditor" "CGE-RJ (Auditor)"
  , Tuple "cgescadministracao" "CGE-SC (Auditor, Administração)"
  , Tuple "cgescauditor" "CGE-SC (Auditor do Estado)"
  , Tuple "cgesccontabeis" "CGE-SC (Auditor, Contábeis)"
  , Tuple "cgescdireito" "CGE-SC (Auditor, Direito)"
  , Tuple "cgesceconomia" "CGE-SC (Auditor, Economia)"
  , Tuple "cgespauditor" "CGE-SP (Auditor)"
  , Tuple "cgespauditoria" "CGE-SP (Auditor, Auditoria)"
  , Tuple "cgespcontabilidade" "CGE-SP (Auditor, Contabilidade)"
  , Tuple "cgespcorreicao" "CGE-SP (Auditor, Correição)"
  , Tuple "cgespobras" "CGE-SP (Auditor, Obras)"
  , Tuple "cgmcuiabaauditor" "CGM Cuiabá (Auditor Interno)"
  , Tuple "cgmportovelhoauditor" "CGM Porto Velho (Auditor)"
  , Tuple "cgmportovelhocontador" "CGM Porto Velho (Contador)"
  , Tuple "cgmportovelhotecnico" "CGM Porto Velho (Técnico de Controle Interno)"
  , Tuple "cgmrjcontador" "CGM-RJ (Contador)"
  , Tuple "cgmrjtecnico" "CGM-RJ (Técnico de Controle Interno)"
  , Tuple "cguauditor" "CGU (Auditor Federal)"
  , Tuple "cguauditorcontabil" "CGU (Auditor, Contabilidade)"
  , Tuple "cguauditorcorreicao" "CGU (Auditor, Correição)"
  , Tuple "cgutecnico" "CGU (Técnico Federal)"
  , Tuple "chapadaguimaraesmtprocurador" "Pref. Chapada dos Guimarães (Procurador Municipal Substituto)"
  , Tuple "chuirsadvogado" "Pref. Chuí (Advogado)"
  , Tuple "chuirsagenteadm" "Pref. Chuí (Agente Administrativo)"
  , Tuple "chuirscontador" "Pref. Chuí (Contador)"
  , Tuple "chuirscontroleinterno" "Pref. Chuí (Técnico de Controle Interno)"
  , Tuple "chuirscoveiro" "Pref. Chuí (Coveiro)"
  , Tuple "chuirsfiscaltributos" "Pref. Chuí (Fiscal de Tributos)"
  , Tuple "chuirsmonitor" "Pref. Chuí (Monitor de Transporte)"
  , Tuple "cisdesteanalista" "CISDESTE (Analista Administrativo)"
  , Tuple "cisdesteassistente" "CISDESTE (Assistente Administrativo)"
  , Tuple "cisdesteauxiliar" "CISDESTE (Auxiliar Administrativo)"
  , Tuple "cisdesteauxiliarfarmacia" "CISDESTE (Auxiliar de Farmácia)"
  , Tuple "cisdestecontador" "CISDESTE (Contador)"
  , Tuple "cisdesteenfermeiro" "CISDESTE (Enfermeiro)"
  , Tuple "cisdesteenfermeirotrabalho" "CISDESTE (Enfermeiro do Trabalho)"
  , Tuple "cisdesteoperadorfrota" "CISDESTE (Operador de Frota)"
  , Tuple "cisdestetecnicoenfermagem" "CISDESTE (Técnico de Enfermagem)"
  , Tuple "cisdestetecnicoseguranca" "CISDESTE (Técnico em Segurança do Trabalho)"
  , Tuple "cmaanalista" "CM Aracaju (Analista Administrativo)"
  , Tuple "cmaanalistalegislativo" "CM Aracaju (Analista Legislativo)"
  , Tuple "cmaassistente" "CM Aracaju (Assistente Administrativo)"
  , Tuple "cmaassistentelegislativo" "CM Aracaju (Assistente Legislativo)"
  , Tuple "cmacontador" "CM Aracaju (Contador)"
  , Tuple "cmacrelandiaacanalista" "CM Acrelândia (Analista Legislativo)"
  , Tuple "cmacrelandiaacauxiliar" "CM Acrelândia (Auxiliar Administrativo)"
  , Tuple "cmacrelandiaaccontador" "CM Acrelândia (Contador)"
  , Tuple "cmacrelandiaacpregoeiro" "CM Acrelândia (Agente de Contratação, Pregoeiro)"
  , Tuple "cmacrelandiaacprocurador" "CM Acrelândia (Procurador Jurídico)"
  , Tuple "cmacrelandiaacservicosgerais" "CM Acrelândia (Auxiliar de Serviços Gerais)"
  , Tuple "cmaprocurador" "CM Aracaju (Procurador)"
  , Tuple "cmaredator" "CM Aracaju (Redator)"
  , Tuple "cmataquigrafo" "CM Aracaju (Técnico em Taquigrafia)"
  , Tuple "cmboavistaprocurador" "Câmara de Boa Vista (Procurador)"
  , Tuple "cmbragarsprocurador" "CM Braga (Procurador Jurídico)"
  , Tuple "cmbragarsservente" "CM Braga (Servente)"
  , Tuple "cmbragarstecnico" "CM Braga (Técnico em Contabilidade)"
  , Tuple "cmcacoalrobracal" "CM Cacoal (Braçal)"
  , Tuple "cmcacoalrointerpretelibras" "CM Cacoal (Intérprete de Libras)"
  , Tuple "cmcacoalromanutencao" "CM Cacoal (Agente de Manutenção e Reparos)"
  , Tuple "cmcacoalrotecnicoinformatica" "CM Cacoal (Técnico em Informática)"
  , Tuple "cmfmoratospagentemanutencao" "CM Francisco Morato (Agente de Manutenção Predial)"
  , Tuple "cmfmoratospassessorcomsocial" "CM Francisco Morato (Assessor de Comunicação Social)"
  , Tuple "cmfmoratospcontroladorinterno" "CM Francisco Morato (Controlador Interno)"
  , Tuple "cmfmoratospoficialadm" "CM Francisco Morato (Oficial Administrativo)"
  , Tuple "cmfmoratospoficialestoque" "CM Francisco Morato (Oficial de Estoque e Patrimônio)"
  , Tuple "cmfmoratosptecnicoinformatica" "CM Francisco Morato (Técnico em Informática)"
  , Tuple "cmfmoratosptecnicolegislativo" "CM Francisco Morato (Técnico Legislativo)"
  , Tuple "cmforadvogado" "CM Fortaleza (Advogado)"
  , Tuple "cmforagente" "CM Fortaleza (Agente Administrativo)"
  , Tuple "cmforconsultoradm" "CM Fortaleza (Consultor, Administração Pública)"
  , Tuple "cmforconsultordh" "CM Fortaleza (Consultor, Direitos Humanos)"
  , Tuple "cmforconsultorlegislativo" "CM Fortaleza (Consultor, Processo Legislativo)"
  , Tuple "cmforconsultororcamento" "CM Fortaleza (Consultor, Orçamento)"
  , Tuple "cmforcontador" "CM Fortaleza (Contador)"
  , Tuple "cmforengenheiro" "CM Fortaleza (Engenheiro Civil)"
  , Tuple "cmforgestaopessoas" "CM Fortaleza (Analista de Gestão de Pessoas)"
  , Tuple "cmforredacao" "CM Fortaleza (Analista de Redação)"
  , Tuple "cmforrevisao" "CM Fortaleza (Analista de Revisão)"
  , Tuple "cmimbersadvogado" "CM Imbé (Advogado)"
  , Tuple "cmimbersassistenteadm" "CM Imbé (Assistente Administrativo)"
  , Tuple "cmimbersrh" "CM Imbé (Auxiliar de Recursos Humanos)"
  , Tuple "cmimbersservicosgerais" "CM Imbé (Auxiliar de Serviços Gerais)"
  , Tuple "cmimberstecnicocontabil" "CM Imbé (Técnico Contábil)"
  , Tuple "cmjaruroagente" "CM Jaru (Agente Administrativo)"
  , Tuple "cmjarurotelefonista" "CM Jaru (Telefonista)"
  , Tuple "cmjiparanaromotorista" "CM Ji-Paraná (Motorista)"
  , Tuple "cmjiparanaroprocurador" "CM Ji-Paraná (Procurador)"
  , Tuple "cmjiparanarotecnicoti" "CM Ji-Paraná (Técnico de Informática)"
  , Tuple "cmmirandibapeagenteadm" "CM Mirandiba (Agente Administrativo)"
  , Tuple "cmmirandibapeauxservgerais" "CM Mirandiba (Auxiliar de Serviços Gerais)"
  , Tuple "cmmirandibapeouvidor" "CM Mirandiba (Ouvidor)"
  , Tuple "cmolindapecontroladoria" "CM Olinda (Analista Legislativo, Controladoria Interna)"
  , Tuple "cmolindapejuridica" "CM Olinda (Analista Legislativo, Jurídica)"
  , Tuple "cmolindapeteclegadm" "CM Olinda (Técnico Legislativo, Administrativa)"
  , Tuple "cmouropretoroagenteadm" "CM Ouro Preto do Oeste (Agente Administrativo)"
  , Tuple "cmouropretoroassistente" "CM Ouro Preto do Oeste (Assistente Jurídico)"
  , Tuple "cmouropretorocontador" "CM Ouro Preto do Oeste (Contador)"
  , Tuple "cmouropretoromotorista" "CM Ouro Preto do Oeste (Motorista de Veículos)"
  , Tuple "cmpalmeiraalanalistarh" "CM Palmeira dos Índios (Analista de Recursos Humanos)"
  , Tuple "cmpalmeiraalassistadm" "CM Palmeira dos Índios (Assistente Administrativo)"
  , Tuple "cmpalmeiraalauxservgerais" "CM Palmeira dos Índios (Auxiliar de Serviços Gerais)"
  , Tuple "cmpalmeiraalvigia" "CM Palmeira dos Índios (Vigia)"
  , Tuple "cmportovelhoroanalista" "CM Porto Velho (Analista Legislativo)"
  , Tuple "cmportovelhoroanalistati" "CM Porto Velho (Analista de TI)"
  , Tuple "cmportovelhorotaquigrafo" "CM Porto Velho (Taquígrafo)"
  , Tuple "cmrecifeassessor" "CM Recife (Assessor Jurídico)"
  , Tuple "cmrecifeassistente" "CM Recife (Assistente Administrativo)"
  , Tuple "cmrecifeconsultor" "CM Recife (Consultor, Administração e Tributação)"
  , Tuple "cmrecifeconsultorseg" "CM Recife (Consultor, Segurança Pública)"
  , Tuple "cmrecifecontador" "CM Recife (Contador)"
  , Tuple "cmrecifegestor" "CM Recife (Gestor de Controle Interno)"
  , Tuple "cmriobrilhantemsauxadm" "CM Rio Brilhante (Auxiliar Administrativo)"
  , Tuple "cmriobrilhantemsauxservicos" "CM Rio Brilhante (Auxiliar de Serviços Internos)"
  , Tuple "cmriobrilhantemscerimonial" "CM Rio Brilhante (Agente de Cerimonial)"
  , Tuple "cmriobrilhantemscontador" "CM Rio Brilhante (Contador)"
  , Tuple "cmriobrilhantemscontrolador" "CM Rio Brilhante (Controlador Interno)"
  , Tuple "cmriobrilhantemstecleg" "CM Rio Brilhante (Técnico Legislativo)"
  , Tuple "cmriobrilhantemstecrh" "CM Rio Brilhante (Técnico de Recursos Humanos)"
  , Tuple "cmrolimdemouraagente" "CM Rolim de Moura (Agente Administrativo)"
  , Tuple "cmrolimdemouraartificecopa" "CM Rolim de Moura (Artífice de Copa)"
  , Tuple "cmrolimdemouraassessorproc" "CM Rolim de Moura (Assessor de Procurador)"
  , Tuple "cmrolimdemouradiretormaterial" "CM Rolim de Moura (Diretor de Material e Patrimônio)"
  , Tuple "cmrolimdemouratecnico" "CM Rolim de Moura (Técnico Legislativo)"
  , Tuple "cmrondonopolismtagenteadm" "CM Rondonópolis (Agente Administrativo)"
  , Tuple "cmrondonopolismtlegislativo" "CM Rondonópolis (Analista do Legislativo, Processo Legislativo)"
  , Tuple "cmrondonopolismtprocurador" "CM Rondonópolis (Procurador Jurídico)"
  , Tuple "cmrondonopolismtredacao" "CM Rondonópolis (Analista do Legislativo, Redação e Revisão)"
  , Tuple "cmsaofeliperoadvogado" "CM São Felipe d'Oeste (Advogado)"
  , Tuple "cmsorocabaspanalistaorcamento" "CM Sorocaba (Analista Orçamentário e Financeiro)"
  , Tuple "cmsorocabaspanalistarh" "CM Sorocaba (Analista de Recursos Humanos)"
  , Tuple "cmsorocabaspcontadorii" "CM Sorocaba (Contador II)"
  , Tuple "cmsorocabaspoficialcomunicacao" "CM Sorocaba (Oficial de Comunicação)"
  , Tuple "cmsorocabaspoficiallegislativo" "CM Sorocaba (Oficial Legislativo)"
  , Tuple "cmsorocabaspportaria" "CM Sorocaba (Agente de Apoio Legislativo I, Portaria)"
  , Tuple "cmsorocabaspprocuradorleg" "CM Sorocaba (Procurador Legislativo)"
  , Tuple "cmsorocabaspprodutorconteudo" "CM Sorocaba (Produtor de Conteúdo)"
  , Tuple "cmspadministracao" "CM São Paulo (Consultor, Administração)"
  , Tuple "cmspcontador" "CM São Paulo (Consultor, Contador)"
  , Tuple "cmspeconomia" "CM São Paulo (Consultor, Economia)"
  , Tuple "cmspprocurador" "CM São Paulo (Procurador Legislativo)"
  , Tuple "cmsprevisao" "CM São Paulo (Consultor, Registro e Revisão)"
  , Tuple "cmsptaquigrafia" "CM São Paulo (Técnico, Taquigrafia)"
  , Tuple "cmsptecnico" "CM São Paulo (Técnico Legislativo)"
  , Tuple "cmsptecnicocontabil" "CM São Paulo (Técnico, Contabilidade)"
  , Tuple "cmverdejantepeauxservgerais" "CM Verdejante (Auxiliar de Serviços Gerais)"
  , Tuple "cmverdejantepecomissao" "CM Verdejante (Assistente Legislativo de Comissão Parlamentar)"
  , Tuple "cmverdejantepecontabil" "CM Verdejante (Assistente Legislativo Contábil)"
  , Tuple "cmverdejantepecontroleinterno" "CM Verdejante (Analista Legislativo, Controle Interno)"
  , Tuple "cmverdejantepeouvidoria" "CM Verdejante (Analista Legislativo, Ouvidoria)"
  , Tuple "cmverdejantepeporteiro" "CM Verdejante (Porteiro)"
  , Tuple "cmvilavelhaesassessor" "CM Vila Velha (Assessor Legislativo)"
  , Tuple "cmvilavelhaesassistente" "CM Vila Velha (Assistente Legislativo)"
  , Tuple "cmvilavelhaesauditor" "CM Vila Velha (Auditor Interno)"
  , Tuple "cmvilavelhaesauxiliar" "CM Vila Velha (Auxiliar de Coordenação)"
  , Tuple "cmvilavelhaescontador" "CM Vila Velha (Contador)"
  , Tuple "cmvilavelhaesprocurador" "CM Vila Velha (Procurador)"
  , Tuple "cmvilavelhaesredator" "CM Vila Velha (Redator de Atas)"
  , Tuple "cmvilavelhaestecnicoinformatica" "CM Vila Velha (Técnico em Informática)"
  , Tuple "cmvilhenaroadministrador" "CM Vilhena (Analista Administrativo)"
  , Tuple "cmvilhenaroanalistati" "CM Vilhena (Analista de TI)"
  , Tuple "cmvilhenaroauditor" "CM Vilhena (Auditor Interno)"
  , Tuple "cmvilhenarocontabilidade" "CM Vilhena (Analista, Contabilidade)"
  , Tuple "cmvilhenarocontador" "CM Vilhena (Contador)"
  , Tuple "cmvilhenarodireito" "CM Vilhena (Analista, Direito)"
  , Tuple "cmvilhenarofinanceiro" "CM Vilhena (Analista Financeiro)"
  , Tuple "cmvilhenaroletras" "CM Vilhena (Analista, Letras)"
  , Tuple "cmvilhenarolicitacao" "CM Vilhena (Analista de Licitação)"
  , Tuple "cmvilhenaroouvidoria" "CM Vilhena (Analista de Ouvidoria)"
  , Tuple "cmvitoriapeanalistalegislativo" "CM Vitória de Santo Antão (Analista Legislativo)"
  , Tuple "cmvitoriaperecepcionista" "CM Vitória de Santo Antão (Recepcionista)"
  , Tuple "cmvitoriapevigia" "CM Vitória de Santo Antão (Vigia)"
  , Tuple "cnjanalista" "CNJ (Analista Judiciário)"
  , Tuple "cnjtecnico" "CNJ (Técnico Judiciário)"
  , Tuple "cnjtecnicoti" "CNJ (Técnico de Programação)"
  , Tuple "cnmpcontabilidade" "CNMP (Analista, Contabilidade)"
  , Tuple "cnmpgestao" "CNMP (Analista, Gestão Pública)"
  , Tuple "cnmpseguranca" "CNMP (Técnico, Segurança Institucional)"
  , Tuple "cnmptecnico" "CNMP (Técnico)"
  , Tuple "cnmpti" "CNMP (Analista de TI)"
  , Tuple "cnparecismtagenteeducacional" "Pref. Campo Novo do Parecis (Agente Educacional Infantil)"
  , Tuple "cnparecismtprofessoringles" "Pref. Campo Novo do Parecis (Professor de Inglês)"
  , Tuple "cnpqadministracao" "CNPq (Analista, Administração)"
  , Tuple "cnpqanalista" "CNPq (Analista)"
  , Tuple "cnpqcontabil" "CNPq (Analista, Contabilidade)"
  , Tuple "cnpqpessoal" "CNPq (Administração de Pessoal)"
  , Tuple "cnpqpoliticas" "CNPq (Gestão de Projetos)"
  , Tuple "codebaadministrador" "CODEBA (Analista, Administração)"
  , Tuple "codebaadvogado" "CODEBA (Analista, Advogado)"
  , Tuple "codebacontador" "CODEBA (Analista, Contador)"
  , Tuple "codebaeconomista" "CODEBA (Analista, Economista)"
  , Tuple "codebagestao" "CODEBA (Analista, Gestão Portuária)"
  , Tuple "codebaguarda" "CODEBA (Guarda Portuário)"
  , Tuple "codebatecnico" "CODEBA (Técnico Portuário)"
  , Tuple "codemigadvogado" "CODEMIG (Advogado)"
  , Tuple "codemiganalista" "CODEMIG (Analista)"
  , Tuple "codemigcontador" "CODEMIG (Contador)"
  , Tuple "codemigestrategico" "CODEMIG (Analista Estratégico)"
  , Tuple "codemigestrategicoprojetos" "CODEMIG (Analista Estratégico de Projetos)"
  , Tuple "codemignegocios" "CODEMIG (Analista de Negócios)"
  , Tuple "codemigparticipacoes" "CODEMIG (Analista de Participações)"
  , Tuple "codemigprojetos" "CODEMIG (Analista de Projetos)"
  , Tuple "codevasfadm" "Codevasf (Analista, Administração)"
  , Tuple "codevasfadministrador" "Codevasf (Analista, Administração)"
  , Tuple "codevasfassessor" "Codevasf (Assessor Jurídico)"
  , Tuple "codevasfcontabil" "Codevasf (Analista, Contabilidade)"
  , Tuple "codevasfcontador" "Codevasf (Analista, Contabilidade)"
  , Tuple "codevasfeconomista" "Codevasf (Analista, Economia)"
  , Tuple "codevasfengenheirocivil" "Codevasf (Analista, Engenharia Civil)"
  , Tuple "codevasfengenheiropesca" "Codevasf (Analista, Engenharia de Pesca)"
  , Tuple "codevasfestatistico" "Codevasf (Analista, Estatística)"
  , Tuple "codevasfinformatica" "Codevasf (Analista, Tecnologia da Informação)"
  , Tuple "codevasfpublicidade" "Codevasf (Analista, Publicidade e Propaganda)"
  , Tuple "colidermtadvogado" "Pref. Colíder (Advogado)"
  , Tuple "colidermtagente" "Pref. Colíder (Agente Administrativo)"
  , Tuple "colidermtanalista" "Pref. Colíder (Analista Administrativo)"
  , Tuple "colidermtanalistatributario" "Pref. Colíder (Analista Tributário)"
  , Tuple "colidermtcontador" "Pref. Colíder (Contador)"
  , Tuple "colidermtcontrolador" "Pref. Colíder (Controlador Interno)"
  , Tuple "colidermtcontroleinterno" "Pref. Colíder (Agente de Controle Interno)"
  , Tuple "colidermtfiscaltributos" "Pref. Colíder (Fiscal de Tributos)"
  , Tuple "colidermttecnicoeducacional" "Pref. Colíder (Técnico Administrativo Educacional)"
  , Tuple "compesaadministrador" "COMPESA (Administrador)"
  , Tuple "compesaadvogado" "COMPESA (Advogado)"
  , Tuple "compesaagente" "COMPESA (Agente de Saneamento)"
  , Tuple "compesaanalista" "COMPESA (Analista de Gestão)"
  , Tuple "compesaanalistapessoas" "COMPESA (Analista de Gestão de Pessoas)"
  , Tuple "compesaassistente" "COMPESA (Assistente de Saneamento)"
  , Tuple "compesaassistenteti" "COMPESA (Assistente, TI)"
  , Tuple "compesacomercial" "COMPESA (Assistente Comercial)"
  , Tuple "compesacontabilidade" "COMPESA (Técnico, Contabilidade)"
  , Tuple "compesacontador" "COMPESA (Contador)"
  , Tuple "compesaeconomista" "COMPESA (Economista)"
  , Tuple "compesagestaopessoas" "COMPESA (Gestão de Pessoas)"
  , Tuple "compesatecnicocontabil" "COMPESA (Técnico em Contabilidade)"
  , Tuple "conchasspguardamunicipal" "Pref. Conchas (Guarda Municipal)"
  , Tuple "conderadministrador" "CONDER (Administrador)"
  , Tuple "conderadvogado" "CONDER (Advogado)"
  , Tuple "condercontador" "CONDER (Contador)"
  , Tuple "condertecnicoadm" "CONDER (Técnico em Administração)"
  , Tuple "condertecnicocontabil" "CONDER (Técnico em Contabilidade)"
  , Tuple "congonhinhaspradvogado" "Pref. Congonhinhas (Advogado)"
  , Tuple "congonhinhaspragente" "Pref. Congonhinhas (Agente Administrativo)"
  , Tuple "congonhinhasprconstrucao" "Pref. Congonhinhas (Agente de Construção Civil)"
  , Tuple "congonhinhasprcontador" "Pref. Congonhinhas (Contador)"
  , Tuple "congonhinhasprfiscal" "Pref. Congonhinhas (Fiscal de Tributos)"
  , Tuple "coqueiralmgadvogado" "Pref. Coqueiral (Advogado)"
  , Tuple "coqueiralmgauxiliar" "Pref. Coqueiral (Auxiliar Administrativo IV)"
  , Tuple "coqueiralmgauxiliar2" "Pref. Coqueiral (Auxiliar Administrativo II)"
  , Tuple "coqueiralmgcontador" "Pref. Coqueiral (Contador)"
  , Tuple "coqueiralmgfiscal" "Pref. Coqueiral (Fiscal de Tributos Municipais II)"
  , Tuple "cordilheiracmanalista" "CM Cordilheira Alta (Analista Administrativo)"
  , Tuple "cordilheiracmprocurador" "CM Cordilheira Alta (Procurador Legislativo)"
  , Tuple "cordilheirascagentesaude" "Pref. Cordilheira Alta (Agente Comunitário de Saúde)"
  , Tuple "cordilheirascanalistarh" "Pref. Cordilheira Alta (Analista de Recursos Humanos)"
  , Tuple "cordilheirascfiscal" "Pref. Cordilheira Alta (Fiscal de Tributos, Obras e Vigilância Sanitária)"
  , Tuple "corenamadministrador" "Coren-AM (Administrador)"
  , Tuple "corenamcontador" "Coren-AM (Contador)"
  , Tuple "corencefiscal" "COREN-CE (Enfermeiro Fiscal)"
  , Tuple "corencetecnico" "COREN-CE (Técnico Administrativo)"
  , Tuple "corenrradministrador" "COREN-RR (Analista Administrativo, Administrador)"
  , Tuple "corenrradvogado" "COREN-RR (Analista Administrativo, Advogado)"
  , Tuple "corenrrassistente" "COREN-RR (Assistente Administrativo)"
  , Tuple "corenrrcontador" "COREN-RR (Analista Administrativo, Contador)"
  , Tuple "corenrrfinanceiro" "COREN-RR (Analista Administrativo, Financeiro)"
  , Tuple "corensefiscal" "COREN-SE (Enfermeiro Fiscal)"
  , Tuple "corensetecnico" "COREN-SE (Técnico Administrativo)"
  , Tuple "coronelbicacorsagente" "Pref. Coronel Bicaco (Agente Administrativo)"
  , Tuple "coronelbicacorscontador" "Pref. Coronel Bicaco (Contador)"
  , Tuple "coronelbicacorscontrole" "Pref. Coronel Bicaco (Agente de Controle Interno)"
  , Tuple "coronelbicacorseducacion" "Pref. Coronel Bicaco (Agente Administrativo Educacional)"
  , Tuple "coronelbicacorsfiscal" "Pref. Coronel Bicaco (Fiscal de Contratos)"
  , Tuple "coronelbicacorsinfantil" "Pref. Coronel Bicaco (Professor de Educação Infantil)"
  , Tuple "coronelbicacorsmerendeir" "Pref. Coronel Bicaco (Merendeira)"
  , Tuple "coronelbicacorsmotorista" "Pref. Coronel Bicaco (Motorista)"
  , Tuple "coronelbicacorspreviden" "Pref. Coronel Bicaco (Agente Administrativo Previdenciário)"
  , Tuple "coronelbicacorsprocura" "Pref. Coronel Bicaco (Procurador)"
  , Tuple "coronelbicacorssaude" "Pref. Coronel Bicaco (Agente Comunitário de Saúde)"
  , Tuple "costamarquesroagenteadm" "Pref. Costa Marques (Agente Administrativo)"
  , Tuple "costamarquesroagenteeducacao" "Pref. Costa Marques (Agente Administrativo, Educação)"
  , Tuple "costamarquesroagenteendemias" "Pref. Costa Marques (Agente de Combate a Endemias)"
  , Tuple "costamarquesroagentesaude" "Pref. Costa Marques (Agente de Saúde)"
  , Tuple "costamarquesrocontador" "Pref. Costa Marques (Contador)"
  , Tuple "costamarquesrodentista" "Pref. Costa Marques (Cirurgião Dentista)"
  , Tuple "costamarquesrofiscaltributario" "Pref. Costa Marques (Fiscal Tributário)"
  , Tuple "costamarquesrofonoaudiologo" "Pref. Costa Marques (Fonoaudiólogo)"
  , Tuple "costamarquesromerendeira" "Pref. Costa Marques (Merendeira)"
  , Tuple "cpnujeadministrativo" "CPNU Justiça Eleitoral (Analista Administrativo)"
  , Tuple "cpnujecontabilidade" "CPNU Justiça Eleitoral (Analista, Contabilidade)"
  , Tuple "cpnujeestatistica" "CPNU Justiça Eleitoral (Analista, Estatística)"
  , Tuple "cpnujepolicial" "CPNU Justiça Eleitoral (Polícia Judicial)"
  , Tuple "cprmanalista" "CPRM (Analista, Administração)"
  , Tuple "cprmassistente" "CPRM (Técnico, Assistente Administrativo)"
  , Tuple "cprmcontabil" "CPRM (Analista, Contabilidade)"
  , Tuple "cprmdireito" "CPRM (Analista, Direito)"
  , Tuple "cprmpesquisador" "CPRM (Pesquisador)"
  , Tuple "cprmtecnico" "CPRM (Técnico)"
  , Tuple "crarsadministrador" "CRA-RS (Administrador)"
  , Tuple "crarsadvogado" "CRA-RS (Advogado)"
  , Tuple "crarsauxiliar" "CRA-RS (Auxiliar Administrativo)"
  , Tuple "crarsauxiliaradm" "CRA-RS (Auxiliar Administrativo)"
  , Tuple "crarscontador" "CRA-RS (Contador)"
  , Tuple "crarsfiscal" "CRA-RS (Fiscal)"
  , Tuple "crarsrecursoshumanos" "CRA-RS (Tecnólogo em Recursos Humanos)"
  , Tuple "crcmsauxadministrativo" "CRC-MS (Auxiliar Administrativo)"
  , Tuple "crcmscontador" "CRC-MS (Contador)"
  , Tuple "crcroassistente" "CRC-RO (Assistente Administrativo)"
  , Tuple "crcrocontador" "CRC-RO (Contador)"
  , Tuple "cref19advogado" "CREF19/AL (Advogado)"
  , Tuple "cref19contador" "CREF19/AL (Contador)"
  , Tuple "crefitoauxiliar" "CREFITO-6 (Auxiliar Administrativo)"
  , Tuple "crefitofiscal" "CREFITO-6 (Agente Fiscal)"
  , Tuple "crefrsadministrador" "CREF2-RS (Administrador)"
  , Tuple "crefrsadvogado" "CREF2-RS (Advogado)"
  , Tuple "crefrsauxiliar" "CREF2-RS (Auxiliar de Processos Administrativos)"
  , Tuple "crefrscontador" "CREF2-RS (Contador)"
  , Tuple "crefrsfiscal" "CREF2-RS (Agente de Fiscalização)"
  , Tuple "cremersassistente" "CREMERS (Assistente Administrativo)"
  , Tuple "cremerscontabil" "CREMERS (Analista Contábil)"
  , Tuple "cremersfiscal" "CREMERS (Agente Fiscal)"
  , Tuple "cremersprocurador" "CREMERS (Procurador)"
  , Tuple "crfrsadvogado" "CRF-RS (Advogado)"
  , Tuple "crfrsagenteadm" "CRF-RS (Agente Administrativo)"
  , Tuple "crfrsassistenterh" "CRF-RS (Assistente de Recursos Humanos)"
  , Tuple "crfrscontador" "CRF-RS (Contador)"
  , Tuple "criciumascauditor" "Pref. Criciúma (Auditor Fiscal da Receita Municipal)"
  , Tuple "criciumascfiscaltributos" "Pref. Criciúma (Fiscal de Tributos da Receita Municipal)"
  , Tuple "criciumaschigienizador" "Pref. Criciúma (Higienizador)"
  , Tuple "criciumascmanutencao" "Pref. Criciúma (Agente de Manutenção, Vigilância e Limpeza)"
  , Tuple "criciumascprocurador" "Pref. Criciúma (Procurador do Município)"
  , Tuple "criciumascsocial" "Pref. Criciúma (Assistente Social)"
  , Tuple "criciumasctecnico" "Pref. Criciúma (Técnico Administrativo e Ocupacional)"
  , Tuple "crmaccontador" "CRM-AC (Contador)"
  , Tuple "crmvpbassistente" "CRMV-PB (Assistente Administrativo)"
  , Tuple "crmvpbfiscal" "CRMV-PB (Fiscal)"
  , Tuple "crmvrsadministrativoa" "CRMV-RS (Auxiliar Administrativo A)"
  , Tuple "crmvrsadministrativob" "CRMV-RS (Auxiliar Administrativo B)"
  , Tuple "crmvrsadministrativod" "CRMV-RS (Auxiliar Administrativo D)"
  , Tuple "crmvrsadvogado" "CRMV-RS (Advogado)"
  , Tuple "crmvrsalmoxarife" "CRMV-RS (Almoxarife)"
  , Tuple "crmvrsauxiliarcontabil" "CRMV-RS (Auxiliar Contábil)"
  , Tuple "crmvrsauxiliarfinanceiro" "CRMV-RS (Auxiliar Financeiro)"
  , Tuple "crmvrsauxiliarpatrimonio" "CRMV-RS (Auxiliar de Patrimônio)"
  , Tuple "crmvrstecnicocontabil" "CRMV-RS (Técnico Contábil)"
  , Tuple "cromaadvogado" "CRO-MA (Advogado)"
  , Tuple "cromaagente" "CRO-MA (Agente Administrativo)"
  , Tuple "cromtassistente" "CRO-MT (Assistente Administrativo, Geral)"
  , Tuple "cromtassistentefiscal" "CRO-MT (Assistente Administrativo, Fiscal)"
  , Tuple "cromtcopeira" "CRO-MT (Copeira)"
  , Tuple "cromtfinanceiro" "CRO-MT (Analista Administrativo, Financeiro)"
  , Tuple "cromtlicitacao" "CRO-MT (Analista Administrativo, Compras e Licitação)"
  , Tuple "croroassistenteadministrativo" "CRO-RO (Assistente Administrativo)"
  , Tuple "croroauxiliaradministrativo" "CRO-RO (Auxiliar Administrativo)"
  , Tuple "crorocontador" "CRO-RO (Contador)"
  , Tuple "crprsadministrador" "CRP-RS (Administrador)"
  , Tuple "crprsassistente" "CRP-RS (Assistente Administrativo)"
  , Tuple "crprsassistenteadm" "CRP-RS (Assistente Administrativo)"
  , Tuple "crprscontador" "CRP-RS (Contador)"
  , Tuple "crprsteccontabil" "CRP-RS (Técnico de Contabilidade)"
  , Tuple "crprstecnico" "CRP-RS (Técnico de Contabilidade)"
  , Tuple "crqprauxiliar" "CRQ-PR (Auxiliar Administrativo)"
  , Tuple "crqprcontador" "CRQ-PR (Contador)"
  , Tuple "crqprfiscal" "CRQ-PR (Agente Fiscal)"
  , Tuple "crqprjuridico" "CRQ-PR (Assessor Jurídico)"
  , Tuple "crqprtecnico" "CRQ-PR (Auxiliar Técnico de Fiscalização)"
  , Tuple "cruzaltarsadministrador" "Pref. Cruz Alta (Administrador)"
  , Tuple "cruzaltarsagenteii" "Pref. Cruz Alta (Agente Administrativo II)"
  , Tuple "cruzaltarsagenteiii" "Pref. Cruz Alta (Agente Administrativo III)"
  , Tuple "cruzaltarsagentetransito" "Pref. Cruz Alta (Agente Fiscal de Trânsito)"
  , Tuple "cruzaltarsauxiliar" "Pref. Cruz Alta (Auxiliar de Ensino)"
  , Tuple "cruzaltarscontador" "Pref. Cruz Alta (Contador)"
  , Tuple "cruzaltarsfiscambiental" "Pref. Cruz Alta (Fiscal Ambiental)"
  , Tuple "cruzaltarsfiscavaliador" "Pref. Cruz Alta (Fiscal Avaliador)"
  , Tuple "cruzaltarsprocurador" "Pref. Cruz Alta (Procurador)"
  , Tuple "cruzaltarsprofinfantil" "Pref. Cruz Alta (Professor de Educação Infantil)"
  , Tuple "cruzaltarsteccontabil" "Pref. Cruz Alta (Técnico em Contabilidade)"
  , Tuple "cruzaltarstesouraria" "Pref. Cruz Alta (Agente de Tesouraria)"
  , Tuple "cruzaltarstesoureiro" "Pref. Cruz Alta (Tesoureiro)"
  , Tuple "cruzaltensersagricola" "Pref. Cruzaltense (Técnico Agrícola)"
  , Tuple "cruzaltensersatendente" "Pref. Cruzaltense (Atendente Administrativo)"
  , Tuple "cruzaltenserscontrole" "Pref. Cruzaltense (Auditor de Controle Interno)"
  , Tuple "cruzaltensersmerendeira" "Pref. Cruzaltense (Merendeira)"
  , Tuple "cruzaltensersprocurador" "Pref. Cruzaltense (Procurador Geral)"
  , Tuple "cruzaltensersservicos" "Pref. Cruzaltense (Auxiliar de Serviços Gerais)"
  , Tuple "cruzaltensersvigilante" "Pref. Cruzaltense (Vigilante Sanitarista, Epidemiológico Ambiental e Saúde do Trabalhador)"
  , Tuple "ctitecnologista" "CTI Renato Archer (Tecnologista)"
  , Tuple "cuiabaadministrador" "Pref. Cuiabá (Administrador Hospitalar)"
  , Tuple "cuiabaauditor" "Pref. Cuiabá (Auditor Fiscal)"
  , Tuple "cuiabaauditortarde" "Pref. Cuiabá (Auditor Fiscal, Prova 2)"
  , Tuple "cuiabafazendaauditor" "Pref. Cuiabá (Auditor Fiscal, 2014)"
  , Tuple "cuiabafazendatributario" "Pref. Cuiabá (Auditor Fiscal, 2014, Prova 2)"
  , Tuple "cuiabasaudemedico" "Pref. Cuiabá (Médico, Conhecimentos Gerais)"
  , Tuple "cuiabasaudetecnico" "Pref. Cuiabá (Técnico de Enfermagem)"
  , Tuple "cujubimrocontroladorinterno" "Pref. Cujubim (Controlador Interno)"
  , Tuple "cujubimrotecnicosuporte" "Pref. Cujubim (Técnico em Suporte e Manutenção em Equipamento de Informática)"
  , Tuple "cvmanalista" "CVM (Analista)"
  , Tuple "cvmanalistagestao" "CVM (Analista, Gestão)"
  , Tuple "cvminspetor" "CVM (Inspetor)"
  , Tuple "cvminspetorcontabil" "CVM (Inspetor, Contabilidade)"
  , Tuple "dataprevadministracao" "DATAPREV (Analista, Administração e Governança)"
  , Tuple "dataprevadministrador" "DATAPREV (Analista, Administração)"
  , Tuple "dataprevadvogado" "DATAPREV (Analista, Advocacia)"
  , Tuple "dataprevauxiliar" "DATAPREV (Nível Médio)"
  , Tuple "dataprevcontabil" "DATAPREV (Analista, Contabilidade, 2026)"
  , Tuple "dataprevcontabilidade" "DATAPREV (Analista, Contabilidade, 2024)"
  , Tuple "dataprevcontador" "DATAPREV (Analista, Contabilidade)"
  , Tuple "dataprevengeletrica" "DATAPREV (Analista, Engenharia Elétrica)"
  , Tuple "dataprevengenharia" "DATAPREV (Analista, Engenharia Civil)"
  , Tuple "dataprevfinancas" "DATAPREV (Analista, Finanças)"
  , Tuple "dataprevfinanceiro" "DATAPREV (Analista, Finanças, 2026)"
  , Tuple "dataprevgovernanca" "DATAPREV (Analista, Governança)"
  , Tuple "dataprevlogistica" "DATAPREV (Analista, Logística)"
  , Tuple "dataprevnegocio" "DATAPREV (Analista, Negócio)"
  , Tuple "dataprevpessoas" "DATAPREV (Analista, Gestão de Pessoas)"
  , Tuple "dataprevseguranca" "DATAPREV (Analista, Segurança do Trabalho)"
  , Tuple "depen" "DEPEN"
  , Tuple "depenagente" "DEPEN (Agente)"
  , Tuple "depencfp" "DEPEN (Curso de Formação, 1ª prova)"
  , Tuple "depencfp2" "DEPEN (Curso de Formação, 2ª prova)"
  , Tuple "depenespecialista" "DEPEN (Especialista)"
  , Tuple "depenespecialista2" "DEPEN (Especialista em Execução Penal)"
  , Tuple "depentecnico" "DEPEN (Técnico)"
  , Tuple "deralassessor" "DER-AL (Assessor Técnico Rodoviário)"
  , Tuple "detranaladministracao" "DETRAN-AL (Analista, Administração)"
  , Tuple "detranalassistente" "DETRAN-AL (Assistente de Trânsito)"
  , Tuple "detranaldireito" "DETRAN-AL (Analista, Direito)"
  , Tuple "detranalestatistica" "DETRAN-AL (Analista, Estatística)"
  , Tuple "dnitanalista" "DNIT (Analista Administrativo)"
  , Tuple "dompedritorsagente" "Pref. Dom Pedrito (Agente de Cadastramento em Programas Sociais)"
  , Tuple "dompedritorsauxiliar" "Pref. Dom Pedrito (Auxiliar de Serviços de Saúde)"
  , Tuple "dompedritorscontador" "Pref. Dom Pedrito (Contador)"
  , Tuple "dompedritorsprocurador" "Pref. Dom Pedrito (Procurador)"
  , Tuple "dompedritorstecnico" "Pref. Dom Pedrito (Técnico em Contabilidade)"
  , Tuple "dpdfadministrador" "DPDF (Analista, Administração)"
  , Tuple "dpdfanalista" "DPDF (Analista, Área Judiciária)"
  , Tuple "dpdfassistente" "DPDF (Analista, Serviço Social)"
  , Tuple "dpdfcontador" "DPDF (Analista, Contabilidade)"
  , Tuple "dpdfdefensor" "DPDF (Defensor)"
  , Tuple "dpdfeconomista" "DPDF (Analista, Economia)"
  , Tuple "dpdfinformatica" "DPDF (Analista, Informática)"
  , Tuple "dpdfpsicologo" "DPDF (Analista, Psicologia)"
  , Tuple "dpeacdefensor" "DPE-AC (Defensor)"
  , Tuple "dpealdefensor" "DPE-AL (Defensor)"
  , Tuple "dpepadefensor" "DPE-PA (Defensor)"
  , Tuple "dpepedefensor" "DPE-PE (Defensor)"
  , Tuple "dperjdefensor" "DPE-RJ (Defensor Público)"
  , Tuple "dperjestatistico" "DPE-RJ (Técnico Superior, Estatística)"
  , Tuple "dperjjuridico" "DPE-RJ (Técnico Superior Jurídico)"
  , Tuple "dperjtecnico" "DPE-RJ (Técnico Médio)"
  , Tuple "dperjtecnicosuperior" "DPE-RJ (Técnico Superior)"
  , Tuple "dperoadministracao" "DPE-RO (Analista, Administração)"
  , Tuple "dperoadministrador" "DPE-RO (Analista, Administração)"
  , Tuple "dperoadministrador2" "DPE-RO (Analista, Administração)"
  , Tuple "dperoassistente" "DPE-RO (Analista, Assistência Social)"
  , Tuple "dperocontabil" "DPE-RO (Analista Contábil)"
  , Tuple "dperocontador" "DPE-RO (Analista, Contabilidade)"
  , Tuple "dperodefensor" "DPE-RO (Defensor)"
  , Tuple "dperoengenheiro" "DPE-RO (Analista, Engenharia)"
  , Tuple "dperojuridico" "DPE-RO (Analista Jurídico)"
  , Tuple "dperooficial" "DPE-RO (Oficial de Diligência)"
  , Tuple "dperopsicologo" "DPE-RO (Analista, Psicologia)"
  , Tuple "dperoredacao" "DPE-RO (Analista, Redação)"
  , Tuple "dperotecnicoadm" "DPE-RO (Técnico Administrativo)"
  , Tuple "dperotecnicocontabil" "DPE-RO (Técnico, Contabilidade)"
  , Tuple "dperotecnicocontabil2" "DPE-RO (Técnico, Contabilidade)"
  , Tuple "dperotecnicoinformatica" "DPE-RO (Técnico, Informática)"
  , Tuple "dpersadministracao" "DPE-RS (Analista Administrativo)"
  , Tuple "dpersanalista" "DPE-RS (Analista Jurídico)"
  , Tuple "dperscontador" "DPE-RS (Analista Contábil)"
  , Tuple "dperstecnico" "DPE-RS (Técnico)"
  , Tuple "dpetodefensor" "DPE-TO (Defensor)"
  , Tuple "dpgemsdefensor" "DPE-MS (Defensor Público)"
  , Tuple "dpgerjadministrador" "DPE-RJ (Técnico Superior, Administração)"
  , Tuple "dpgerjcontador" "DPE-RJ (Técnico Superior, Contábeis)"
  , Tuple "dpgerjdefensor" "DPE-RJ (Defensor Público)"
  , Tuple "dpgerjestatistico" "DPE-RJ (Técnico Superior, Estatística)"
  , Tuple "dpgerjjuridico" "DPE-RJ (Técnico Superior Jurídico)"
  , Tuple "dpgerjtecnico" "DPE-RJ (Técnico Médio)"
  , Tuple "dpmtadministrador" "DPE-MT (Analista Administrador)"
  , Tuple "dpmtadvogado" "DPE-MT (Analista Advogado)"
  , Tuple "dpmtassistente" "DPE-MT (Assistente Administrativo)"
  , Tuple "dpmtcontador" "DPE-MT (Analista Contador)"
  , Tuple "dpmtgabinete" "DPE-MT (Assistente de Gabinete)"
  , Tuple "dptbaperitocriminal" "DPT-BA (Perito Criminal, Curso de Formação)"
  , Tuple "dptbaperitomedicolegista" "DPT-BA (Perito Médico-Legista, Curso de Formação)"
  , Tuple "dptbaperitoodontolegal" "DPT-BA (Perito Odonto-Legal, Curso de Formação)"
  , Tuple "dptbaperitotecnico" "DPT-BA (Perito Técnico, Curso de Formação, 3ª Aplicação)"
  , Tuple "dptbaperitotecnico2" "DPT-BA (Perito Técnico, Curso de Formação, 2ª Aplicação)"
  , Tuple "dptbaperitotecnico3" "DPT-BA (Perito Técnico, Curso de Formação, 1ª Aplicação)"
  , Tuple "dpuagente" "DPU (Agente Administrativo)"
  , Tuple "dpuanalista" "DPU (Analista Administrativo)"
  , Tuple "dpucontador" "DPU (Contador)"
  , Tuple "dpupsicologo" "DPU (Psicólogo)"
  , Tuple "dputecnicoeducacional" "DPU (Técnico em Assuntos Educacionais)"
  , Tuple "ebserhadvogado" "EBSERH (Advogado)"
  , Tuple "ebserhanalistageral" "EBSERH (Analista Administrativo)"
  , Tuple "ebserhassistencial" "EBSERH (Área Assistencial, Superior)"
  , Tuple "ebserhassistente" "EBSERH (Assistente Administrativo)"
  , Tuple "ebserhcontador" "EBSERH (Analista, Contabilidade)"
  , Tuple "ebserheconomia" "EBSERH (Analista, Economia e Estatística)"
  , Tuple "ebserhgestao" "EBSERH (Analista Administrativo)"
  , Tuple "ebserhgestaohospitalar" "EBSERH (Analista, Gestão Hospitalar)"
  , Tuple "ebserhmedico" "EBSERH (Médico, Conhecimentos Básicos)"
  , Tuple "ebserhmedico2" "EBSERH (Médico, 2026)"
  , Tuple "ebserhtecnicocontabil" "EBSERH (Técnico, Contabilidade)"
  , Tuple "ebserhtecnicosaude" "EBSERH (Área Assistencial, Técnico)"
  , Tuple "ebserhtecnologo" "EBSERH (Tecnólogo em Gestão Pública)"
  , Tuple "eldoradorsadministrador" "Pref. Eldorado do Sul (Administrador)"
  , Tuple "eldoradorsatendente" "Pref. Eldorado do Sul (Atendente de Creche)"
  , Tuple "eldoradorsauxiliar" "Pref. Eldorado do Sul (Auxiliar Administrativo)"
  , Tuple "eldoradorscontador" "Pref. Eldorado do Sul (Contador)"
  , Tuple "eldoradorsmotorista" "Pref. Eldorado do Sul (Motorista)"
  , Tuple "eldoradorstesoureiro" "Pref. Eldorado do Sul (Tesoureiro)"
  , Tuple "eletrocaradministrador" "Eletrocar (Administrador)"
  , Tuple "eletrocaradvogado" "Eletrocar (Advogado)"
  , Tuple "eletrocarcontador" "Eletrocar (Contador)"
  , Tuple "eletrocareconomista" "Eletrocar (Economista)"
  , Tuple "eletrocareletrotecnico" "Eletrocar (Eletrotécnico)"
  , Tuple "eletrocaroficialadm" "Eletrocar (Oficial Administrativo)"
  , Tuple "eletrocarteccontabil" "Eletrocar (Técnico em Contabilidade)"
  , Tuple "eletronuclearadministrador" "Eletronuclear (Administrador)"
  , Tuple "eletronuclearadvogado" "Eletronuclear (Advogado)"
  , Tuple "eletronuclearauditor" "Eletronuclear (Engenheiro Auditor)"
  , Tuple "eletronuclearcontador" "Eletronuclear (Contador)"
  , Tuple "eletronucleareconomista" "Eletronuclear (Economista)"
  , Tuple "eletronuclearproducao" "Eletronuclear (Engenheiro de Produção)"
  , Tuple "eletronucleartecnico" "Eletronuclear (Nível Médio)"
  , Tuple "emapadministrativo" "EMAP (Administrativo)"
  , Tuple "emapassistente" "EMAP (Assistente)"
  , Tuple "emapcomunicacao" "EMAP (Analista Portuário, Comunicação)"
  , Tuple "emapcontratos" "EMAP (Analista Portuário, Contratos)"
  , Tuple "emapenfermeiro" "EMAP (Analista Portuário, Enfermagem)"
  , Tuple "emapengenheirocivil" "EMAP (Especialista Portuário, Engenharia Civil)"
  , Tuple "emapfinanceiro" "EMAP (Financeiro)"
  , Tuple "emapjuridico" "EMAP (Jurídico)"
  , Tuple "emapplanejamento" "EMAP (Analista Portuário, Planejamento e Controle)"
  , Tuple "embrapaanalista" "Embrapa (Analista)"
  , Tuple "embrapaanalista2" "Embrapa (Analista)"
  , Tuple "embrapaarticulacao" "Embrapa (Analista, Articulação Político-Institucional)"
  , Tuple "embrapaassistente" "Embrapa (Assistente)"
  , Tuple "embrapaassistenteanimal" "Embrapa (Assistente, Manejo Animal)"
  , Tuple "embrapaassistentelaboratorio" "Embrapa (Assistente, Laboratório)"
  , Tuple "embrapaauditoria" "Embrapa (Analista, Auditoria Contábil)"
  , Tuple "embrapacienciadados" "Embrapa (Analista, Ciência de Dados)"
  , Tuple "embrapacomunicacao" "Embrapa (Analista, Transferência de Tecnologia e Comunicação)"
  , Tuple "embrapadesenvolvimentohumano" "Embrapa (Analista, Desenvolvimento Humano)"
  , Tuple "embrapaengenhariadados" "Embrapa (Analista, Engenharia de Dados)"
  , Tuple "embrapaestatistica" "Embrapa (Analista, Métodos Quantitativos)"
  , Tuple "embrapafolhapagamento" "Embrapa (Analista, Folha de Pagamento)"
  , Tuple "embrapagovernanca" "Embrapa (Analista, Governança e Estratégia)"
  , Tuple "embrapainfraestrutura" "Embrapa (Analista, Infraestrutura)"
  , Tuple "embrapainovacaosocial" "Embrapa (Analista, Inovação Social)"
  , Tuple "embrapainteligencia" "Embrapa (Analista, Planejamento Estratégico)"
  , Tuple "embrapajuridico" "Embrapa (Analista, Direito)"
  , Tuple "embrapaparcerias" "Embrapa (Analista, Instrumentos de Parceria)"
  , Tuple "embrapapesquisador" "Embrapa (Pesquisador)"
  , Tuple "embrapapessoas" "Embrapa (Analista, Administração de Pessoas)"
  , Tuple "embrapaprojetos" "Embrapa (Analista, Gestão de Projetos)"
  , Tuple "embrapaqualidade" "Embrapa (Analista, Gestão da Qualidade Laboratorial)"
  , Tuple "embrapariscos" "Embrapa (Analista, Riscos e Conformidade)"
  , Tuple "embrapasaudeocupacional" "Embrapa (Analista, Saúde Ocupacional)"
  , Tuple "embrapasuprimento" "Embrapa (Analista, Suprimento e Serviços)"
  , Tuple "embrapatecnico" "Embrapa (Técnico)"
  , Tuple "embrapatecnicocontabil" "Embrapa (Técnico, Contabilidade)"
  , Tuple "embrapatecnicogestao" "Embrapa (Técnico, Suporte à Gestão)"
  , Tuple "embrapatecnicomanutencao" "Embrapa (Técnico, Monitoramento Preditivo)"
  , Tuple "embrapatecnicopatrimonio" "Embrapa (Técnico, Ativos Patrimoniais)"
  , Tuple "emprelanalista" "Emprel (Analista de Infraestrutura)"
  , Tuple "emprelsistemas" "Emprel (Analista de Sistemas)"
  , Tuple "enamjuiz" "ENAM (Magistratura)"
  , Tuple "enamjuizreaplicacao" "ENAM (Magistratura, Reaplicação)"
  , Tuple "epeadministracao" "EPE (Analista, Administração)"
  , Tuple "epeadvogado" "EPE (Advogado)"
  , Tuple "epecontabilidade" "EPE (Analista, Contabilidade)"
  , Tuple "epegovernanca" "EPE (Analista, Governança Corporativa)"
  , Tuple "epepesquisa" "EPE (Analista de Pesquisa Energética)"
  , Tuple "eperh" "EPE (Analista, Recursos Humanos)"
  , Tuple "erechimprevtecnico" "Instituto Erechinense de Previdência (Técnico Previdenciário)"
  , Tuple "erechimrsadministrador" "Pref. Erechim (Administrador)"
  , Tuple "erechimrsassistente" "Pref. Erechim (Assistente Administrativo)"
  , Tuple "erechimrsassistentesup" "Pref. Erechim (Assistente Administrativo Superior)"
  , Tuple "erechimrsauditorfiscal" "Pref. Erechim (Auditor-Fiscal de Tributos Municipais)"
  , Tuple "erechimrsauxiliar" "Pref. Erechim (Auxiliar Administrativo)"
  , Tuple "erechimrseletricista" "Pref. Erechim (Eletricista de Manutenção e Execução)"
  , Tuple "erechimrsprocurador" "Pref. Erechim (Procurador do Município)"
  , Tuple "erechimrsprofessor" "Pref. Erechim (Professor de Matemática)"
  , Tuple "erechimrstecnicocontabil" "Pref. Erechim (Técnico em Contabilidade)"
  , Tuple "erechimrstecnicopatrim" "Pref. Erechim (Técnico de Patrimônio Histórico, Cultural e Artístico)"
  , Tuple "erechimrstecnicotributos" "Pref. Erechim (Técnico de Tributos Municipais)"
  , Tuple "erechimrstesoureiro" "Pref. Erechim (Tesoureiro)"
  , Tuple "espumosorsagente" "Pref. Espumoso (Agente de Combate às Endemias)"
  , Tuple "espumosorscontador" "Pref. Espumoso (Contador)"
  , Tuple "espumosorscontrole" "Pref. Espumoso (Agente de Controle Interno)"
  , Tuple "espumosorsmotorista" "Pref. Espumoso (Motorista)"
  , Tuple "estacaorsagentesaude" "Pref. Estação (Agente Comunitário de Saúde)"
  , Tuple "estacaorsanalista" "Pref. Estação (Analista Administrativo)"
  , Tuple "estacaorscontador" "Pref. Estação (Contador)"
  , Tuple "estacaorsfiscal" "Pref. Estação (Fiscal Tributário)"
  , Tuple "estacaorsprofessor" "Pref. Estação (Professor de Língua Inglesa)"
  , Tuple "estanciarsagente" "Pref. Estância Velha (Agente Administrativo)"
  , Tuple "estanciarsassistente" "Pref. Estância Velha (Assistente Social)"
  , Tuple "estanciarsauxiliar" "Pref. Estância Velha (Auxiliar de Agente Administrativo)"
  , Tuple "estanciarstesoureiro" "Pref. Estância Velha (Tesoureiro)"
  , Tuple "estanciavelharsagente" "Pref. Estância Velha (Agente Administrativo)"
  , Tuple "estanciavelharsassistsoc" "Pref. Estância Velha (Assistente Social)"
  , Tuple "estanciavelharsauxiliar" "Pref. Estância Velha (Auxiliar de Agente Administrativo)"
  , Tuple "estanciavelharsoperac" "Pref. Estância Velha (Agente Operacional)"
  , Tuple "estanciavelharstecnico" "Pref. Estância Velha (Técnico em Contabilidade)"
  , Tuple "estanciavelharstelefone" "Pref. Estância Velha (Telefonista/Recepcionista)"
  , Tuple "estanciavelharstesouro" "Pref. Estância Velha (Tesoureiro)"
  , Tuple "esteiorsadvogado" "Pref. Esteio (Advogado)"
  , Tuple "esteiorsanalista" "Pref. Esteio (Analista Administrativo)"
  , Tuple "esteiorsassistente" "Pref. Esteio (Assistente Administrativo)"
  , Tuple "esteiorsauditorfiscal" "Pref. Esteio (Auditor Fiscal de Tributos)"
  , Tuple "esteiorscontador" "Pref. Esteio (Contador)"
  , Tuple "esteiorsguarda" "Pref. Esteio (Guarda Municipal)"
  , Tuple "esteiorsmecanico" "Pref. Esteio (Mecânico de Veículos)"
  , Tuple "esteiorssepultador" "Pref. Esteio (Sepultador)"
  , Tuple "estrelavelharsagente" "Pref. Estrela Velha (Agente Comunitário de Saúde)"
  , Tuple "estrelavelharscontador" "Pref. Estrela Velha (Contador)"
  , Tuple "estrelavelharscontrole" "Pref. Estrela Velha (Oficial da Unidade de Controle Interno)"
  , Tuple "estrelavelharsmotorista" "Pref. Estrela Velha (Motorista)"
  , Tuple "estrelavelharsoperador" "Pref. Estrela Velha (Operador de Máquinas)"
  , Tuple "faceliagente" "FACELI (Agente Administrativo)"
  , Tuple "faceliauxiliarsecretaria" "FACELI (Auxiliar de Secretaria)"
  , Tuple "faceliauxsecretaria" "FACELI (Auxiliar de Secretaria)"
  , Tuple "facelicontador" "FACELI (Contador)"
  , Tuple "facelipedagogico" "FACELI (Assistente Técnico Pedagógico)"
  , Tuple "facelisecretarioacademico" "FACELI (Secretário Acadêmico)"
  , Tuple "facelitecnico" "FACELI (Técnico Municipal)"
  , Tuple "facelitecnicoti" "FACELI (Técnico em Tecnologia da Informação e Comunicação)"
  , Tuple "fapealadministracao" "FAPEAL (Gestor em Ciência e Tecnologia, Administração)"
  , Tuple "fapealcontabilidade" "FAPEAL (Gestor em Ciência e Tecnologia, Contabilidade)"
  , Tuple "fapealeconomia" "FAPEAL (Gestor em Ciência e Tecnologia, Economia)"
  , Tuple "farroupilharsadm" "Pref. Farroupilha (Administrador)"
  , Tuple "farroupilharsagente" "Pref. Farroupilha (Agente de Gestão Pública)"
  , Tuple "farroupilharsauditor" "Pref. Farroupilha (Auditor-Fiscal)"
  , Tuple "farroupilharscontador" "Pref. Farroupilha (Contador)"
  , Tuple "farroupilharscontrole" "Pref. Farroupilha (Agente de Controle Interno)"
  , Tuple "farroupilharsengenheiro" "Pref. Farroupilha (Engenheiro de Segurança do Trabalho)"
  , Tuple "farroupilharsjuridico" "Pref. Farroupilha (Analista Jurídico)"
  , Tuple "farroupilharsprocurador" "Pref. Farroupilha (Procurador Municipal)"
  , Tuple "farroupilharsredutor" "Pref. Farroupilha (Agente Redutor de Danos)"
  , Tuple "farroupilharstecnico" "Pref. Farroupilha (Técnico em Contabilidade)"
  , Tuple "faxinalrsagentefiscal" "Pref. Faxinal do Soturno (Agente Fiscal)"
  , Tuple "faxinalrsalmoxarife" "Pref. Faxinal do Soturno (Almoxarife)"
  , Tuple "faxinalrsauxiliar" "Pref. Faxinal do Soturno (Auxiliar Técnico)"
  , Tuple "faxinalrseletricista" "Pref. Faxinal do Soturno (Eletricista)"
  , Tuple "faxinalrsfiscal" "Pref. Faxinal do Soturno (Fiscal e Fiscal Tributário)"
  , Tuple "faxinalrsoperario" "Pref. Faxinal do Soturno (Operário)"
  , Tuple "fbnassistente" "Biblioteca Nacional (Assistente Administrativo)"
  , Tuple "fbnassistentetarde" "Biblioteca Nacional (Assistente Administrativo, Prova 2)"
  , Tuple "fbntecnico" "Biblioteca Nacional (Assistente Técnico)"
  , Tuple "fcjrmcontador" "FCJRM (Contador)"
  , Tuple "fcjrmcontroladorinterno" "FCJRM (Controlador Interno)"
  , Tuple "fhemigadministrador" "FHEMIG (Analista, Administrador)"
  , Tuple "fhemigauxiliar" "FHEMIG (Auxiliar Administrativo)"
  , Tuple "fhemigcontador" "FHEMIG (Analista, Contador)"
  , Tuple "fhemigdireito" "FHEMIG (Analista, Direito)"
  , Tuple "finepcredito" "FINEP (Crédito)"
  , Tuple "finepgestao" "FINEP (Gestão)"
  , Tuple "finepjuridico" "FINEP (Jurídico)"
  , Tuple "fmscanoasrsauxiliar" "FMS Canoas (Auxiliar Administrativo)"
  , Tuple "fmscanoasrscontabil" "FMS Canoas (Técnico em Contabilidade)"
  , Tuple "fmscanoasrscontador" "FMS Canoas (Contador)"
  , Tuple "fmscanoasrstecnico" "FMS Canoas (Técnico Administrativo)"
  , Tuple "fndeespecialista" "FNDE (Especialista)"
  , Tuple "fndeespecialistaespecificos" "FNDE (Especialista)"
  , Tuple "fozpragentefiscal" "Pref. Foz do Iguaçu (Agente Fiscal de Preceitos)"
  , Tuple "fozpragentesaude" "Pref. Foz do Iguaçu (Agente Comunitário de Saúde)"
  , Tuple "fozpranalista" "Pref. Foz do Iguaçu (Analista de Sistema)"
  , Tuple "fozprarquiteto" "Pref. Foz do Iguaçu (Arquiteto)"
  , Tuple "fozprauxiliarturismo" "Pref. Foz do Iguaçu (Auxiliar de Turismo)"
  , Tuple "fozpreducacaofisica" "Pref. Foz do Iguaçu (Professor de Educação Física Nível II)"
  , Tuple "fozprfiscaltributos" "Pref. Foz do Iguaçu (Fiscal de Tributos)"
  , Tuple "fozprmotorista" "Pref. Foz do Iguaçu (Motorista de Veículos Pesados I)"
  , Tuple "fozproperador" "Pref. Foz do Iguaçu (Operador de Computador)"
  , Tuple "fpsadvogado" "Fundação Pró-Sangue (Advogado)"
  , Tuple "fpsanalista" "Fundação Pró-Sangue (Analista Administrativo)"
  , Tuple "fpsauditor" "Fundação Pró-Sangue (Auditor)"
  , Tuple "fpsauxiliar" "Fundação Pró-Sangue (Auxiliar Administrativo)"
  , Tuple "fpsservicosgerais" "Fundação Pró-Sangue (Auxiliar de Serviços Gerais)"
  , Tuple "fub18administrador" "FUB (Administrador)"
  , Tuple "fub18assistente" "FUB (Assistente em Administração)"
  , Tuple "fub18tecnicocontabil" "FUB (Técnico, Contabilidade)"
  , Tuple "fubadministracao" "FUB (Administração)"
  , Tuple "fubadministrador" "FUB (Administrador)"
  , Tuple "fubarquiteto" "FUB (Arquiteto e Urbanista)"
  , Tuple "fubassistente" "FUB (Assistente)"
  , Tuple "fubassistentesocial" "FUB (Assistente Social)"
  , Tuple "fubassuntoseducacionais" "FUB (Técnico em Assuntos Educacionais)"
  , Tuple "fubauditor" "FUB (Auditor)"
  , Tuple "fubauxiliar" "FUB (Auxiliar)"
  , Tuple "fubcontador" "FUB (Contador)"
  , Tuple "fubestatistico" "FUB (Estatístico)"
  , Tuple "fubmedio" "FUB (Nível Médio)"
  , Tuple "fubmusico" "FUB (Músico)"
  , Tuple "fubpsicologo" "FUB (Psicólogo, Organizacional)"
  , Tuple "fubsuperior" "FUB (Nível Superior)"
  , Tuple "fubsuperior2" "FUB (Nível Superior)"
  , Tuple "fubtecnico" "FUB (Técnico)"
  , Tuple "fubtecnicocontabil" "FUB (Técnico em Contabilidade)"
  , Tuple "fubtecnicoti" "FUB (Técnico de TI)"
  , Tuple "funarteassistenteadm" "FUNARTE (Nível Médio)"
  , Tuple "funarteplanejamento" "FUNARTE (Administração e Planejamento)"
  , Tuple "fundacpbagente" "FUNDAC-PB (Agente Socioeducativo)"
  , Tuple "funddrthomasanalistati" "Fundação Dr. Thomas (Analista Municipal, Rede de Computadores)"
  , Tuple "funddrthomastecnico" "Fundação Dr. Thomas (Técnico Municipal, Administrativa)"
  , Tuple "funprespatuaria" "Funpresp-Exe (Atuária)"
  , Tuple "funprespcomercial" "Funpresp-Exe (Comercial)"
  , Tuple "funprespcontabil" "Funpresp-Exe (Contabilidade)"
  , Tuple "funprespestatistica" "Funpresp-Exe (Estatística)"
  , Tuple "funprespexeadministracao" "Funpresp-Exe (Analista, Administração e Planejamento)"
  , Tuple "funprespexeatuaria" "Funpresp-Exe (Analista, Atuária)"
  , Tuple "funprespexeauditoria" "Funpresp-Exe (Analista, Auditoria)"
  , Tuple "funprespexecomercial" "Funpresp-Exe (Analista, Comercial)"
  , Tuple "funprespexecontabil" "Funpresp-Exe (Analista, Contábil)"
  , Tuple "funprespexegovernanca" "Funpresp-Exe (Analista, Governança, Auditoria, Controle e Conformidade)"
  , Tuple "funprespexeinfraestrutura" "Funpresp-Exe (Analista, Infraestrutura e Cibersegurança)"
  , Tuple "funprespexeinvestimentos" "Funpresp-Exe (Analista, Investimentos)"
  , Tuple "funprespexeprevidencia" "Funpresp-Exe (Analista, Previdência)"
  , Tuple "funprespexesistemas" "Funpresp-Exe (Analista, Sistemas e Governança de TI)"
  , Tuple "funprespinvestimentos" "Funpresp-Exe (Investimentos)"
  , Tuple "funprespjudadministrativa" "Funpresp-Jud (Assistente, Área Administrativa)"
  , Tuple "funprespjudadvogado" "Funpresp-Jud (Advogado)"
  , Tuple "funprespjudanalista" "Funpresp-Jud (Analista, Seguridade)"
  , Tuple "funprespjudassistente" "Funpresp-Jud (Assistente)"
  , Tuple "funprespjudatuaria" "Funpresp-Jud (Analista, Atuária)"
  , Tuple "funprespjudatuario" "Funpresp-Jud (Atuário)"
  , Tuple "funprespjudauditoria" "Funpresp-Jud (Auditoria)"
  , Tuple "funprespjudciencia" "Funpresp-Jud (Analista, Ciência de Dados)"
  , Tuple "funprespjudcomunicacao" "Funpresp-Jud (Analista, Jornalismo)"
  , Tuple "funprespjudcontabil" "Funpresp-Jud (Contabilidade)"
  , Tuple "funprespjudcontabilidade" "Funpresp-Jud (Contabilidade)"
  , Tuple "funprespjudcontador" "Funpresp-Jud (Contador)"
  , Tuple "funprespjudcontroleinterno" "Funpresp-Jud (Analista, Controle Interno e Auditoria)"
  , Tuple "funprespjuddireito" "Funpresp-Jud (Direito)"
  , Tuple "funprespjudgestao" "Funpresp-Jud (Gestão)"
  , Tuple "funprespjudinvestimentos" "Funpresp-Jud (Investimentos)"
  , Tuple "funprespjudmarketing" "Funpresp-Jud (Analista, Comunicação e Marketing)"
  , Tuple "funprespjudsecretariado" "Funpresp-Jud (Assistente, Secretariado Executivo)"
  , Tuple "funprespjuridico" "Funpresp-Exe (Analista Jurídico)"
  , Tuple "funprespprevidencia" "Funpresp-Exe (Previdência)"
  , Tuple "funsaumsagentefarmacia" "FUNSAU-MS (Agente de Farmácia)"
  , Tuple "funsaumsassistentesocial" "FUNSAU-MS (Assistente Social)"
  , Tuple "funsaumsauxiliarservicos" "FUNSAU-MS (Auxiliar de Serviços Hospitalares)"
  , Tuple "garanhunspeguardamunicipal" "Pref. Garanhuns (Guarda Municipal)"
  , Tuple "gcmspguarda" "GCM-SP (Guarda Civil Metropolitano)"
  , Tuple "gestorsegurancario" "Pref. Rio de Janeiro (Gestor de Segurança)"
  , Tuple "getuliovargasrsauxiliar" "Pref. Getúlio Vargas (Auxiliar de Secretaria)"
  , Tuple "getuliovargasrscontabil" "Pref. Getúlio Vargas (Contabilista)"
  , Tuple "getuliovargasrscontrole" "Pref. Getúlio Vargas (Agente de Controle Interno)"
  , Tuple "getuliovargasrsescola" "Pref. Getúlio Vargas (Secretário de Escola)"
  , Tuple "getuliovargasrslavador" "Pref. Getúlio Vargas (Borracheiro e Lavador)"
  , Tuple "getuliovargasrsoficial" "Pref. Getúlio Vargas (Oficial Administrativo)"
  , Tuple "ghcadministrador" "GHC (Administrador)"
  , Tuple "ghcadvogado" "GHC (Advogado)"
  , Tuple "ghcauditoria" "GHC (Analista, Auditoria Interna)"
  , Tuple "ghcauxiliar" "GHC (Auxiliar Administrativo)"
  , Tuple "ghccontador" "GHC (Contador)"
  , Tuple "ghcgestaohospitalar" "GHC (Analista, Gestão Hospitalar)"
  , Tuple "ghcgestaopessoas" "GHC (Analista, Gestão de Pessoas)"
  , Tuple "giruarsauditorfiscal" "Pref. Giruá (Auditor Fiscal Municipal)"
  , Tuple "giruarsauxiliaradm" "Pref. Giruá (Auxiliar Administrativo)"
  , Tuple "giruarscontador" "Pref. Giruá (Contador)"
  , Tuple "giruarscontroleinterno" "Pref. Giruá (Agente de Controle Interno)"
  , Tuple "giruarsencanador" "Pref. Giruá (Encanador)"
  , Tuple "giruarsfiscalambiente" "Pref. Giruá (Fiscal do Meio Ambiente)"
  , Tuple "giruarsfiscalposturas" "Pref. Giruá (Fiscal de Posturas)"
  , Tuple "giruarsfiscaltributario" "Pref. Giruá (Fiscal Tributário Municipal)"
  , Tuple "giruarsprocurador" "Pref. Giruá (Procurador Jurídico)"
  , Tuple "giruarsprofartes" "Pref. Giruá (Professor de Artes)"
  , Tuple "giruarsprofespecial" "Pref. Giruá (Professor de Educação Especial)"
  , Tuple "giruarstecnicocontabil" "Pref. Giruá (Técnico em Contabilidade)"
  , Tuple "gmamericanaspencarregadoalmox" "GM Americana (Encarregado de Seção de Almoxarifado)"
  , Tuple "gmamericanaspencarregadopessoal" "GM Americana (Encarregado de Seção de Pessoal)"
  , Tuple "gmamericanaspteccontabilidade" "GM Americana (Técnico de Contabilidade)"
  , Tuple "gmamericanasptecseguranca" "GM Americana (Técnico de Segurança do Trabalho)"
  , Tuple "gramadorsadvogado" "Pref. Gramado (Advogado)"
  , Tuple "gramadorsadvogadoi" "Pref. Gramado (Advogado I)"
  , Tuple "gramadorsauditor" "Pref. Gramado (Auditor Tributário)"
  , Tuple "gramadorsauxiliar" "Pref. Gramado (Auxiliar Administrativo)"
  , Tuple "gramadorsauxiliarturismo" "Pref. Gramado (Auxiliar de Receptivo Turístico)"
  , Tuple "gramadorscontador" "Pref. Gramado (Contador)"
  , Tuple "gramadorscozinheira" "Pref. Gramado (Cozinheira)"
  , Tuple "gramadorstesoureiro" "Pref. Gramado (Tesoureiro)"
  , Tuple "gramadoturassistente" "Gramadotur (Assistente Administrativo)"
  , Tuple "gramadoturtesoureiro" "Gramadotur (Tesoureiro)"
  , Tuple "gravatairsagenteadm" "Pref. Gravataí (Agente Administrativo II)"
  , Tuple "gravatairseconomista" "Pref. Gravataí (Economista)"
  , Tuple "gravatairseletrotecnico" "Pref. Gravataí (Eletrotécnico)"
  , Tuple "gravatairsposturas" "Pref. Gravataí (Fiscal de Posturas)"
  , Tuple "iagromsfiscal" "IAGRO-MS (Fiscal Estadual Agropecuário)"
  , Tuple "ibamaadministrativo" "IBAMA (Analista Administrativo)"
  , Tuple "ibamaambiental" "IBAMA (Analista Ambiental)"
  , Tuple "ibamaanalista" "IBAMA (Analista Administrativo)"
  , Tuple "ibamafiscalizacao" "IBAMA (Analista Ambiental, Fiscalização)"
  , Tuple "ibamatecnico" "IBAMA (Técnico Ambiental)"
  , Tuple "ibamatecnicoambiental" "IBAMA (Técnico Ambiental)"
  , Tuple "ibaramarsalmoxarife" "Pref. Ibarama (Almoxarife)"
  , Tuple "ibaramarsdentista" "Pref. Ibarama (Cirurgião Dentista)"
  , Tuple "ibaramarsfazendario" "Pref. Ibarama (Assistente Fazendário)"
  , Tuple "ibaramarsgari" "Pref. Ibarama (Gari)"
  , Tuple "ibaramarsoficialadm" "Pref. Ibarama (Oficial Administrativo)"
  , Tuple "ibaramarsoperador" "Pref. Ibarama (Operador de Máquinas)"
  , Tuple "ibaramarssecretario" "Pref. Ibarama (Secretário de Escola)"
  , Tuple "ibaramarstesoureiro" "Pref. Ibarama (Tesoureiro)"
  , Tuple "ibgeanalista" "IBGE (Analista, Auditoria)"
  , Tuple "ibgedesenvolvimento" "IBGE (Analista, Desenvolvimento de Pessoas)"
  , Tuple "ibgedisciplinar" "IBGE (Analista, Processos Disciplinares)"
  , Tuple "ibgeeducacao" "IBGE (Analista, Educação Corporativa)"
  , Tuple "ibgeestatistica" "IBGE (Tecnologista, Estatística)"
  , Tuple "ibgegestao" "IBGE (Analista, Planejamento e Gestão)"
  , Tuple "ibgelogistica" "IBGE (Analista, Logística)"
  , Tuple "ibgeorcamento" "IBGE (Analista, Orçamento)"
  , Tuple "ibgepessoal" "IBGE (Analista, Administração de Pessoal)"
  , Tuple "ibgeprojetos" "IBGE (Analista, Projetos)"
  , Tuple "ibgetecnico" "IBGE (Técnico em Informações)"
  , Tuple "ibirajubapeguarda" "Pref. Ibirajuba (Guarda Municipal)"
  , Tuple "icmbioambiental" "ICMBio (Analista Ambiental)"
  , Tuple "icmbioanalista" "ICMBio (Analista)"
  , Tuple "icmbiotecnico" "ICMBio (Técnico Ambiental)"
  , Tuple "idafacagronomo" "IDAF-AC (Engenheiro Agrônomo)"
  , Tuple "idafactecnico" "IDAF-AC (Técnico em Defesa Agropecuária)"
  , Tuple "ifamgestaofinanceira" "IFAM (Tecnólogo em Gestão Financeira)"
  , Tuple "ifamgestaopublica" "IFAM (Tecnólogo em Gestão Pública)"
  , Tuple "ifamtecnicocontabil" "IFAM (Técnico em Contabilidade)"
  , Tuple "ifapadministrador" "IFAP (Administrador)"
  , Tuple "ifapassistenteadm" "IFAP (Assistente em Administração)"
  , Tuple "ifapcontador" "IFAP (Contador)"
  , Tuple "ifaptecnicocontabil" "IFAP (Técnico em Contabilidade)"
  , Tuple "ifcadministrador" "IFC (Administrador)"
  , Tuple "ifcagronomo" "IFC (Engenheiro Agrônomo)"
  , Tuple "ifcassistenteadm" "IFC (Assistente em Administração)"
  , Tuple "ifcassistentealuno" "IFC (Assistente de Aluno)"
  , Tuple "ifcauditor" "IFC (Auditor)"
  , Tuple "ifcprofadministracao" "IFC (Professor de Administração)"
  , Tuple "ifctecnicocontabil" "IFC (Técnico em Contabilidade)"
  , Tuple "iffadministrador" "IFF (Administrador)"
  , Tuple "iffassistente" "IFF (Assistente de Aluno)"
  , Tuple "iffauxiliar" "IFF (Auxiliar em Administração)"
  , Tuple "ifroprofessor" "IFRO (Professor EBTT)"
  , Tuple "ifrotecnicocontabil" "IFRO (Técnico em Contabilidade)"
  , Tuple "ifrotecnologogestao" "IFRO (Tecnólogo em Gestão Pública)"
  , Tuple "ifscassistenteadm" "IFSC (Assistente em Administração)"
  , Tuple "ifscassistentesocial" "IFSC (Assistente Social)"
  , Tuple "ifscprofartes" "IFSC (Professor de Artes Visuais)"
  , Tuple "ifsctecnicocontabil" "IFSC (Técnico em Contabilidade)"
  , Tuple "ifsertaopeadministrador" "IFSertãoPE (Administrador)"
  , Tuple "ifsertaopeassistente" "IFSertãoPE (Assistente em Administração)"
  , Tuple "ifsertaopeprofadm" "IFSertãoPE (Professor EBTT, Administração)"
  , Tuple "ihbdfsuperior" "IHB-DF (Nível Superior)"
  , Tuple "ihbdftecnico" "IHB-DF (Técnico)"
  , Tuple "imbersadvogado" "Pref. Imbé (Advogado)"
  , Tuple "imbersagente" "Pref. Imbé (Agente Administrativo)"
  , Tuple "imbersagenteadm" "Pref. Imbé (Agente Administrativo)"
  , Tuple "imbersassistentefiscal" "Pref. Imbé (Assistente de Fiscalização Ambiental)"
  , Tuple "imbersassistentesocial" "Pref. Imbé (Assistente Social)"
  , Tuple "imbersauditor" "Pref. Imbé (Auditor Fiscal da Receita Municipal)"
  , Tuple "imbersauditorbloco2" "Pref. Imbé (Auditor Fiscal da Receita Municipal, Bloco II)"
  , Tuple "imbersauditorfiscal" "Pref. Imbé (Auditor Fiscal da Receita Municipal)"
  , Tuple "imbersauxcozinheiro" "Pref. Imbé (Auxiliar de Cozinheiro)"
  , Tuple "imbersauxdisciplina" "Pref. Imbé (Auxiliar de Disciplina)"
  , Tuple "imbersauxhigienizacao" "Pref. Imbé (Auxiliar de Higienização)"
  , Tuple "imbersauxinfantil" "Pref. Imbé (Auxiliar de Educação Infantil)"
  , Tuple "imbersbiblioteca" "Pref. Imbé (Atendente de Biblioteca)"
  , Tuple "imberscadastrador" "Pref. Imbé (Cadastrador Imobiliário)"
  , Tuple "imberscontador" "Pref. Imbé (Contador)"
  , Tuple "imberscontinuo" "Pref. Imbé (Contínuo)"
  , Tuple "imberscoveiro" "Pref. Imbé (Coveiro)"
  , Tuple "imberscozinheiro" "Pref. Imbé (Cozinheiro)"
  , Tuple "imberscuidadorsocial" "Pref. Imbé (Cuidador Social)"
  , Tuple "imbersengenheirocivil" "Pref. Imbé (Engenheiro Civil)"
  , Tuple "imbersexecucaofiscal" "Pref. Imbé (Assistente de Execução Fiscal)"
  , Tuple "imbersfiscalambiental" "Pref. Imbé (Fiscal Ambiental)"
  , Tuple "imbersfiscalizacao" "Pref. Imbé (Assistente de Fiscalização Ambiental)"
  , Tuple "imbersfiscalobras" "Pref. Imbé (Fiscal de Obras)"
  , Tuple "imberslicenciamento" "Pref. Imbé (Assistente de Licenciamento Ambiental)"
  , Tuple "imbersmanutencao" "Pref. Imbé (Oficial Geral de Manutenção)"
  , Tuple "imbersmarceneiro" "Pref. Imbé (Marceneiro)"
  , Tuple "imbersmecanico" "Pref. Imbé (Mecânico Máquina Leve)"
  , Tuple "imbersmedico" "Pref. Imbé (Médico Clínico Geral)"
  , Tuple "imbersmotorista" "Pref. Imbé (Motorista)"
  , Tuple "imbersnutricionista" "Pref. Imbé (Nutricionista)"
  , Tuple "imberspedreiro" "Pref. Imbé (Pedreiro)"
  , Tuple "imberspintor" "Pref. Imbé (Pintor)"
  , Tuple "imberspulverizador" "Pref. Imbé (Agente Pulverizador de Zoonoses)"
  , Tuple "imbersrecepcionista" "Pref. Imbé (Recepcionista dos Serviços de Saúde)"
  , Tuple "imberssecretario" "Pref. Imbé (Secretário de Escola)"
  , Tuple "imbersservente" "Pref. Imbé (Servente)"
  , Tuple "imberssupervisor" "Pref. Imbé (Supervisor Escolar)"
  , Tuple "imberssupervisorescolar" "Pref. Imbé (Supervisor Escolar)"
  , Tuple "imberstecnicocontabil" "Pref. Imbé (Técnico em Contabilidade)"
  , Tuple "imberstelefonista" "Pref. Imbé (Telefonista)"
  , Tuple "imberstesoureiro" "Pref. Imbé (Tesoureiro)"
  , Tuple "imesfadministrador" "IMESF (Administrador)"
  , Tuple "imesfassessorjuridico" "IMESF (Assessor Jurídico)"
  , Tuple "imesfassistente" "IMESF (Assistente Administrativo)"
  , Tuple "imesfcontador" "IMESF (Contador)"
  , Tuple "imesfendemias" "IMESF (Agente de Combate às Endemias)"
  , Tuple "imesftecnicocontabil" "IMESF (Técnico em Contabilidade)"
  , Tuple "ineaadvogado" "INEA-RJ (Advogado)"
  , Tuple "ineacontador" "INEA-RJ (Contador)"
  , Tuple "ineaestatistico" "INEA-RJ (Estatístico)"
  , Tuple "ineatecnico" "INEA-RJ (Técnico Administrativo)"
  , Tuple "infrasaadministrador" "Infra S.A. (Administrador)"
  , Tuple "infrasaanalista" "Infra S.A. (Analista)"
  , Tuple "infrasacontador" "Infra S.A. (Contador)"
  , Tuple "infrasaeconomista" "Infra S.A. (Economista)"
  , Tuple "ingapbagenteadministrativo" "Pref. Ingá (Agente Administrativo)"
  , Tuple "ingapbfiscalarrecadacao" "Pref. Ingá (Fiscal de Arrecadação)"
  , Tuple "ingapbfiscalobras" "Pref. Ingá (Fiscal de Obras)"
  , Tuple "ingapbguardamunicipal" "Pref. Ingá (Guarda Municipal)"
  , Tuple "ingapbprocurador" "Pref. Ingá (Procurador)"
  , Tuple "ingapbrecepcionista" "Pref. Ingá (Recepcionista)"
  , Tuple "ingapbvigilante" "Pref. Ingá (Vigilante)"
  , Tuple "inovacapixabaadministracao" "iNOVA Capixaba (Analista Administrativo, Administração)"
  , Tuple "inovacapixabaalmoxarifado" "iNOVA Capixaba (Auxiliar de Almoxarifado)"
  , Tuple "inovacapixabaassistente" "iNOVA Capixaba (Assistente Administrativo)"
  , Tuple "inovacapixabaassistentesocial" "iNOVA Capixaba (Assistente Social)"
  , Tuple "inovacapixabacentrocirurgico" "iNOVA Capixaba (Técnico de Enfermagem, Centro Cirúrgico e Hemodinâmica)"
  , Tuple "inovacapixabacontabil" "iNOVA Capixaba (Analista Contábil Financeiro)"
  , Tuple "inovacapixabafolhapagamento" "iNOVA Capixaba (Analista de Folha de Pagamento)"
  , Tuple "inovacapixabainternacao" "iNOVA Capixaba (Técnico de Enfermagem, Unidade de Internação)"
  , Tuple "inovacapixabanutricionista" "iNOVA Capixaba (Nutricionista Clínico, 44 Horas)"
  , Tuple "inovacapixabapessoal" "iNOVA Capixaba (Analista de Desenvolvimento de Pessoal)"
  , Tuple "inovacapixabaqualidade" "iNOVA Capixaba (Analista de Gestão de Qualidade)"
  , Tuple "inovacapixabasegurancatrabalho" "iNOVA Capixaba (Técnico de Segurança do Trabalho)"
  , Tuple "inovacapixabasuprimentos" "iNOVA Capixaba (Analista Administrativo de Suprimentos)"
  , Tuple "inoversasuladmprojetos" "InoversaSul (Analista de Projetos Administrativos)"
  , Tuple "inoversasulanalista" "InoversaSul (Analista, Comunicação)"
  , Tuple "inoversasulapoio" "InoversaSul (Auxiliar de Apoio)"
  , Tuple "inoversasulcomprador" "InoversaSul (Comprador)"
  , Tuple "inoversasulpatrimonio" "InoversaSul (Analista de Patrimônio)"
  , Tuple "inoversasulplanejamento" "InoversaSul (Analista de Planejamento)"
  , Tuple "inoversasulprofessor" "InoversaSul (Professor)"
  , Tuple "inoversasulprojetos" "InoversaSul (Analista de Projetos)"
  , Tuple "inoversasulsecretaria" "InoversaSul (Secretária Administrativa)"
  , Tuple "inpianalista" "INPI (Analista)"
  , Tuple "inpianalistaadm" "INPI (Analista Administrativo)"
  , Tuple "inpianalistaarquitetura" "INPI (Analista, Arquitetura)"
  , Tuple "inpianalistacontabil" "INPI (Analista Contábil)"
  , Tuple "inpianalistaeconomia" "INPI (Analista de Economia)"
  , Tuple "inpianalistaengcivil" "INPI (Analista, Engenharia Civil)"
  , Tuple "inpianalistaengeletrica" "INPI (Analista, Engenharia Elétrica)"
  , Tuple "inpianalistapsicologia" "INPI (Analista, Psicologia)"
  , Tuple "inpianalistati" "INPI (Analista, Tecnologia da Informação)"
  , Tuple "inpitecnologista" "INPI (Tecnologista)"
  , Tuple "insapesquisador" "INSA (Pesquisador)"
  , Tuple "insstecnicocf" "INSS (Técnico, Curso de Formação)"
  , Tuple "insstecnicoguarulhos" "INSS (Técnico, GEX Guarulhos)"
  , Tuple "iomerescagente" "Pref. Iomerê (Agente Administrativo)"
  , Tuple "iomeresccontador" "Pref. Iomerê (Contador)"
  , Tuple "iomeresccontrolador" "Pref. Iomerê (Controlador Interno)"
  , Tuple "iomeresccoordenador" "Pref. Iomerê (Coordenador Pedagógico)"
  , Tuple "iomerescfiscaltributos" "Pref. Iomerê (Fiscal de Tributos)"
  , Tuple "iomeresclicitacoes" "Pref. Iomerê (Analista de Licitações e Contratos)"
  , Tuple "iomerescpsicopedagogo" "Pref. Iomerê (Psicopedagogo)"
  , Tuple "iomerescrh" "Pref. Iomerê (Analista em Recursos Humanos)"
  , Tuple "iomerescservicosgerais" "Pref. Iomerê (Agente de Serviços Gerais)"
  , Tuple "iomeresctesouraria" "Pref. Iomerê (Analista em Tesouraria)"
  , Tuple "ipaamadministracao" "IPAAM (Administração)"
  , Tuple "ipaamassistente" "IPAAM (Assistente)"
  , Tuple "ipaamdireito" "IPAAM (Direito)"
  , Tuple "ipaamsociologo" "IPAAM (Analista Ambiental, Sociologia)"
  , Tuple "ipamcaxiasagente" "IPAM Caxias do Sul (Agente Administrativo)"
  , Tuple "ipamcaxiascontador" "IPAM Caxias do Sul (Contador)"
  , Tuple "ipamcaxiastecnicocontab" "IPAM Caxias do Sul (Técnico em Contabilidade)"
  , Tuple "ipbsadministrador" "IPBS (Administrador)"
  , Tuple "ipeaavaliacao" "Ipea (Políticas Públicas e Avaliação)"
  , Tuple "ipeacienciadados" "Ipea (Ciência de Dados)"
  , Tuple "ipeadesenvolvimento" "Ipea (Políticas Públicas e Desenvolvimento)"
  , Tuple "ipeaeditorial" "Ipea (Processo Editorial)"
  , Tuple "ipeageral" "Ipea (Conhecimentos Gerais)"
  , Tuple "ipeagestao" "Ipea (Gestão e Logística)"
  , Tuple "ipeasociedade" "Ipea (Políticas Públicas e Sociedade)"
  , Tuple "ipeprevadministracao" "IPE Prev (Analista, Administração)"
  , Tuple "ipeprevassistente" "IPE Prev (Assistente em Previdência)"
  , Tuple "ipeprevatuario" "IPE Prev (Especialista, Ciências Atuariais)"
  , Tuple "ipeprevcontabeis" "IPE Prev (Analista, Ciências Contábeis)"
  , Tuple "ipeprevdireito" "IPE Prev (Analista, Direito)"
  , Tuple "ipepreveconomia" "IPE Prev (Analista, Economia)"
  , Tuple "ipeprevsecretariado" "IPE Prev (Analista, Secretariado Executivo)"
  , Tuple "iperonatuario" "IPERON (Atuário)"
  , Tuple "iperonestatistico" "IPERON (Estatístico)"
  , Tuple "iperonmatematico" "IPERON (Matemático)"
  , Tuple "iperonpsicologo" "IPERON (Psicólogo)"
  , Tuple "iphananalista" "IPHAN (Analista)"
  , Tuple "iphantecnico" "IPHAN (Técnico)"
  , Tuple "ipmjpassistenteti" "IPM-JP (Assistente de Suporte de TI)"
  , Tuple "ipmjpatuario" "IPM-JP (Atuário)"
  , Tuple "ipmjpcontador" "IPM-JP (Contador)"
  , Tuple "ipmjpeconomista" "IPM-JP (Economista)"
  , Tuple "ipmjpredes" "IPM-JP (Analista de Redes)"
  , Tuple "ipmjpsistemas" "IPM-JP (Analista de Sistemas)"
  , Tuple "ipmjptecnicoinformatica" "IPM-JP (Técnico em Informática)"
  , Tuple "iprevscadministrador" "IPREV-SC (Administrador)"
  , Tuple "iprevscanalista" "IPREV-SC (Analista Técnico Administrativo II)"
  , Tuple "iprevscassistentesocial" "IPREV-SC (Assistente Social)"
  , Tuple "ipsmouropretoagenteadm" "IPSM Ouro Preto do Oeste (Agente Administrativo)"
  , Tuple "ipsmouropretoassistente" "IPSM Ouro Preto do Oeste (Assistente Jurídico)"
  , Tuple "ipsmouropretolimpeza" "IPSM Ouro Preto do Oeste (Agente de Limpeza e Conservação)"
  , Tuple "ipvvanalistagestao" "IPVV (Analista de Gestão)"
  , Tuple "ipvvassistente" "IPVV (Assistente Administrativo)"
  , Tuple "ipvvatuarial" "IPVV (Analista Previdenciário, Atuarial)"
  , Tuple "ipvvcontador" "IPVV (Contador)"
  , Tuple "ipvvprocurador" "IPVV (Procurador)"
  , Tuple "irbrdiplomata" "IRBr (Diplomata)"
  , Tuple "iseacagente" "ISE-AC (Agente Socioeducativo)"
  , Tuple "iseacassistentesocial" "ISE-AC (Assistente Social)"
  , Tuple "iseacauxiliar" "ISE-AC (Auxiliar Administrativo)"
  , Tuple "itaararsagente" "Pref. Itaara (Agente Administrativo)"
  , Tuple "itaararsagenteauxiliar" "Pref. Itaara (Agente Administrativo Auxiliar)"
  , Tuple "itaararsassessor" "Pref. Itaara (Assessor Jurídico)"
  , Tuple "itaararscontador" "Pref. Itaara (Contador)"
  , Tuple "itaararsoperador" "Pref. Itaara (Operador de Máquinas)"
  , Tuple "itaararstecnicocontab" "Pref. Itaara (Técnico em Contabilidade)"
  , Tuple "itaipuadministrador" "Itaipu (Administrador)"
  , Tuple "itaipuadministrativo" "Itaipu (Técnico Administrativo)"
  , Tuple "itaipuadvogado" "Itaipu (Advogado)"
  , Tuple "itaipucontador" "Itaipu (Contador)"
  , Tuple "itaipuseguranca" "Itaipu (Agente de Segurança)"
  , Tuple "itapemirimesanalistati" "Pref. Itapemirim (Analista de Tecnologia da Informação)"
  , Tuple "itapemirimesauditoradm" "Pref. Itapemirim (Auditor Público Interno, Área Administrativa)"
  , Tuple "itapemirimesauditorjur" "Pref. Itapemirim (Auditor Público Interno, Área Jurídica)"
  , Tuple "itapemirimescontador" "Pref. Itapemirim (Contador)"
  , Tuple "itapemirimesteccontab" "Pref. Itapemirim (Técnico em Contabilidade)"
  , Tuple "itaranaesadministrador" "Pref. Itarana (Administrador)"
  , Tuple "itaranaesauditor" "Pref. Itarana (Auditor Público Interno)"
  , Tuple "itaranaescontador" "Pref. Itarana (Contador)"
  , Tuple "itaranaesfiscaltributos" "Pref. Itarana (Fiscal de Tributos)"
  , Tuple "itaranaesprofessorinfantil" "Pref. Itarana (Professor de Educação Infantil)"
  , Tuple "ivorarsauxiliar" "Pref. Ivorá (Auxiliar Administrativo)"
  , Tuple "ivorarscontroleinterno" "Pref. Ivorá (Agente de Controle Interno)"
  , Tuple "ivorarseletricista" "Pref. Ivorá (Eletricista)"
  , Tuple "ivotirsadvogado" "Pref. Ivoti (Advogado)"
  , Tuple "ivotirsagente" "Pref. Ivoti (Agente Administrativo)"
  , Tuple "ivotirsagentefazendario" "Pref. Ivoti (Agente Técnico Fazendário)"
  , Tuple "ivotirsalmoxarife" "Pref. Ivoti (Almoxarife)"
  , Tuple "ivotirscontador" "Pref. Ivoti (Contador)"
  , Tuple "ivotirsgestorrh" "Pref. Ivoti (Gestor de Recursos Humanos)"
  , Tuple "ivotirsmotorista" "Pref. Ivoti (Motorista)"
  , Tuple "ivotirsprofessor" "Pref. Ivoti (Professor, Anos Iniciais)"
  , Tuple "ivotirsprofessorcie" "Pref. Ivoti (Professor, Ciências)"
  , Tuple "ivotirssecretario" "Pref. Ivoti (Secretário de Escola)"
  , Tuple "ivotirstecnicocontabil" "Pref. Ivoti (Técnico em Contabilidade)"
  , Tuple "jaboataoprofessori" "Pref. Jaboatão (Professor I, Conhecimentos Gerais)"
  , Tuple "jaboataoprofessorii" "Pref. Jaboatão (Professor II, Português)"
  , Tuple "jarirsagente" "Pref. Jari (Agente Administrativo de Escola)"
  , Tuple "jarirsauxiliar" "Pref. Jari (Auxiliar Administrativo)"
  , Tuple "jarirscontador" "Pref. Jari (Contador)"
  , Tuple "jarirsfiscaltributario" "Pref. Jari (Fiscal Tributário)"
  , Tuple "jarirsmotorista" "Pref. Jari (Motorista)"
  , Tuple "jarirsoperario" "Pref. Jari (Operário)"
  , Tuple "jarupreviadvogado" "JARU-PREVI (Advogado)"
  , Tuple "jarupreviassistente" "JARU-PREVI (Assistente Administrativo)"
  , Tuple "jaruprevicontador" "JARU-PREVI (Contador)"
  , Tuple "jaruroadvogado" "Pref. Jaru (Advogado)"
  , Tuple "jaruroadvogado2" "Pref. Jaru (Advogado)"
  , Tuple "jaruroanalistaadm" "Pref. Jaru (Analista Administrativo)"
  , Tuple "jaruroanalistaadm2" "Pref. Jaru (Analista Administrativo)"
  , Tuple "jaruroassistente" "Pref. Jaru (Assistente Administrativo)"
  , Tuple "jaruroassistenteadm" "Pref. Jaru (Assistente Administrativo)"
  , Tuple "jaruroauditorfiscal" "Pref. Jaru (Auditor Fiscal)"
  , Tuple "jaruroauditorfiscal2" "Pref. Jaru (Auditor Fiscal)"
  , Tuple "jaruroauditorinterno" "Pref. Jaru (Auditor de Controle Interno)"
  , Tuple "jaruroborracheiro" "Pref. Jaru (Borracheiro)"
  , Tuple "jaruroborracheiro2" "Pref. Jaru (Borracheiro)"
  , Tuple "jarurocontador" "Pref. Jaru (Contador)"
  , Tuple "jarurocontador2" "Pref. Jaru (Contador)"
  , Tuple "jarurocontroleinterno" "Pref. Jaru (Auditor de Controle Interno)"
  , Tuple "jaruroeletricista" "Pref. Jaru (Eletricista de Veículo Leve/Pesado/Máquina)"
  , Tuple "jaruroeletricistaveiculo" "Pref. Jaru (Eletricista de Veículo Leve/Pesado/Máquina)"
  , Tuple "jarurofiscaltributario" "Pref. Jaru (Fiscal Tributário)"
  , Tuple "jarurofiscaltributario2" "Pref. Jaru (Fiscal Tributário)"
  , Tuple "jarurotecinformatica" "Pref. Jaru (Técnico em Informática)"
  , Tuple "jiparanaroauxpessoal" "Pref. Ji-Paraná (Auxiliar de Departamento de Pessoal)"
  , Tuple "jiparanarocontador" "Pref. Ji-Paraná (Contador)"
  , Tuple "joinvillescagenteadm" "Pref. Joinville (Agente Administrativo)"
  , Tuple "joinvillescagenteendemias" "Pref. Joinville (Agente de Combate às Endemias)"
  , Tuple "joinvillescauditorfiscal" "Pref. Joinville (Auditor Fiscal)"
  , Tuple "joinvillesccontador" "Pref. Joinville (Contador)"
  , Tuple "joinvillescmedicoplantonista" "Pref. Joinville (Médico Plantonista Clínica Médica)"
  , Tuple "limeiraspanalista" "Pref. Limeira (Analista Jurídico)"
  , Tuple "limeiraspassistente" "Pref. Limeira (Assistente de Necropsia)"
  , Tuple "limeiraspcoveiro" "Pref. Limeira (Coveiro)"
  , Tuple "limeiraspguardavidas" "Pref. Limeira (Guarda-Vidas)"
  , Tuple "limeiraspprocurador" "Pref. Limeira (Procurador Jurídico)"
  , Tuple "limeiraspzoonoses" "Pref. Limeira (Agente de Controle de Zoonoses)"
  , Tuple "linharesesagenteadm" "Pref. Linhares (Agente Administrativo)"
  , Tuple "linharesescondutor" "Pref. Linhares (Condutor de Veículos)"
  , Tuple "linharesescontador" "Pref. Linhares (Contador)"
  , Tuple "linharesescontroledireito" "Pref. Linhares (Analista de Controle Interno, Direito)"
  , Tuple "linharesescontroleeconomia" "Pref. Linhares (Analista de Controle Interno, Economia)"
  , Tuple "linharesesgestaoadm" "Pref. Linhares (Analista de Gestão Pública, Administração)"
  , Tuple "linharesesgestaodireito" "Pref. Linhares (Analista de Gestão Pública, Direito)"
  , Tuple "linharesesprofartes" "Pref. Linhares (Professor de Educação Básica II, Artes)"
  , Tuple "linharesessecescolar" "Pref. Linhares (Secretário Escolar)"
  , Tuple "linharesestecagricola" "Pref. Linhares (Técnico Agrícola)"
  , Tuple "londrinapradministrador" "Pref. Londrina (Administrador)"
  , Tuple "londrinapragente" "Pref. Londrina (Agente de Manutenção Patrimonial)"
  , Tuple "londrinaprauditor" "Pref. Londrina (Auditor Fiscal de Tributos)"
  , Tuple "londrinaprcontador" "Pref. Londrina (Contador)"
  , Tuple "londrinaprfiscal" "Pref. Londrina (Fiscal do Município)"
  , Tuple "londrinaprtecnico" "Pref. Londrina (Técnico de Gestão Pública)"
  , Tuple "lucasrvmtagentesaude" "Pref. Lucas do Rio Verde (Agente Comunitário de Saúde)"
  , Tuple "lucasrvmtauditorfiscal" "Pref. Lucas do Rio Verde (Auditor Fiscal do Município)"
  , Tuple "lucasrvmtcontroladorinterno" "Pref. Lucas do Rio Verde (Controlador Interno)"
  , Tuple "lucasrvmtfisioterapeuta" "Pref. Lucas do Rio Verde (Fisioterapeuta)"
  , Tuple "lucasrvmtmedicofamilia" "Pref. Lucas do Rio Verde (Médico Especialista em Medicina de Família e Comunidade)"
  , Tuple "lucasrvmtpadeiro" "Pref. Lucas do Rio Verde (Padeiro)"
  , Tuple "lucasrvmttecadmeducacional" "Pref. Lucas do Rio Verde (Técnico Administrativo Educacional)"
  , Tuple "macaeanalista" "Pref. Macaé (Analista de Gestão Governamental)"
  , Tuple "macaeassistentesocial" "Pref. Macaé (Assistente Social, Conhecimentos Gerais)"
  , Tuple "macaeauditorfiscal" "Pref. Macaé (Auditor Fiscal)"
  , Tuple "macaeauxiliar" "Pref. Macaé (Auxiliar Escolar)"
  , Tuple "macaecontador" "Pref. Macaé (Contador)"
  , Tuple "macaecontrole" "Pref. Macaé (Auditor de Controle Interno)"
  , Tuple "macaedentista" "Pref. Macaé (Nível Superior)"
  , Tuple "macaemedico" "Pref. Macaé (Médico, Conhecimentos Gerais)"
  , Tuple "macaeprev" "MacaéPrev (Analista Previdenciário)"
  , Tuple "macaeprevadm" "MacaéPrev (Analista, Administração)"
  , Tuple "macaeprevarquivo" "MacaéPrev (Assistente, Arquivo)"
  , Tuple "macaeprevassistente" "MacaéPrev (Assistente Previdenciário)"
  , Tuple "macaeprevatuaria" "MacaéPrev (Analista, Atuária)"
  , Tuple "macaeprevauditoria" "MacaéPrev (Analista, Auditoria)"
  , Tuple "macaeprevcontabil" "MacaéPrev (Analista, Contabilidade)"
  , Tuple "macaeprevdireito" "MacaéPrev (Analista, Direito)"
  , Tuple "macaepreveconomia" "MacaéPrev (Analista, Economia)"
  , Tuple "macaeprevinformatica" "MacaéPrev (Assistente, Informática)"
  , Tuple "macaeprevouvidoria" "MacaéPrev (Analista, Ouvidoria)"
  , Tuple "macaeprocurador" "Pref. Macaé (Procurador)"
  , Tuple "macaeprofessor" "Pref. Macaé (Professor A, Conhecimentos Gerais)"
  , Tuple "macaeprofessorc" "Pref. Macaé (Professor C, Conhecimentos Gerais)"
  , Tuple "macaetecnico" "Pref. Macaé (Nível Médio)"
  , Tuple "macambararsagente" "Pref. Maçambará (Agente Administrativo)"
  , Tuple "macambararsauditinterno" "Pref. Maçambará (Auditor Interno)"
  , Tuple "macambararsauditorfiscal" "Pref. Maçambará (Auditor Fiscal de Tributos)"
  , Tuple "macambararscontabilista" "Pref. Maçambará (Contabilista)"
  , Tuple "macambararseletricista" "Pref. Maçambará (Eletricista)"
  , Tuple "macambararsmecanico" "Pref. Maçambará (Mecânico Geral)"
  , Tuple "macambararsoperario" "Pref. Maçambará (Operário)"
  , Tuple "macambararsprocurador" "Pref. Maçambará (Procurador)"
  , Tuple "maraursagente" "Pref. Marau (Agente Administrativo)"
  , Tuple "maraursauditor" "Pref. Marau (Auditor Fiscal)"
  , Tuple "maraurscontador" "Pref. Marau (Contador)"
  , Tuple "maraursmotorista" "Pref. Marau (Motorista)"
  , Tuple "marcelandiamtagentefiscal" "Pref. Marcelândia (Agente de Fiscalização)"
  , Tuple "marcelandiamtassessorjuridico" "Pref. Marcelândia (Assessor Jurídico)"
  , Tuple "marcelandiamtassistadm" "Pref. Marcelândia (Assistente Administrativo)"
  , Tuple "marcelandiamtauxservgerais" "Pref. Marcelândia (Auxiliar de Serviços Gerais)"
  , Tuple "marcelandiamtcontador" "Pref. Marcelândia (Contador)"
  , Tuple "marcelandiamtcontrolador" "Pref. Marcelândia (Controlador Interno)"
  , Tuple "marcelandiamttecadm" "Pref. Marcelândia (Técnico Administrativo)"
  , Tuple "marcelandiamtvigia" "Pref. Marcelândia (Vigia)"
  , Tuple "maringaanalista" "Pref. Maringá (Analista Municipal)"
  , Tuple "maringaauditor" "Pref. Maringá (Auditor Tributário)"
  , Tuple "maringacontador" "Pref. Maringá (Contador)"
  , Tuple "maringaprocurador" "Pref. Maringá (Procurador)"
  , Tuple "maringapsf" "Pref. Maringá (Médico PSF)"
  , Tuple "maringasuperior" "Pref. Maringá (Nível Superior)"
  , Tuple "mectecnico" "MEC (Técnico)"
  , Tuple "mmaanalista" "MMA (Analista Ambiental)"
  , Tuple "mmeadministrador" "MME (Administrador)"
  , Tuple "montebelorsauxiliar" "Pref. Monte Belo do Sul (Auxiliar de Serviços de Obras)"
  , Tuple "montebelorscontabil" "Pref. Monte Belo do Sul (Técnico em Contabilidade)"
  , Tuple "montebelorsfiscal" "Pref. Monte Belo do Sul (Fiscal Tributário)"
  , Tuple "montebelorsmotorista" "Pref. Monte Belo do Sul (Motorista)"
  , Tuple "montebelorssaude" "Pref. Monte Belo do Sul (Agente Comunitário de Saúde)"
  , Tuple "morenopeguarda" "Pref. Moreno (Guarda Civil Municipal)"
  , Tuple "mpacpromotor" "MPE-AC (Promotor)"
  , Tuple "mpalanalista" "MP-AL (Analista, Gestão Pública)"
  , Tuple "mpalanalistajuridico" "MP-AL (Analista, Jurídica)"
  , Tuple "mpalauditor" "MP-AL (Auditor)"
  , Tuple "mpalcontador" "MP-AL (Contador)"
  , Tuple "mpaltecnico" "MP-AL (Técnico)"
  , Tuple "mpaltecnicoti" "MP-AL (Técnico, TI)"
  , Tuple "mpampromotor" "MPE-AM (Promotor)"
  , Tuple "mpapanalista" "MP-AP (Analista)"
  , Tuple "mpappromotor" "MP-AP (Promotor)"
  , Tuple "mpaptecnico" "MP-AP (Técnico)"
  , Tuple "mpbaanalista" "MP-BA (Analista Técnico)"
  , Tuple "mpbaassistente" "MP-BA (Assistente Técnico-Administrativo)"
  , Tuple "mpbaestatistico" "MP-BA (Analista, Estatística)"
  , Tuple "mpbaletras" "MP-BA (Analista, Letras)"
  , Tuple "mpbapromotor" "MP-BA (Promotor)"
  , Tuple "mpceanalista" "MP-CE (Analista)"
  , Tuple "mpceanalistaadm" "MP-CE (Analista, Administração)"
  , Tuple "mpceanalistacontabil" "MP-CE (Analista, Contabilidade)"
  , Tuple "mpcecontabil" "MP-CE (Analista, Contábeis)"
  , Tuple "mpceengenharia" "MP-CE (Analista, Engenharia Civil)"
  , Tuple "mpcepromotor" "MP-CE (Promotor)"
  , Tuple "mpcetecnico2" "MP-CE (Técnico)"
  , Tuple "mpcmpasubprocurador" "MPCM-PA (Subprocurador)"
  , Tuple "mpcpaadministrador" "MPC-PA (Analista, Administração)"
  , Tuple "mpcpaassistente" "MPC-PA (Assistente de Controle Externo)"
  , Tuple "mpcpacontrole" "MPC-PA (Analista, Controle Externo)"
  , Tuple "mpcpaprocurador" "MPC-PA (Procurador)"
  , Tuple "mpcscanalista" "MPC-SC (Analista de Contas Públicas)"
  , Tuple "mpcscprocurador" "MPC-SC (Procurador)"
  , Tuple "mpcsctecnico" "MPC-SC (Técnico Administrativo)"
  , Tuple "mpcsctecnicocontas" "MPC-SC (Técnico em Contas Públicas)"
  , Tuple "mpesadministrador" "MP-ES (Administrador)"
  , Tuple "mpesagente" "MP-ES (Agente de Apoio)"
  , Tuple "mpesatuarial" "MP-ES (Atuarial)"
  , Tuple "mpescontador" "MP-ES (Contador)"
  , Tuple "mpeseconomista" "MP-ES (Economista)"
  , Tuple "mpesestatistico" "MP-ES (Estatístico)"
  , Tuple "mpesinovacao" "MP-ES (Inovação)"
  , Tuple "mpespromotor" "MP-ES (Promotor)"
  , Tuple "mpgoanalistacontabil" "MP-GO (Analista Contábil)"
  , Tuple "mpgoanalistajuridico" "MP-GO (Analista Jurídico)"
  , Tuple "mpgoassistente" "MP-GO (Assistente Administrativo)"
  , Tuple "mpgoinformatica" "MP-GO (Analista, Informática)"
  , Tuple "mpgopromotor" "MP-GO (Promotor)"
  , Tuple "mpgosecretario" "MP-GO (Secretário Assistente)"
  , Tuple "mpmsanalista" "MP-MS (Analista, Administração)"
  , Tuple "mpmscontador" "MP-MS (Analista, Contabilidade)"
  , Tuple "mpmsdireito" "MP-MS (Analista, Direito)"
  , Tuple "mpmsmotorista" "MP-MS (Motorista)"
  , Tuple "mpmstecnico" "MP-MS (Técnico, Contabilidade)"
  , Tuple "mpmstecnicoadm" "MP-MS (Técnico Administrativo)"
  , Tuple "mpmstecnicoii" "MP-MS (Técnico II Administrativo)"
  , Tuple "mpmtpromotor" "MP-MT (Promotor)"
  , Tuple "mpodesenvolvimento" "MPO (Analista, Desenvolvimento Institucional)"
  , Tuple "mpogeral" "MPO (Analista de Planejamento)"
  , Tuple "mppapromotor" "MP-PA (Promotor)"
  , Tuple "mppianalista" "MP-PI (Analista)"
  , Tuple "mppiprocessual" "MP-PI (Analista Processual)"
  , Tuple "mppipromotor" "MP-PI (Promotor)"
  , Tuple "mppitecnico" "MP-PI (Técnico)"
  , Tuple "mprjanalista" "MP-RJ (Analista Administrativo)"
  , Tuple "mprjnotificacao" "MP-RJ (Técnico de Notificação)"
  , Tuple "mprjoficial" "MP-RJ (Oficial do Ministério Público)"
  , Tuple "mprjprocessual" "MP-RJ (Analista Processual)"
  , Tuple "mprjpromotor" "MP-RJ (Promotor)"
  , Tuple "mprjtecnico" "MP-RJ (Técnico Administrativo)"
  , Tuple "mproauditoria" "MPE-RO (Analista, Auditoria)"
  , Tuple "mprojornalismo" "MPE-RO (Analista, Jornalismo)"
  , Tuple "mprrpromotor" "MP-RR (Promotor)"
  , Tuple "mpscadministracao" "MP-SC (Analista, Administração)"
  , Tuple "mpscanalista" "MP-SC (Analista)"
  , Tuple "mpscauxiliar" "MP-SC (Auxiliar)"
  , Tuple "mpsccontabilidade" "MP-SC (Analista, Contabilidade)"
  , Tuple "mpscpromotor" "MP-SC (Promotor)"
  , Tuple "mpscpromotorp2" "MP-SC (Promotor, P2)"
  , Tuple "mpscpromotortarde" "MP-SC (Promotor, P2)"
  , Tuple "mpsepromotor" "MP-SE (Promotor)"
  , Tuple "mpspanalista" "MP-SP (Analista de Promotoria)"
  , Tuple "mpspoficial" "MP-SP (Oficial de Promotoria)"
  , Tuple "mptocontabeis" "MP-TO (Analista, Contábeis)"
  , Tuple "mptoletras" "MP-TO (Analista, Letras)"
  , Tuple "mptopromotor" "MPE-TO (Promotor)"
  , Tuple "mptotecnicocontabil" "MP-TO (Técnico, Contabilidade)"
  , Tuple "mpu" "MPU"
  , Tuple "mpuanalista" "MPU (Analista)"
  , Tuple "mpuanalistafinancas" "MPU (Analista, Finanças)"
  , Tuple "mpuanalistageral" "MPU (Analista)"
  , Tuple "mpuatuarial" "MPU (Analista, Atuarial)"
  , Tuple "mpudireito" "MPU (Analista, Direito)"
  , Tuple "mpueconomia" "MPU (Perito em Economia)"
  , Tuple "mpuperito" "MPU (Perito em Contabilidade)"
  , Tuple "mpupolicia" "MPU (Polícia Institucional)"
  , Tuple "mputecnico" "MPU (Técnico)"
  , Tuple "mputecnicoadm" "MPU (Técnico Administrativo)"
  , Tuple "mreoficial" "MRE (Oficial de Chancelaria)"
  , Tuple "mreoficialformacao" "MRE (Oficial de Chancelaria, Curso de Formação)"
  , Tuple "mteauditor" "MTE (Auditor-Fiscal do Trabalho)"
  , Tuple "navbrasilpedagogo" "NAV Brasil (Nível Superior)"
  , Tuple "niteroiagente" "SMF Niterói (Agente Fazendário)"
  , Tuple "niteroiarquiteto" "Pref. Niterói (Nível Superior, Conhecimentos Gerais)"
  , Tuple "niteroicontador" "SMF Niterói (Contador)"
  , Tuple "niteroicontrole" "CGM Niterói (Auditor de Controle Interno)"
  , Tuple "niteroidireito" "CGM Niterói (Auditor, Direito)"
  , Tuple "niteroifiscal" "SMF Niterói (Fiscal de Tributos)"
  , Tuple "niteroigestao" "Pref. Niterói (Gestor Governamental)"
  , Tuple "niteroiposturas" "SMF Niterói (Fiscal de Posturas)"
  , Tuple "nittransadministrador" "NITTRANS (Administrador)"
  , Tuple "nittransadvogado" "NITTRANS (Advogado)"
  , Tuple "nittransagente" "NITTRANS (Agente de Trânsito)"
  , Tuple "nittransassistente" "NITTRANS (Assistente Administrativo)"
  , Tuple "nittranscontador" "NITTRANS (Contador)"
  , Tuple "novacandelariarsagente" "Pref. Nova Candelária (Agente Administrativo)"
  , Tuple "novacandelariarsauditor" "Pref. Nova Candelária (Auditor Tributário)"
  , Tuple "novacandelariarsmotor" "Pref. Nova Candelária (Motorista)"
  , Tuple "novacandelariarsoperador" "Pref. Nova Candelária (Operador de Máquinas)"
  , Tuple "novacandelariarsoperario" "Pref. Nova Candelária (Operário)"
  , Tuple "novacandelariarssecret" "Pref. Nova Candelária (Secretário de Escola)"
  , Tuple "novaiguacuanalista" "Pref. Nova Iguaçu (Analista Tributário)"
  , Tuple "novaiguacuauditor" "Pref. Nova Iguaçu (Auditor Fiscal)"
  , Tuple "novaiguacucontador" "Pref. Nova Iguaçu (Contador)"
  , Tuple "novapalmarsagente" "Pref. Nova Palma (Agente Administrativo)"
  , Tuple "novapalmarscarpinteiro" "Pref. Nova Palma (Carpinteiro)"
  , Tuple "novapalmarscontabil" "Pref. Nova Palma (Técnico em Contabilidade)"
  , Tuple "novapalmarscontador" "Pref. Nova Palma (Contador)"
  , Tuple "novasantaritarsadvogado" "Pref. Nova Santa Rita (Advogado)"
  , Tuple "novasantaritarsalmox" "Pref. Nova Santa Rita (Almoxarife)"
  , Tuple "novasantaritarsauxiliar" "Pref. Nova Santa Rita (Auxiliar de Serviços Gerais)"
  , Tuple "novasantaritarscontabil" "Pref. Nova Santa Rita (Técnico Contábil)"
  , Tuple "novasantaritarscontador" "Pref. Nova Santa Rita (Contador)"
  , Tuple "novasantaritarsmotor" "Pref. Nova Santa Rita (Motorista)"
  , Tuple "novocabraisrsagente" "Pref. Novo Cabrais (Agente Administrativo)"
  , Tuple "novocabraisrscontador" "Pref. Novo Cabrais (Contador)"
  , Tuple "novocabraisrscontrole" "Pref. Novo Cabrais (Controlador Interno)"
  , Tuple "novocabraisrseletricista" "Pref. Novo Cabrais (Eletricista)"
  , Tuple "novocabraisrsmonitor" "Pref. Novo Cabrais (Monitor de Escola)"
  , Tuple "novocabraisrstecnico" "Pref. Novo Cabrais (Técnico em Contabilidade)"
  , Tuple "novohamburgorsadvogado" "Pref. Novo Hamburgo (Advogado do CREAS e SUAS)"
  , Tuple "novohamburgorsassistente" "Pref. Novo Hamburgo (Assistente Administrativo)"
  , Tuple "novohamburgorsauditor" "Pref. Novo Hamburgo (Auditor Fiscal de Tributos Municipais)"
  , Tuple "novohamburgorscontador" "Pref. Novo Hamburgo (Contador)"
  , Tuple "osascoagentefunerario" "Pref. Osasco (Agente Funerário)"
  , Tuple "osascoagentetransito" "Pref. Osasco (Agente de Trânsito)"
  , Tuple "osascoajudante" "Pref. Osasco (Ajudante Geral)"
  , Tuple "osascoanalistarh" "Pref. Osasco (Analista de RH)"
  , Tuple "osascoanestesista" "Pref. Osasco (Médico, Conhecimentos Gerais)"
  , Tuple "osascoatendente" "Pref. Osasco (Atendente)"
  , Tuple "osascoauxiliarcopa" "Pref. Osasco (Auxiliar de Copa e Cozinha)"
  , Tuple "osascoauxiliarservicos" "Pref. Osasco (Auxiliar de Serviços Gerais)"
  , Tuple "osascobibliotecario" "Pref. Osasco (Bibliotecário)"
  , Tuple "osascocardiologista" "Pref. Osasco (Médico Diarista, Raciocínio Lógico)"
  , Tuple "osascocarpinteiro" "Pref. Osasco (Nível Fundamental, Ofícios)"
  , Tuple "osascodefesacivil" "Pref. Osasco (Agente de Defesa Civil)"
  , Tuple "osascoenfermeiroobstetrico" "Pref. Osasco (Enfermeiro, Conhecimentos Gerais)"
  , Tuple "osascofiscalposturas" "Pref. Osasco (Agente Fiscal de Posturas)"
  , Tuple "osascofiscaltributario" "Pref. Osasco (Fiscal Tributário)"
  , Tuple "osascoguardacivil" "Pref. Osasco (Guarda Civil Municipal)"
  , Tuple "osascomotoristaambulancia" "Pref. Osasco (Motorista de Ambulância)"
  , Tuple "osascomotoristafuneraria" "Pref. Osasco (Motorista de Funerária)"
  , Tuple "osascomotoristaleves" "Pref. Osasco (Motorista, Veículos Leves)"
  , Tuple "osascomotoristapesados" "Pref. Osasco (Motorista, Veículos Pesados)"
  , Tuple "osascooficialadm" "Pref. Osasco (Oficial Administrativo)"
  , Tuple "osascooficialescola" "Pref. Osasco (Oficial de Escola)"
  , Tuple "osascoprofessorauditiva" "Pref. Osasco (Professor PEB II, Português)"
  , Tuple "osascoprofessorpdi" "Pref. Osasco (Professor PDI, Português)"
  , Tuple "osascoprofessorpebi" "Pref. Osasco (Professor PEB I, Português)"
  , Tuple "osascotecnicoenfermagem" "Pref. Osasco (Técnico de Enfermagem, Conhecimentos Gerais)"
  , Tuple "osascovigia" "Pref. Osasco (Vigia)"
  , Tuple "ouropretoroadvogado" "Pref. Ouro Preto do Oeste (Advogado)"
  , Tuple "ouropretoroagenteadm" "Pref. Ouro Preto do Oeste (Agente Administrativo)"
  , Tuple "ouropretoroagentelimpeza" "Pref. Ouro Preto do Oeste (Agente de Limpeza e Conservação)"
  , Tuple "ouropretoroartesao" "Pref. Ouro Preto do Oeste (Artesão)"
  , Tuple "ouropretorocontrolador" "Pref. Ouro Preto do Oeste (Controlador Interno)"
  , Tuple "ouropretoroprocurador" "Pref. Ouro Preto do Oeste (Procurador do Município)"
  , Tuple "palhocasccontador" "CM Palhoça (Contador Legislativo)"
  , Tuple "palhocasccontrole" "CM Palhoça (Controlador Interno)"
  , Tuple "palhocasctecnico" "CM Palhoça (Técnico Legislativo)"
  , Tuple "palmeiramissoesagente" "Pref. Palmeira das Missões (Agente Administrativo)"
  , Tuple "palmeiramissoescontador" "Pref. Palmeira das Missões (Contador)"
  , Tuple "palmeiramissoescontrole" "Pref. Palmeira das Missões (Técnico de Controle Interno)"
  , Tuple "palmeiramissoescozinha" "Pref. Palmeira das Missões (Cozinheira)"
  , Tuple "palmeiramissoeseletro" "Pref. Palmeira das Missões (Eletricista)"
  , Tuple "palmeiramissoesfiscal" "Pref. Palmeira das Missões (Fiscal)"
  , Tuple "palmeiramissoesmecanico" "Pref. Palmeira das Missões (Mecânico)"
  , Tuple "palmeiramissoesmonitor" "Pref. Palmeira das Missões (Monitor)"
  , Tuple "palmeiramissoesprocura" "Pref. Palmeira das Missões (Procurador do Município)"
  , Tuple "palmeiramissoestributos" "Pref. Palmeira das Missões (Fiscal Tributário)"
  , Tuple "panambirscontador" "Pref. Panambi (Contador)"
  , Tuple "panambirsfiscal" "Pref. Panambi (Fiscal de Obras e Posturas)"
  , Tuple "panambirsmotorista" "Pref. Panambi (Motorista)"
  , Tuple "panambirsprocurador" "Pref. Panambi (Procurador)"
  , Tuple "panambirstransito" "Pref. Panambi (Fiscal de Trânsito)"
  , Tuple "paraisonortepragenteeducacional" "Pref. Paraíso do Norte (Agente de Apoio Educacional)"
  , Tuple "paraisonorteprfonoaudiologo" "Pref. Paraíso do Norte (Fonoaudiólogo)"
  , Tuple "paraisonorteprtecnicoseguranca" "Pref. Paraíso do Norte (Técnico em Segurança do Trabalho)"
  , Tuple "paraisosulrsagente" "Pref. Paraíso do Sul (Agente Administrativo)"
  , Tuple "paraisosulrscontrole" "Pref. Paraíso do Sul (Controlador Interno)"
  , Tuple "paraisosulrsfiscal" "Pref. Paraíso do Sul (Fiscal de Tributos)"
  , Tuple "paraisosulrsleiturista" "Pref. Paraíso do Sul (Leiturista)"
  , Tuple "paraisosulrsoperario" "Pref. Paraíso do Sul (Operário)"
  , Tuple "passofundorsadmin" "Pref. Passo Fundo (Administrador)"
  , Tuple "passofundorscontador" "Pref. Passo Fundo (Contador)"
  , Tuple "passofundorsprocurador" "Pref. Passo Fundo (Procurador)"
  , Tuple "passofundorstransito" "Pref. Passo Fundo (Agente de Trânsito)"
  , Tuple "passosobradorscontabil" "Pref. Passo do Sobrado (Assistente Contábil)"
  , Tuple "passosobradorscontador" "Pref. Passo do Sobrado (Contador)"
  , Tuple "passosobradorsfazendario" "Pref. Passo do Sobrado (Agente Fazendário)"
  , Tuple "passosobradorslegisl" "Pref. Passo do Sobrado (Assistente Administrativo, Poder Legislativo)"
  , Tuple "passosobradorsprocurador" "Pref. Passo do Sobrado (Procurador Jurídico)"
  , Tuple "passosobradorssemae" "Pref. Passo do Sobrado (Agente do Semae)"
  , Tuple "pauliniaagente" "Pref. Paulínia (Agente de Administração)"
  , Tuple "pauliniacontador" "Pref. Paulínia (Contador)"
  , Tuple "pauliniadiretor" "Pref. Paulínia (Diretor Escolar)"
  , Tuple "pauliniafiscal" "Pref. Paulínia (Agente de Fiscalização)"
  , Tuple "pauliniaguarda" "Pref. Paulínia (Guarda Municipal)"
  , Tuple "pauliniaprocurador" "Pref. Paulínia (Procurador)"
  , Tuple "paulistapeagentetransito" "Pref. Paulista (Agente Municipal de Trânsito)"
  , Tuple "paulistapeguardacivilmunicipal" "Pref. Paulista (Guarda Civil Municipal)"
  , Tuple "pauloafonsobaassessortecnico" "Policlínica Regional de Paulo Afonso (Assessor Técnico)"
  , Tuple "pauloafonsobaassistadm" "Policlínica Regional de Paulo Afonso (Assistente Administrativo)"
  , Tuple "pauloafonsobatecnicoenfermagem" "Policlínica Regional de Paulo Afonso (Técnico em Enfermagem)"
  , Tuple "pauloafonsobaurologista" "Policlínica Regional de Paulo Afonso (Urologista)"
  , Tuple "paulobentorsagente" "Pref. Paulo Bento (Agente Administrativo)"
  , Tuple "paulobentorsagenteesp" "Pref. Paulo Bento (Agente Administrativo Especializado)"
  , Tuple "paulobentorsartifice" "Pref. Paulo Bento (Artífice, Construção Civil)"
  , Tuple "paulobentorscontador" "Pref. Paulo Bento (Contador)"
  , Tuple "paulobentorscontinuo" "Pref. Paulo Bento (Contínuo)"
  , Tuple "paulobentorscontrole" "Pref. Paulo Bento (Agente de Controle Interno)"
  , Tuple "paulobentorsfiscal" "Pref. Paulo Bento (Fiscal Tributário)"
  , Tuple "paulobentorsservente" "Pref. Paulo Bento (Servente)"
  , Tuple "paulobentorstecnico" "Pref. Paulo Bento (Técnico do Controle Interno)"
  , Tuple "pbhagente" "Pref. Belo Horizonte (Agente Executivo)"
  , Tuple "pbhanalistaadm" "Pref. Belo Horizonte (Analista de Gestão, Administração)"
  , Tuple "pbhanalistacontabil" "Pref. Belo Horizonte (Analista de Gestão, Contábeis)"
  , Tuple "pbhanalistaeconomia" "Pref. Belo Horizonte (Analista de Gestão, Economia)"
  , Tuple "pbhauditor" "Pref. Belo Horizonte (Auditor Interno, Direito)"
  , Tuple "pbhauditoradm" "Pref. Belo Horizonte (Auditor Interno, Administração)"
  , Tuple "pbhengenheiro" "Pref. Belo Horizonte (Engenheiro)"
  , Tuple "pcalagente" "PC-AL (Agente)"
  , Tuple "pcalescrivao" "PC-AL (Escrivão)"
  , Tuple "pcamescrivao" "PC-AM (Escrivão)"
  , Tuple "pcaminvestigador" "PC-AM (Investigador)"
  , Tuple "pcamperito" "PC-AM (Perito Criminal)"
  , Tuple "pcdfanalista" "PC-DF (Analista)"
  , Tuple "pcdfcontador" "PC-DF (Gestor, Contador)"
  , Tuple "pcdfgestor" "PC-DF (Gestor)"
  , Tuple "pcesdelegado" "PC-ES (Delegado)"
  , Tuple "pcesinvestigador" "PC-ES (Oficial Investigador)"
  , Tuple "pcmadelegado" "PC-MA (Delegado)"
  , Tuple "pcmainvestigador" "PC-MA (Investigador)"
  , Tuple "pcmalegista" "PC-MA (Médico Legista)"
  , Tuple "pcmaperito" "PC-MA (Perito Criminal)"
  , Tuple "pcmgdelegado" "PC-MG (Delegado)"
  , Tuple "pcmginvestigador" "PC-MG (Investigador)"
  , Tuple "pcmgmedico" "PC-MG (Médico-Legista)"
  , Tuple "pcmgperito" "PC-MG (Perito Criminal)"
  , Tuple "pcmgtpag" "PC-MG (Técnico-Assistente)"
  , Tuple "pcpbdelegado" "PC-PB (Delegado)"
  , Tuple "pcpbescrivao" "PC-PB (Escrivão)"
  , Tuple "pcpbperito" "PC-PB (Perito Oficial)"
  , Tuple "pcpbtecnico" "PC-PB (Técnico em Perícia)"
  , Tuple "pcpedelegado" "PC-PE (Delegado)"
  , Tuple "pcpeescrivao" "PC-PE (Escrivão)"
  , Tuple "pcpidelegado" "PC-PI (Delegado)"
  , Tuple "pcpragente" "PC-PR (Agente)"
  , Tuple "pcprdelegado" "PC-PR (Delegado)"
  , Tuple "pcprpapiloscopista" "PC-PR (Papiloscopista)"
  , Tuple "pcrjauxiliar" "PC-RJ (Auxiliar de Necropsia)"
  , Tuple "pcrjinspetor" "PC-RJ (Inspetor)"
  , Tuple "pcrjinvestigador" "PC-RJ (Investigador)"
  , Tuple "pcrjperito" "PC-RJ (Perito Criminal)"
  , Tuple "pcrjtecnico" "PC-RJ (Técnico de Necropsia)"
  , Tuple "pcrnagente" "PC-RN (Agente e Escrivão)"
  , Tuple "pcrndelegado" "PC-RN (Delegado)"
  , Tuple "pcroagente" "PC-RO (Agente de Polícia)"
  , Tuple "pcrodatiloscopista" "PC-RO (Datiloscopista Policial)"
  , Tuple "pcroescrivao" "PC-RO (Escrivão de Polícia)"
  , Tuple "pcromedicolegista" "PC-RO (Médico-Legista)"
  , Tuple "pcrotecniconecropsia" "PC-RO (Técnico em Necropsia)"
  , Tuple "pcscdelegado" "PC-SC (Delegado)"
  , Tuple "pcscpsicologo" "PC-SC (Psicólogo Policial)"
  , Tuple "pcseescrivao" "PC-SE (Escrivão)"
  , Tuple "petrobrasadministracao" "Petrobras (Administração)"
  , Tuple "petrobrascomercio" "Petrobras (Comércio e Suprimento)"
  , Tuple "petrobraseconomia" "Petrobras (Economia)"
  , Tuple "petrobrasmaritimo" "Petrobras (Transporte Marítimo)"
  , Tuple "petrobrassuperior" "Petrobras (Nível Superior)"
  , Tuple "petrobrassuprimento" "Petrobras (Técnico, Suprimento)"
  , Tuple "petrobrastecnico" "Petrobras (Técnico)"
  , Tuple "pfadministrador" "PF (Administrador)"
  , Tuple "pfagente" "PF (Agente)"
  , Tuple "pfagenteadm" "PF (Agente Administrativo)"
  , Tuple "pfcontador" "PF (Contador)"
  , Tuple "pfdelegado" "PF (Delegado)"
  , Tuple "pfescrivao" "PF (Escrivão)"
  , Tuple "pfestatistico" "PF (Estatístico)"
  , Tuple "pfpapiloscopista" "PF (Papiloscopista)"
  , Tuple "pfperito" "PF (Perito Criminal)"
  , Tuple "pfperitocontabil" "PF (Perito Criminal, Contábil-Financeira)"
  , Tuple "pfperitofisica" "PF (Perito Criminal, Física Forense)"
  , Tuple "pgdfadministrador" "PGDF (Analista, Administração)"
  , Tuple "pgdfanalista" "PGDF (Analista Jurídico)"
  , Tuple "pgdfprocurador" "PGDF (Procurador)"
  , Tuple "pgdftecnico" "PGDF (Técnico Jurídico)"
  , Tuple "pgeacprocurador" "PGE-AC (Procurador)"
  , Tuple "pgealprocurador" "PGE-AL (Procurador)"
  , Tuple "pgeamprocurador" "PGE-AM (Procurador)"
  , Tuple "pgeceprocurador" "PGE-CE (Procurador)"
  , Tuple "pgeesprocurador" "PGE-ES (Procurador)"
  , Tuple "pgemsprocurador" "PGE-MS (Procurador)"
  , Tuple "pgepaprocurador" "PGE-PA (Procurador)"
  , Tuple "pgepbprocurador" "PGE-PB (Procurador)"
  , Tuple "pgepeanalista" "PGE-PE (Analista Administrativo)"
  , Tuple "pgepeassistente" "PGE-PE (Assistente de Procuradoria)"
  , Tuple "pgepecalculista" "PGE-PE (Calculista)"
  , Tuple "pgepegestao" "PGE-PE (Gestão Pública)"
  , Tuple "pgeperh" "PGE-PE (Recursos Humanos)"
  , Tuple "pgepiprocurador" "PGE-PI (Procurador)"
  , Tuple "pgeprprocurador" "PGE-PR (Procurador)"
  , Tuple "pgerjanalista" "PGE-RJ (Analista Processual)"
  , Tuple "pgerjcontabil" "PGE-RJ (Analista Contábil)"
  , Tuple "pgerjtecnico" "PGE-RJ (Técnico Processual)"
  , Tuple "pgernanalista" "PGE-RN (Analista Jurídico)"
  , Tuple "pgernprocurador" "PGE-RN (Procurador)"
  , Tuple "pgeroadministrador" "PGE-RO (Administrador)"
  , Tuple "pgeroanalista" "PGE-RO (Analista Processual)"
  , Tuple "pgerocontador" "PGE-RO (Contador)"
  , Tuple "pgeroprocurador" "PGE-RO (Procurador)"
  , Tuple "pgerorelacoes" "PGE-RO (Relações Públicas)"
  , Tuple "pgerotecnico" "PGE-RO (Técnico da Procuradoria)"
  , Tuple "pgerrprocurador" "PGE-RR (Procurador)"
  , Tuple "pgeseprocurador" "PGE-SE (Procurador)"
  , Tuple "pgmaracajuprocurador" "PGM Aracaju (Procurador)"
  , Tuple "pgmcuiabaprocurador" "PGM Cuiabá (Procurador)"
  , Tuple "pgmfortalezaprocurador" "PGM Fortaleza (Procurador)"
  , Tuple "pgmjpprocurador" "PGM João Pessoa (Procurador)"
  , Tuple "pgmmanausprocurador" "PGM Manaus (Procurador)"
  , Tuple "pgmmsprocurador" "PGM Campo Grande (Procurador)"
  , Tuple "pgmniteroianalista" "PGM Niterói (Analista Processual)"
  , Tuple "pgmniteroicontador" "PGM Niterói (Analista Contábil)"
  , Tuple "pgmniteroiprocurador" "PGM Niterói (Procurador)"
  , Tuple "pgmniteroitecnico" "PGM Niterói (Técnico de Procuradoria)"
  , Tuple "pgmrecifeprocurador" "PGM Recife (Procurador)"
  , Tuple "pgmrioadministrativa" "PGM Rio (Analista Administrativo)"
  , Tuple "pgmrioanalista" "PGM Rio (Analista, Direito)"
  , Tuple "pgmriogestao" "PGM Rio (Analista, Gestão)"
  , Tuple "pgmrnprocurador" "PGM Natal (Procurador)"
  , Tuple "pgmrrprocurador" "PGM Boa Vista (Procurador)"
  , Tuple "pgmspprocurador" "PGM São Paulo (Procurador)"
  , Tuple "pinheiropretoscagente" "Pref. Pinheiro Preto (Agente Administrativo)"
  , Tuple "pinheiropretosclicitacao" "Pref. Pinheiro Preto (Analista de Licitações)"
  , Tuple "pinheiropretoscmotorista" "Pref. Pinheiro Preto (Motorista)"
  , Tuple "pinheiropretosctecnico" "Pref. Pinheiro Preto (Técnico em Recursos Humanos)"
  , Tuple "pmacoficial" "PM-AC (Oficial)"
  , Tuple "pmacsaude" "PM-AC (Oficial de Saúde)"
  , Tuple "pmacsoldado" "PM-AC (Soldado, Músicos)"
  , Tuple "pmalsoldado" "PM-AL (Soldado)"
  , Tuple "pmamoficial" "PM-AM (Oficial)"
  , Tuple "pmamsaude" "PM-AM (Oficial de Saúde)"
  , Tuple "pmamsoldado" "PM-AM (Soldado)"
  , Tuple "pmbcassistente" "Prefeitura de Barra dos Coqueiros (Assistente)"
  , Tuple "pmbcauditor" "Prefeitura de Barra dos Coqueiros (Auditor Fiscal)"
  , Tuple "pmbcfiscal" "Prefeitura de Barra dos Coqueiros (Fiscal de Tributos)"
  , Tuple "pmcesoldado" "PM-CE (Soldado)"
  , Tuple "pmcesoldadocfpquarta" "PM-CE (Soldado, Curso de Formação, 4ª Turma)"
  , Tuple "pmcesoldadocfpterceira" "PM-CE (Soldado, Curso de Formação, 3ª Turma)"
  , Tuple "pmcetenente" "PM-CE (Tenente, Curso de Formação)"
  , Tuple "pmcetenentemaio" "PM-CE (Tenente, Curso de Formação, 2ª Aplicação)"
  , Tuple "pmerjcabo" "PM-RJ (Cabo, Enfermagem)"
  , Tuple "pmerjmedico" "PM-RJ (Oficial Médico)"
  , Tuple "pmerjoficial" "PM-RJ (Oficial)"
  , Tuple "pmerjsoldado" "PMERJ (Soldado)"
  , Tuple "pmespcabo" "PM-SP (Cabo)"
  , Tuple "pmespoficial" "PM-SP (Aluno-Oficial)"
  , Tuple "pmespsoldado" "PM-SP (Soldado)"
  , Tuple "pmfadministrador" "Pref. Florianópolis (Administrador)"
  , Tuple "pmffiscal" "Pref. Florianópolis (Fiscal de Serviços Públicos)"
  , Tuple "pmmamusico" "PM-MA (Soldado Músico)"
  , Tuple "pmmaoficial" "PM-MA (Oficial de Saúde)"
  , Tuple "pmmasoldado" "PM-MA (Soldado)"
  , Tuple "pmpaoficial" "PM-PA (Oficial)"
  , Tuple "pmpapraca" "PM-PA (Praça)"
  , Tuple "pmpboficial" "PM-PB (Oficial)"
  , Tuple "pmscoficial" "PM-SC (Oficial)"
  , Tuple "pmtocadete" "PM-TO (Cadete)"
  , Tuple "pmtoenfermagem" "PM-TO (Soldado de Saúde)"
  , Tuple "pmtomusico" "PM-TO (Músico)"
  , Tuple "pmtopraca" "PM-TO (Soldado)"
  , Tuple "pmtosoldado" "PM-TO (Soldado)"
  , Tuple "polcalauxiliar" "Polícia Científica-AL (Auxiliar de Perícia)"
  , Tuple "polcalengenheiro" "Polícia Científica-AL (Perito Criminal, Engenharia Civil)"
  , Tuple "polcalmedicolegista" "Polícia Científica-AL (Perito Médico Legista)"
  , Tuple "polcalpapiloscopista" "Polícia Científica-AL (Papiloscopista)"
  , Tuple "polcalperito" "Polícia Científica-AL (Perito)"
  , Tuple "polcalperitocontabil" "Polícia Científica-AL (Perito Contábil)"
  , Tuple "polcaltecnico" "Polícia Científica-AL (Técnico Forense)"
  , Tuple "policiapenalrsadm" "Polícia Penal-RS (Analista, Administração)"
  , Tuple "policiapenalrscontabeis" "Polícia Penal-RS (Analista, Ciências Contábeis)"
  , Tuple "policiapenalrsdireito" "Polícia Penal-RS (Analista, Direito)"
  , Tuple "policiapenalrsestat" "Polícia Penal-RS (Analista, Estatística)"
  , Tuple "policiapenalrspolicial" "Polícia Penal-RS (Policial Penal)"
  , Tuple "policiapenalrstecnico" "Polícia Penal-RS (Técnico Administrativo)"
  , Tuple "politecroagente" "POLITEC-RO (Agente)"
  , Tuple "politecroperito" "POLITEC-RO (Perito)"
  , Tuple "politecroperitocontabil" "POLITEC-RO (Perito Criminal, Área 1)"
  , Tuple "pombospeadvogado" "Pref. Pombos (Advogado)"
  , Tuple "pombospeanalistacontroleinterno" "Pref. Pombos (Analista de Controle Interno)"
  , Tuple "pombospeanalistajuridico" "Pref. Pombos (Analista Jurídico)"
  , Tuple "pombospeanalistarecursoshumanos" "Pref. Pombos (Analista de Recursos Humanos)"
  , Tuple "pombospeassistentesocial" "Pref. Pombos (Assistente Social, Sec. Assistência Social)"
  , Tuple "pombospeauditorfiscalreceita" "Pref. Pombos (Auditor Fiscal da Receita Municipal)"
  , Tuple "pombospeauxiliaradministrativo" "Pref. Pombos (Auxiliar Administrativo)"
  , Tuple "pombospeauxiliarcreche" "Pref. Pombos (Auxiliar de Creche)"
  , Tuple "pombospeauxiliarfarmacia" "Pref. Pombos (Auxiliar de Farmácia)"
  , Tuple "pombospeauxiliarservicosgerais" "Pref. Pombos (Auxiliar de Serviços Gerais)"
  , Tuple "pombospefiscaltributos" "Pref. Pombos (Fiscal de Tributos)"
  , Tuple "pombospefisioterapeuta" "Pref. Pombos (Fisioterapeuta)"
  , Tuple "pombospeguardacivilmunicipal" "Pref. Pombos (Guarda Civil Municipal)"
  , Tuple "pombospeprocuradorjur" "Pref. Pombos (Procurador Jurídico Municipal)"
  , Tuple "pombospeprofessorbraillista" "Pref. Pombos (Professor Braillista)"
  , Tuple "pombospeprofessorpa" "Pref. Pombos (Professor PA)"
  , Tuple "pombosperecepcionista" "Pref. Pombos (Recepcionista)"
  , Tuple "pombospetecnicocontabilidade" "Pref. Pombos (Técnico em Contabilidade)"
  , Tuple "pontaporamsassistente" "CM Ponta Porã (Assistente Administrativo)"
  , Tuple "pontaporamsconsultor" "CM Ponta Porã (Consultor Legislativo)"
  , Tuple "pontaporamscontador" "CM Ponta Porã (Contador)"
  , Tuple "pontaporamscontrolador" "CM Ponta Porã (Controlador Interno)"
  , Tuple "pontaporamslicitacao" "CM Ponta Porã (Analista de Licitação e Contratos)"
  , Tuple "pontaporamstecnico" "CM Ponta Porã (Técnico em Informática)"
  , Tuple "portomauarsagronomo" "Pref. Porto Mauá (Engenheiro Agrônomo)"
  , Tuple "portomauarsarquiteto" "Pref. Porto Mauá (Arquiteto)"
  , Tuple "portomauarsauxiliar" "Pref. Porto Mauá (Auxiliar de Abatedouro)"
  , Tuple "portomauarscontrole" "Pref. Porto Mauá (Agente de Controle Interno)"
  , Tuple "portomauarsoficial" "Pref. Porto Mauá (Oficial Administrativo)"
  , Tuple "portomauarsoperario" "Pref. Porto Mauá (Operário Especializado)"
  , Tuple "portovelhoroagentelimpeza" "Pref. Porto Velho (Agente de Limpeza Escolar)"
  , Tuple "portovelhorobibliotecario" "Pref. Porto Velho (Auxiliar Bibliotecário)"
  , Tuple "portovelhoromerendeira" "Pref. Porto Velho (Merendeira Escolar)"
  , Tuple "portovelhoroprocurador" "Pref. Porto Velho (Procurador)"
  , Tuple "portovelhoroprofessorseries" "Pref. Porto Velho (Professor de Séries Iniciais)"
  , Tuple "portovelhorosecretariaescolar" "Pref. Porto Velho (Agente de Secretaria Escolar)"
  , Tuple "portovelhorosupervisor" "Pref. Porto Velho (Supervisor Educacional)"
  , Tuple "potimspagenteadministrativo" "Pref. Potim (Agente Administrativo)"
  , Tuple "potimspagentefiscaltransito" "Pref. Potim (Agente Fiscal de Trânsito)"
  , Tuple "potimspagenteoperacional" "Pref. Potim (Agente Operacional)"
  , Tuple "potimspanalistaorcamento" "Pref. Potim (Analista de Planejamento e Orçamento)"
  , Tuple "potimspassistentesocial" "Pref. Potim (Assistente Social)"
  , Tuple "potimspcozinheiro" "Pref. Potim (Cozinheiro)"
  , Tuple "potimspoperadormaquinas" "Pref. Potim (Operador de Máquinas)"
  , Tuple "potimspprocuradorjur" "Pref. Potim (Procurador Jurídico Municipal)"
  , Tuple "prefandradinaprocurador" "Prefeitura de Andradina (Procurador)"
  , Tuple "prefaracajuauditor" "Prefeitura de Aracaju (Auditor de Tributos)"
  , Tuple "prefbhprocurador" "Prefeitura de Belo Horizonte (Procurador)"
  , Tuple "prefboavistaanalista" "Pref. Boa Vista (Analista, Saúde)"
  , Tuple "prefboavistaassistente" "Pref. Boa Vista (Assistente Administrativo)"
  , Tuple "prefboavistaguarda" "Prefeitura de Boa Vista (Guarda)"
  , Tuple "prefcachoeiroagente" "Prefeitura de Cachoeiro de Itapemirim (Agente)"
  , Tuple "prefcachoeiroapoio" "Pref. Cachoeiro de Itapemirim (Agente de Apoio Educacional)"
  , Tuple "prefcachoeiroauditor" "Prefeitura de Cachoeiro de Itapemirim (Auditor)"
  , Tuple "prefcachoeiroauxiliar" "Prefeitura de Cachoeiro de Itapemirim (Auxiliar)"
  , Tuple "prefcachoeiroconsumidor" "Pref. Cachoeiro de Itapemirim (Auditor Fiscal de Defesa do Consumidor)"
  , Tuple "prefcachoeirocontador" "Prefeitura de Cachoeiro de Itapemirim (Contador)"
  , Tuple "prefcachoeiroengenheiro" "Prefeitura de Cachoeiro de Itapemirim (Engenheiro)"
  , Tuple "prefcachoeiroguarda" "Prefeitura de Cachoeiro de Itapemirim (Guarda)"
  , Tuple "prefcachoeiroobras" "Pref. Cachoeiro de Itapemirim (Auditor Fiscal de Obras)"
  , Tuple "prefcachoeiroposturas" "Prefeitura de Cachoeiro de Itapemirim (Fiscal de Posturas)"
  , Tuple "prefcachoeiroprocurador" "Prefeitura de Cachoeiro de Itapemirim (Procurador)"
  , Tuple "prefcachoeiroprofessor" "Prefeitura de Cachoeiro de Itapemirim (Nível Superior)"
  , Tuple "prefcachoeirosaude" "Prefeitura de Cachoeiro de Itapemirim (Nível Superior, Saúde)"
  , Tuple "prefcachoeirotecnico" "Prefeitura de Cachoeiro de Itapemirim (Nível Médio)"
  , Tuple "prefcachoeirotransito" "Pref. Cachoeiro de Itapemirim (Engenheiro de Trânsito e Tráfego)"
  , Tuple "prefcamacariassistente" "Prefeitura de Camaçari (Assistente)"
  , Tuple "prefcamacarimedico" "Prefeitura de Camaçari (Nível Superior, Saúde)"
  , Tuple "prefcamacariprocurador" "Prefeitura de Camaçari (Procurador)"
  , Tuple "prefcamacaritecnico" "Prefeitura de Camaçari (Técnico Fazendário)"
  , Tuple "prefestanciaadministrador" "Prefeitura de Estância (Administrador)"
  , Tuple "prefestanciacontador" "Prefeitura de Estância (Contador)"
  , Tuple "prefestanciafiscal" "Pref. Estância (Fiscal Municipal, Obras e Posturas)"
  , Tuple "prefestanciainformatica" "Prefeitura de Estância (Técnico de Informática)"
  , Tuple "prefestanciamotorista" "Prefeitura de Estância (Motorista)"
  , Tuple "prefestanciaprofessor" "Prefeitura de Estância (Nível Superior)"
  , Tuple "prefestanciatecnico" "Prefeitura de Estância (Nível Médio)"
  , Tuple "prefjoinvilleauxiliar" "Prefeitura de Joinville (Auxiliar)"
  , Tuple "prefjoinvillematematica" "Prefeitura de Joinville (Professor de Matemática)"
  , Tuple "prefjoinvilleportugues" "Prefeitura de Joinville (Professor de Português)"
  , Tuple "prefjoinvilleprofessor" "Prefeitura de Joinville (Professor)"
  , Tuple "prefjpauditor" "CGM João Pessoa (Auditor)"
  , Tuple "prefjpinfraestrutura" "Pref. João Pessoa (Auditor de Controle Interno, Infraestrutura)"
  , Tuple "prefjptecnico" "CGM João Pessoa (Técnico)"
  , Tuple "prefmossoroanalista" "Prefeitura de Mossoró (Analista)"
  , Tuple "prefmossoroanalistacontabil" "Prefeitura de Mossoró (Analista Contábil)"
  , Tuple "prefmossoroauditor" "Prefeitura de Mossoró (Auditor)"
  , Tuple "prefmossoroauditorcontabil" "Prefeitura de Mossoró (Auditor Fiscal, Contabilidade)"
  , Tuple "prefmossoroauditordireito" "Prefeitura de Mossoró (Auditor Fiscal, Direito)"
  , Tuple "prefmossoroprocurador" "Prefeitura de Mossoró (Procurador)"
  , Tuple "prefpiresrioassistentesocial" "Prefeitura de Pires do Rio (Assistente Social)"
  , Tuple "prefpiresrioauxiliar" "Prefeitura de Pires do Rio (Auxiliar de Serviços Gerais)"
  , Tuple "prefpiresriomonitor" "Prefeitura de Pires do Rio (Monitor de Creche)"
  , Tuple "prefpiresrioprocurador" "Prefeitura de Pires do Rio (Procurador)"
  , Tuple "prefportoalegreanalista" "PGM Porto Alegre (Analista)"
  , Tuple "prefsaocristovaoguarda" "Prefeitura de São Cristóvão (Guarda)"
  , Tuple "prefsaocristovaoprof" "Pref. São Cristóvão (Professor)"
  , Tuple "prefsaocristovaosuperior" "Prefeitura de São Cristóvão (Nível Superior)"
  , Tuple "prefsaoluistecnico" "Prefeitura de São Luís (Nível Superior)"
  , Tuple "prefsaoluistecnicomedio" "Prefeitura de São Luís (Nível Médio)"
  , Tuple "prefsjcguarda" "Pref. São José dos Campos (Guarda Municipal)"
  , Tuple "prevesteioadvogado" "Prev-Esteio (Advogado)"
  , Tuple "prevesteioassistente" "Prev-Esteio (Assistente Administrativo)"
  , Tuple "prevesteiocontador" "Prev-Esteio (Contador)"
  , Tuple "prevesteiogestor" "Prev-Esteio (Gestor Financeiro)"
  , Tuple "prevesteiotecnico" "Prev-Esteio (Técnico em Contabilidade)"
  , Tuple "previsinopmtadvogado" "PreviSinop (Advogado)"
  , Tuple "previsinopmtagenteadm" "PreviSinop (Agente Administrativo Previdenciário)"
  , Tuple "previsinopmtanalistalicitacoes" "PreviSinop (Analista de Apoio Administrativo e Licitações)"
  , Tuple "previsinopmtassistadm" "PreviSinop (Assistente Administrativo Previdenciário)"
  , Tuple "previsinopmtcontador" "PreviSinop (Contador)"
  , Tuple "prfformacaodois" "PRF (Curso de Formação, 2ª prova)"
  , Tuple "prfformacaoum" "PRF (Curso de Formação, 1ª prova)"
  , Tuple "procempaadvogado" "PROCEMPA (Advogado)"
  , Tuple "procempaassistente" "PROCEMPA (Técnico Administrativo)"
  , Tuple "procempacontador" "PROCEMPA (Contador)"
  , Tuple "procempafinanceiro" "PROCEMPA (Analista Financeiro)"
  , Tuple "procempalogistica" "PROCEMPA (Analista, Logística)"
  , Tuple "procemparh" "PROCEMPA (Analista, Recursos Humanos)"
  , Tuple "procergsadministracao" "PROCERGS (Assistente Técnico, Técnico em Administração)"
  , Tuple "procergsadvogado" "PROCERGS (Analista Técnico, Advogado)"
  , Tuple "procergsanalista" "PROCERGS (Analista Técnico, Engenheiro de Segurança do Trabalho)"
  , Tuple "procergsassistente" "PROCERGS (Assistente Administrativo)"
  , Tuple "procergscontabilidade" "PROCERGS (Assistente Técnico, Técnico em Contabilidade)"
  , Tuple "prodestesanalistati" "PRODEST (Analista de Tecnologia da Informação)"
  , Tuple "quatroirmaosrsadm" "Pref. Quatro Irmãos (Agente Administrativo III)"
  , Tuple "quatroirmaosrsauxiliar" "Pref. Quatro Irmãos (Agente Administrativo I)"
  , Tuple "quatroirmaosrscontabil" "Pref. Quatro Irmãos (Técnico em Contabilidade)"
  , Tuple "quatroirmaosrscontrole" "Pref. Quatro Irmãos (Agente de Controle Interno)"
  , Tuple "quatroirmaosrsoperario" "Pref. Quatro Irmãos (Operário)"
  , Tuple "quatroirmaosrsrh" "Pref. Quatro Irmãos (Agente Administrativo, Recursos Humanos)"
  , Tuple "rbprevanalista" "RBPREV (Analista Previdenciário)"
  , Tuple "rbprevanalistati" "RBPREV (Analista Previdenciário, Tecnologia da Informação)"
  , Tuple "rbprevcontador" "RBPREV (Analista Previdenciário, Contador)"
  , Tuple "rbprevprocurador" "RBPREV (Procurador Jurídico Previdenciário)"
  , Tuple "rbprevtecnico" "RBPREV (Técnico Previdenciário)"
  , Tuple "recifeagente" "Pref. Recife (Agente de Apoio Escolar)"
  , Tuple "recifeanalista" "Pref. Recife (Analista de Controle Interno)"
  , Tuple "recifeauditor" "Pref. Recife (Auditor do Tesouro)"
  , Tuple "recifeauditorb" "Pref. Recife (Auditor do Tesouro, Prova 2)"
  , Tuple "recifepeagentesaude" "Pref. Recife (Agente de Saúde Ambiental)"
  , Tuple "recifepeassistentesocial" "Pref. Recife (Assistente Social)"
  , Tuple "recifeperedutordanos" "Pref. Recife (Agente Redutor de Danos)"
  , Tuple "remansobaagentetributos" "Pref. Remanso (Agente de Tributos Municipais)"
  , Tuple "remansobaauditorfiscal" "Pref. Remanso (Auditor Fiscal)"
  , Tuple "rfbauditor" "Receita Federal (Auditor-Fiscal)"
  , Tuple "rfbformacao" "Receita Federal (Curso de Formação)"
  , Tuple "riobrancoacauditor" "Pref. Rio Branco (Auditor Municipal de Controle Interno)"
  , Tuple "riobrancoaccontador" "Pref. Rio Branco (Contador)"
  , Tuple "riobrancoacprocurador" "Pref. Rio Branco (Procurador Municipal)"
  , Tuple "riobrancoactecnicoti" "Pref. Rio Branco (Técnico em Informática)"
  , Tuple "rolantersagenteadm" "Pref. Rolante (Agente Administrativo)"
  , Tuple "rolantersatendente" "Pref. Rolante (Atendente Recepcionista)"
  , Tuple "rolantersauxcontabil" "Pref. Rolante (Auxiliar de Contabilidade)"
  , Tuple "rolantersfinancas" "Pref. Rolante (Agente de Finanças e Tesouraria)"
  , Tuple "rolantersfiscaltrib" "Pref. Rolante (Fiscal Tributário)"
  , Tuple "rolimdemouraauditorinterno" "Pref. Rolim de Moura (Auditor Interno)"
  , Tuple "rolimdemouraauxiliarsecretaria" "Pref. Rolim de Moura (Auxiliar de Secretaria)"
  , Tuple "rolimdemouracontratacao" "Pref. Rolim de Moura (Agente Público de Contratação)"
  , Tuple "rolimdemourafiscalobras" "Pref. Rolim de Moura (Fiscal de Obras e Posturas)"
  , Tuple "rolimdemourafiscaltributario" "Pref. Rolim de Moura (Fiscal Tributário)"
  , Tuple "rolimdemouramerendeira" "Pref. Rolim de Moura (Merendeira)"
  , Tuple "rolimdemouratecnicoinformatica" "Pref. Rolim de Moura (Técnico em Informática)"
  , Tuple "saaelinharescontabilidade" "SAAE Linhares (Técnico em Contabilidade)"
  , Tuple "saaelinharesleiturista" "SAAE Linhares (Leiturista)"
  , Tuple "saaelinharesoficial" "SAAE Linhares (Oficial Administrativo)"
  , Tuple "saaelinharesservicosgerais" "SAAE Linhares (Agente de Serviços Gerais)"
  , Tuple "saaelinharestecnicoti" "SAAE Linhares (Técnico em Tecnologia da Informação e Comunicação)"
  , Tuple "saaevicosaajudanteadm" "SAAE Viçosa (Ajudante Administrativo)"
  , Tuple "saaevicosacontabil" "SAAE Viçosa (Técnico em Contabilidade)"
  , Tuple "saaevicosaprocurador" "SAAE Viçosa (Procurador Jurídico)"
  , Tuple "saaevilhenaagente" "SAAE Vilhena (Agente Administrativo)"
  , Tuple "saaevilhenacontador" "SAAE Vilhena (Contador)"
  , Tuple "saaevilhenamotorista" "SAAE Vilhena (Motorista de Viaturas Pesadas)"
  , Tuple "saltojacuirsauditor" "Pref. Salto do Jacuí (Auditor Fiscal Tributário)"
  , Tuple "saltojacuirscontador" "Pref. Salto do Jacuí (Contador)"
  , Tuple "saltojacuirscontrole" "Pref. Salto do Jacuí (Agente de Controle Interno)"
  , Tuple "saltojacuirsgestorrh" "Pref. Salto do Jacuí (Gestor de Recursos Humanos)"
  , Tuple "saltojacuirsoficialadm" "Pref. Salto do Jacuí (Oficial Administrativo)"
  , Tuple "saltojacuirsoperador" "Pref. Salto do Jacuí (Operador de Veículos e Máquinas)"
  , Tuple "saltojacuirsprocurador" "Pref. Salto do Jacuí (Procurador Jurídico)"
  , Tuple "salvadoragentefiscal" "Pref. Salvador (Agente de Fiscalização)"
  , Tuple "salvadoranalista" "Pref. Salvador (Analista)"
  , Tuple "salvadorcoordenador" "Pref. Salvador (Coordenador Pedagógico)"
  , Tuple "salvadorespecialista" "Pref. Salvador (Especialista em Políticas Públicas)"
  , Tuple "salvadorfiscal" "Pref. Salvador (Fiscal de Serviços)"
  , Tuple "salvadorguarda" "Pref. Salvador (Guarda Civil Municipal)"
  , Tuple "salvadorprofessor" "Pref. Salvador (Professor)"
  , Tuple "salvadortecnico" "Pref. Salvador (Técnico)"
  , Tuple "salvadortransito" "Pref. Salvador (Agente de Trânsito)"
  , Tuple "samaecnovosanalista" "SAMAE Campos Novos (Analista Técnico)"
  , Tuple "samaecnovosassistadm" "SAMAE Campos Novos (Assistente Administrativo)"
  , Tuple "samaecnovosauxadm" "SAMAE Campos Novos (Auxiliar Administrativo)"
  , Tuple "samaecnovosauxoper" "SAMAE Campos Novos (Auxiliar de Operações)"
  , Tuple "samaecnovosoperador" "SAMAE Campos Novos (Operador de Equipamentos Pesados)"
  , Tuple "santaluziaroadvogado" "Pref. Santa Luzia d'Oeste (Advogado, 40 Horas)"
  , Tuple "santaluziaroagenteadm" "Pref. Santa Luzia d'Oeste (Agente Administrativo)"
  , Tuple "santaluziaroanalistasistemas" "Pref. Santa Luzia d'Oeste (Analista de Sistemas)"
  , Tuple "santaluziaroartificecopa" "Pref. Santa Luzia d'Oeste (Artífice em Copa e Cozinha)"
  , Tuple "santaluziaroasscontrole" "Pref. Santa Luzia d'Oeste (Assistente de Controle Interno)"
  , Tuple "santaluziaroauditor" "Pref. Santa Luzia d'Oeste (Auditor)"
  , Tuple "santaluziarocontador" "Pref. Santa Luzia d'Oeste (Contador)"
  , Tuple "santaluziarofiscalobras" "Pref. Santa Luzia d'Oeste (Fiscal de Obras e Postura)"
  , Tuple "santaluziarofiscaltrib" "Pref. Santa Luzia d'Oeste (Fiscal Tributário)"
  , Tuple "santoandreagente" "Pref. Santo André (Agente de Políticas Públicas)"
  , Tuple "santoaugustorsadvogado" "Pref. Santo Augusto (Advogado)"
  , Tuple "santoaugustorsauditor" "Pref. Santo Augusto (Auditor Fiscal de Tributos Municipais)"
  , Tuple "santoaugustorsauxcozinha" "Pref. Santo Augusto (Auxiliar de Cozinha)"
  , Tuple "santoaugustorsauxodonto" "Pref. Santo Augusto (Auxiliar de Odontologia)"
  , Tuple "santoaugustorscompras" "Pref. Santo Augusto (Oficial de Compras)"
  , Tuple "santoaugustorscontador" "Pref. Santo Augusto (Contador)"
  , Tuple "santoaugustorscontrole" "Pref. Santo Augusto (Técnico em Controle Interno)"
  , Tuple "santoaugustorsencanador" "Pref. Santo Augusto (Encanador)"
  , Tuple "santoaugustorsmonitor" "Pref. Santo Augusto (Monitor de Escola)"
  , Tuple "santoaugustorsoficialadm" "Pref. Santo Augusto (Oficial Administrativo)"
  , Tuple "santoaugustorsoperario" "Pref. Santo Augusto (Operário)"
  , Tuple "santoaugustorsrecepcao" "Pref. Santo Augusto (Recepcionista)"
  , Tuple "santoaugustorsservente" "Pref. Santo Augusto (Servente)"
  , Tuple "santoaugustorstecrh" "Pref. Santo Augusto (Técnico em Recursos Humanos)"
  , Tuple "santoaugustorstesoureiro" "Pref. Santo Augusto (Tesoureiro)"
  , Tuple "saofeliperoagente" "Pref. São Felipe d'Oeste (Agente Administrativo)"
  , Tuple "saofeliperocontador" "Pref. São Felipe d'Oeste (Contador)"
  , Tuple "saofeliperocontador2" "Pref. São Felipe d'Oeste (Contador)"
  , Tuple "saofeliperocontrolador" "Pref. São Felipe d'Oeste (Controlador Interno)"
  , Tuple "saofeliperofiscalpatrimonio" "Pref. São Felipe d'Oeste (Fiscal de Patrimônio)"
  , Tuple "saofeliperopregoeiro" "Pref. São Felipe d'Oeste (Pregoeiro)"
  , Tuple "saofeliperoprocurador" "Pref. São Felipe d'Oeste (Procurador Jurídico)"
  , Tuple "saofeliperoservicosdiversos" "Pref. São Felipe d'Oeste (Auxiliar de Serviços Diversos)"
  , Tuple "saofrpaularsauditor" "Pref. São Francisco de Paula (Auditor Fiscal da Receita Municipal)"
  , Tuple "saofrpaularsfiscal" "Pref. São Francisco de Paula (Fiscal)"
  , Tuple "saofrpaularsjuridico" "Pref. São Francisco de Paula (Analista Jurídico)"
  , Tuple "saofrpaularsoperador" "Pref. São Francisco de Paula (Operador de Máquinas)"
  , Tuple "saolourencoprofessor" "Pref. São Lourenço da Mata (Professor, Português)"
  , Tuple "saolourencoprofessormulti" "Pref. São Lourenço da Mata (Professor Multidisciplinar, Português)"
  , Tuple "saomartinhocmtesoureiro" "CM São Martinho da Serra (Tesoureiro)"
  , Tuple "saomartinhorsagente" "Pref. São Martinho da Serra (Agente Administrativo)"
  , Tuple "saomartinhorsagenteadm" "Pref. São Martinho (Agente Administrativo)"
  , Tuple "saomartinhorsajudante" "Pref. São Martinho da Serra (Ajudante Administrativo)"
  , Tuple "saomartinhorsassistadm" "Pref. São Martinho (Assistente Administrativo)"
  , Tuple "saomartinhorsauxiliar" "Pref. São Martinho da Serra (Auxiliar de Serviços Gerais)"
  , Tuple "saomartinhorscontador" "Pref. São Martinho (Contador)"
  , Tuple "saomartinhorscontrole" "Pref. São Martinho (Controlador Interno)"
  , Tuple "saomartinhorsdomestica" "Pref. São Martinho (Doméstica)"
  , Tuple "saomartinhorsfiscaltrib" "Pref. São Martinho (Fiscal Tributário)"
  , Tuple "saomartinhorsmanutencao" "Pref. São Martinho da Serra (Agente Auxiliar de Manutenção)"
  , Tuple "saomartinhorsmotorista" "Pref. São Martinho (Motorista)"
  , Tuple "saomartinhorsprocurador" "Pref. São Martinho (Procurador Jurídico)"
  , Tuple "saomartinhorssecretario" "Pref. São Martinho (Secretário de Escola)"
  , Tuple "saomartinhorsteccontabil" "Pref. São Martinho (Técnico em Contabilidade)"
  , Tuple "saomartinhorstecnico" "Pref. São Martinho da Serra (Técnico Contábil)"
  , Tuple "saomartinhoserrarscontador" "Pref. São Martinho da Serra (Contador)"
  , Tuple "sapezalmtassistente" "Pref. Sapezal (Assistente Administrativo)"
  , Tuple "sapezalmtcontador" "Pref. Sapezal (Contador)"
  , Tuple "sapezalmtfiscalobras" "Pref. Sapezal (Fiscal de Obras e Posturas)"
  , Tuple "sapezalmtfiscaltributos" "Pref. Sapezal (Fiscal de Tributos)"
  , Tuple "sapezalmtguarda" "Pref. Sapezal (Guarda Municipal)"
  , Tuple "sapezalmtprocurador" "Pref. Sapezal (Procurador)"
  , Tuple "sapucaiarsadministrador" "Pref. Sapucaia do Sul (Administrador)"
  , Tuple "sapucaiarsadvogado" "Pref. Sapucaia do Sul (Advogado)"
  , Tuple "sapucaiarscontador" "Pref. Sapucaia do Sul (Contador)"
  , Tuple "sapucaiarsmotorista" "Pref. Sapucaia do Sul (Motorista)"
  , Tuple "sapucaiarstecnico" "Pref. Sapucaia do Sul (Técnico Contábil)"
  , Tuple "sapucaiarstributario" "Pref. Sapucaia do Sul (Agente Tributário)"
  , Tuple "sapucaiarsurbanismo" "Pref. Sapucaia do Sul (Fiscal de Urbanismo)"
  , Tuple "sasdhassistente" "SASDH Niterói (Nível Superior, Conhecimentos Gerais)"
  , Tuple "sasdhauxiliar" "SASDH Niterói (Auxiliar Administrativo)"
  , Tuple "sbentounapeprofessor" "Pref. São Bento do Una (Professor I)"
  , Tuple "sbentounapeprofessorarte" "Pref. São Bento do Una (Professor de Arte)"
  , Tuple "sdspeagente" "Polícia Civil-PE (Agente)"
  , Tuple "sdspeauxiliar" "Polícia Científica-PE (Auxiliar)"
  , Tuple "sdspedelegado" "Polícia Civil-PE (Delegado)"
  , Tuple "sdspeescrivao" "Polícia Civil-PE (Escrivão)"
  , Tuple "sdspepapiloscopista" "Polícia Científica-PE (Auxiliar de Papiloscopista)"
  , Tuple "sdspeperito" "Polícia Científica-PE (Perito)"
  , Tuple "sdspeperitoodontologia" "Polícia Científica-PE (Perito, Odontologia)"
  , Tuple "seadapauxiliar" "SEAD-AP (Auxiliar Técnico Pericial)"
  , Tuple "seadapcuidador" "SEAD-AP (Cuidador)"
  , Tuple "seadappedagogo" "SEAD-AP (Pedagogo)"
  , Tuple "seadapperito" "SEAD-AP (Perito Criminal)"
  , Tuple "seadapprofessor" "SEAD-AP (Professor, Português)"
  , Tuple "seadaptecnico" "SEAD-AP (Técnico Pericial)"
  , Tuple "seadaptradutor" "SEAD-AP (Tradutor de Libras)"
  , Tuple "seadseespecialista" "SEAD-SE (Gestor Governamental)"
  , Tuple "seadsemodulo1" "SEAD-SE (Curso de Formação, Módulo 1)"
  , Tuple "seadsemodulo4" "SEAD-SE (Curso de Formação, Módulo 4)"
  , Tuple "seadsemodulo5" "SEAD-SE (Curso de Formação, Módulo 5)"
  , Tuple "seapbaagente" "SEAP-BA (Agente Penitenciário)"
  , Tuple "seapprauditor" "SEAP-PR (Auditor Fiscal)"
  , Tuple "seapprauditortarde" "SEAP-PR (Auditor Fiscal, Prova 2)"
  , Tuple "seascadministrador" "SEA-SC (Administrador)"
  , Tuple "seascanalista" "SEA-SC (Analista Técnico Administrativo II)"
  , Tuple "seasceconomista" "SEA-SC (Economista)"
  , Tuple "seasctecnicoagrimensura" "SEA-SC (Técnico em Atividade de Engenharia, Agrimensura)"
  , Tuple "seasicanalista" "SEASIC-SE (Nível Superior, Português)"
  , Tuple "seberirsagente" "Pref. Seberi (Agente Administrativo Auxiliar)"
  , Tuple "seberirscontrolador" "Pref. Seberi (Controlador Interno)"
  , Tuple "seberirsdomestica" "Pref. Seberi (Doméstica)"
  , Tuple "seberirsoficial" "Pref. Seberi (Oficial Legislativo)"
  , Tuple "secadtoprofessor" "SEDUC-TO (Professor, Conhecimentos Gerais)"
  , Tuple "secontesadministracao" "SECONT-ES (Auditor, Administração)"
  , Tuple "secontesauditor" "SECONT-ES (Auditor)"
  , Tuple "secontescontabil" "SECONT-ES (Contabilidade)"
  , Tuple "seconteseconomista" "SECONT-ES (Economista)"
  , Tuple "secontesengenharia" "SECONT-ES (Auditor, Engenharia Civil)"
  , Tuple "secontesjuridico" "SECONT-ES (Jurídico)"
  , Tuple "secontestecnologia" "SECONT-ES (Auditor, Tecnologia da Informação)"
  , Tuple "seducalprofessor" "SEDUC-AL (Professor)"
  , Tuple "seducamassistente" "SEDUC-AM (Assistente Técnico)"
  , Tuple "seducamcontador" "SEDUC-AM (Contador)"
  , Tuple "seducamestatistico" "SEDUC-AM (Estatístico)"
  , Tuple "seducammerendeiro" "SEDUC-AM (Merendeiro)"
  , Tuple "seducamprofessor" "SEDUC-AM (Professor, Conhecimentos Gerais)"
  , Tuple "seducrobibliotecario" "SEDUC-RO (Analista Educacional, Biblioteconomista)"
  , Tuple "seducrointerpretelibras" "SEDUC-RO (Técnico Educacional, Intérprete de Libras)"
  , Tuple "seducroprofessor" "SEDUC-RO (Professor)"
  , Tuple "seducrotecnicoalimentacao" "SEDUC-RO (Técnico Educacional, Alimentação)"
  , Tuple "seducrotecnicolimpeza" "SEDUC-RO (Técnico Educacional, Limpeza)"
  , Tuple "seducrotecnicosecretariado" "SEDUC-RO (Técnico Educacional, Secretariado)"
  , Tuple "sedurbpbagente" "Pref. João Pessoa (Agente de Controle Urbano)"
  , Tuple "seeacprofessor" "SEE-AC (Professor P2)"
  , Tuple "seecrnprofessor" "SEEC-RN (Professor, Conhecimentos Gerais)"
  , Tuple "seedfanalista" "SEE-DF (Analista, Administração)"
  , Tuple "seedfcontador" "SEE-DF (Analista, Contabilidade)"
  , Tuple "seedfdireito" "SEE-DF (Analista, Direito)"
  , Tuple "seedfmonitor" "SEE-DF (Monitor)"
  , Tuple "seedfprofessor" "SEE-DF (Professor)"
  , Tuple "seedfprofessor2" "SEE-DF (Professor, Atividades)"
  , Tuple "seedfsecretario" "SEE-DF (Secretário Escolar)"
  , Tuple "seedftecnico" "SEE-DF (Técnico, Apoio Administrativo)"
  , Tuple "seemganalista" "SEE-MG (Analista Educacional)"
  , Tuple "seemginspetor" "SEE-MG (Inspetor Escolar)"
  , Tuple "seemgprofessor" "SEE-MG (Professor, Conhecimentos Gerais)"
  , Tuple "seemgtecnico" "SEE-MG (Técnico da Educação)"
  , Tuple "seepeanalista" "SEE-PE (Analista em Gestão Educacional)"
  , Tuple "seepeassistente" "SEE-PE (Assistente Administrativo)"
  , Tuple "seepecontador" "SEE-PE (Analista, Contábeis)"
  , Tuple "seepedireito" "SEE-PE (Analista, Direito)"
  , Tuple "seepeespecial" "SEE-PE (Professor Braillista, Médio)"
  , Tuple "seepeespecialsuperior" "SEE-PE (Professor Braillista, Superior)"
  , Tuple "seepeprofessor" "SEE-PE (Professor)"
  , Tuple "seepeprofessor2" "SEE-PE (Professor, Básicos)"
  , Tuple "seepeprofissional" "SEE-PE (Professor de Educação Profissional)"
  , Tuple "sefapradministrador" "SEFA-PR (Agente Fazendário, Administrador)"
  , Tuple "sefapreconomista" "SEFA-PR (Agente Fazendário, Economista)"
  , Tuple "sefaprestatistico" "SEFA-PR (Agente Fazendário, Estatístico)"
  , Tuple "sefazaccontador" "SEFAZ-AC (Contador)"
  , Tuple "sefazacespecialista" "SEFAZ-AC (Especialista da Fazenda)"
  , Tuple "sefazactecnico" "SEFAZ-AC (Técnico da Fazenda)"
  , Tuple "sefazalauditor" "Sefaz-AL (Auditor Fiscal)"
  , Tuple "sefazalauditorfinancas" "Sefaz-AL (Auditor de Finanças)"
  , Tuple "sefazalauditorfinancas2" "SEFAZ-AL (Auditor de Finanças e Controle de Arrecadação)"
  , Tuple "sefazamanalistati" "SEFAZ-AM (Analista de TI)"
  , Tuple "sefazamarrecadacao" "SEFAZ-AM (Técnico de Arrecadação)"
  , Tuple "sefazamassistente" "SEFAZ-AM (Assistente Administrativo)"
  , Tuple "sefazamauditorfinancas" "SEFAZ-AM (Auditor de Finanças e Controle)"
  , Tuple "sefazamauditorfinancasp2" "SEFAZ-AM (Auditor de Finanças, Prova 2)"
  , Tuple "sefazamauditorfiscal" "SEFAZ-AM (Auditor Fiscal, Prova 1)"
  , Tuple "sefazamauditorfiscalp2" "SEFAZ-AM (Auditor Fiscal, Prova 2)"
  , Tuple "sefazamtecnico" "SEFAZ-AM (Técnico da Fazenda)"
  , Tuple "sefazamtecnicop2" "SEFAZ-AM (Técnico da Fazenda, Prova 2)"
  , Tuple "sefazbaagente" "SEFAZ-BA (Agente de Tributos)"
  , Tuple "sefazbaagenteti" "SEFAZ-BA (Agente de Tributos, TI)"
  , Tuple "sefazbaagentetrib" "SEFAZ-BA (Agente de Tributos, Tributária)"
  , Tuple "sefazceauditor" "SEFAZ-CE (Auditor Fiscal)"
  , Tuple "sefazcejuridico" "SEFAZ-CE (Auditor Fiscal Jurídico)"
  , Tuple "sefazesconsultor" "SEFAZ-ES (Consultor do Tesouro)"
  , Tuple "sefazesconsultorcontabil" "SEFAZ-ES (Consultor, Contábeis)"
  , Tuple "sefazesconsultoreconomia" "SEFAZ-ES (Consultor, Economia)"
  , Tuple "sefazmtfiscal" "SEFAZ-MT (Fiscal de Tributos)"
  , Tuple "sefazmtfiscaltarde" "SEFAZ-MT (Fiscal de Tributos, Prova 2)"
  , Tuple "sefazrjanalista" "Sefaz-RJ (Analista)"
  , Tuple "sefazrjanalistaadm" "Sefaz-RJ (Analista Administrativo)"
  , Tuple "sefazrjanalistacontabil" "Sefaz-RJ (Analista Contábil)"
  , Tuple "sefazrjanalistaeconomico" "SEFAZ-RJ (Analista, Econômico-Financeira)"
  , Tuple "sefazrrauditor" "Sefaz-RR (Auditor Fiscal)"
  , Tuple "sefazrsassistente" "Sefaz-RS (Assistente)"
  , Tuple "sefazrsauditor" "Sefaz-RS (Auditor)"
  , Tuple "sefazrstecnico" "Sefaz-RS (Técnico Tributário)"
  , Tuple "sefazrstecnico2" "Sefaz-RS (Técnico Tributário)"
  , Tuple "sefazseauditormodulo2" "SEFAZ-SE (Curso de Preparação, Módulo 2)"
  , Tuple "sefazseauditormodulo3" "SEFAZ-SE (Curso de Preparação, Módulo 3)"
  , Tuple "sefinfortalezaadm" "Sefin Fortaleza (Administração)"
  , Tuple "sefinfortalezaanalista" "Sefin Fortaleza (Analista, Direito)"
  , Tuple "sefinfortalezaauditor" "Sefin Fortaleza (Auditor)"
  , Tuple "sefinfortalezacontabil" "Sefin Fortaleza (Contabilidade)"
  , Tuple "sefinfortalezaeconomia" "Sefin Fortaleza (Economia)"
  , Tuple "sefinroauditor" "SEFIN-RO (Auditor Fiscal)"
  , Tuple "sefinrocontador" "SEFIN-RO (Contador)"
  , Tuple "sefinrotecnico" "SEFIN-RO (Técnico Tributário)"
  , Tuple "sefmgauditor" "SEF-MG (Auditor Fiscal)"
  , Tuple "sefmgauditoria" "SEF-MG (Auditor Fiscal, Auditoria)"
  , Tuple "sefmgtributacao" "SEF-MG (Auditor Fiscal, Tributação)"
  , Tuple "segepmaauxiliar" "PC-MA (Auxiliar de Perícia)"
  , Tuple "segepmadelegado" "PC-MA (Delegado)"
  , Tuple "segepmaescrivao" "PC-MA (Escrivão)"
  , Tuple "segepmainvestigador" "PC-MA (Investigador)"
  , Tuple "segepmasoldado" "PM-MA (Soldado)"
  , Tuple "segredorsassistente" "Pref. Segredo (Assistente Administrativo)"
  , Tuple "segredorsauxiliar" "Pref. Segredo (Auxiliar de Administração)"
  , Tuple "segredorsmonitor" "Pref. Segredo (Monitor de Escola)"
  , Tuple "sejapmaagente" "SEJAP-MA (Agente Penitenciário)"
  , Tuple "sejusesinspetor" "SEJUS-ES (Inspetor Penitenciário)"
  , Tuple "semaamanalista" "SEMA-AM (Analista Ambiental)"
  , Tuple "semaamanalistacontabil" "SEMA-AM (Analista Ambiental, Contabilidade)"
  , Tuple "semaamassistente" "SEMA-AM (Assistente)"
  , Tuple "semaamjuridico" "SEMA-AM (Jurídico)"
  , Tuple "semaamtecnico" "SEMA-AM (Técnico)"
  , Tuple "semaamtecnicocontabil" "SEMA-AM (Técnico de Nível Superior, Contabilidade)"
  , Tuple "semadassistente" "SEMSA Manaus (Assistente Administrativo)"
  , Tuple "semadassistente30h" "SEMSA Manaus (Assistente Administrativo, 30h)"
  , Tuple "semadcondutor" "SEMSA Manaus (Condutor de Ambulância)"
  , Tuple "semadmedico" "SEMSA Manaus (Nível Superior, Conhecimentos Gerais)"
  , Tuple "semadmotolancia" "SEMSA Manaus (Condutor de Motolância)"
  , Tuple "semecportovelhoassistente" "SEMEC Porto Velho (Assistente de Arrecadação)"
  , Tuple "semecportovelhoassistentecg" "SEMEC Porto Velho (Assistente, Gerais)"
  , Tuple "semecportovelhoauditor" "SEMEC Porto Velho (Auditor Fiscal)"
  , Tuple "semecportovelhoauditorcg" "SEMEC Porto Velho (Auditor Fiscal, Gerais)"
  , Tuple "semedaracajuprofessor" "SEMED Aracaju (Professor)"
  , Tuple "semusniagente" "SEMUS Nova Iguaçu (Agente de Saúde)"
  , Tuple "semusnijuridico" "SEMUS Nova Iguaçu (Analista Jurídico)"
  , Tuple "senadoadvogado" "Senado (Advogado)"
  , Tuple "senadoanalista" "Senado (Analista Legislativo)"
  , Tuple "senadoanalistacontabil" "Senado (Analista, Contabilidade)"
  , Tuple "senadoanalistaprocesso" "Senado (Analista, Processo Legislativo)"
  , Tuple "senadoconsultorcivil" "Senado (Consultor, Civil)"
  , Tuple "senadoconsultorconstitucional" "Senado (Consultor, Constitucional)"
  , Tuple "senadoconsultordh" "Senado (Consultor, Direitos Humanos)"
  , Tuple "senadoconsultoreconomico" "Senado (Consultor, Direito Econômico)"
  , Tuple "senadoconsultorfinanceiro" "Senado (Consultor, Sistema Financeiro)"
  , Tuple "senadoconsultorpenal" "Senado (Consultor, Penal)"
  , Tuple "senadoconsultorprevidencia" "Senado (Consultor, Previdência)"
  , Tuple "senadoconsultorpronunciamentos" "Senado (Consultor, Pronunciamentos)"
  , Tuple "senadoconsultortrabalho" "Senado (Consultor, Trabalho)"
  , Tuple "senadoconsultortributario" "Senado (Consultor, Tributário)"
  , Tuple "senadopolicial" "Senado (Policial Legislativo)"
  , Tuple "senadoredacao" "Senado (Analista, Registro e Redação)"
  , Tuple "sepladdfformacaofinancas" "SEPLAD-DF (Curso de Formação, Finanças)"
  , Tuple "sepladdfformacaoplanejamento" "SEPLAD-DF (Curso de Formação, Planejamento)"
  , Tuple "sepladdfformacaoturma" "SEPLAD-DF (Curso de Formação, 2ª turma)"
  , Tuple "sepladdfplanejamento" "SEPLAD-DF (Auditor, Planejamento e Orçamento)"
  , Tuple "sepladdfplanejamentoesp" "SEPLAD-DF (Auditor, Planejamento, Especializados)"
  , Tuple "seplagalcontador" "SEPLAG-AL (Contador)"
  , Tuple "seplagalespecialista" "SEPLAG-AL (Especialista)"
  , Tuple "seplagalplanejamento" "SEPLAG-AL (Planejamento)"
  , Tuple "seplagceanalista" "SEPLAG-CE (Analista)"
  , Tuple "seplagcecontador" "SEPLAG-CE (Contador)"
  , Tuple "seplagcegovernanca" "SEPLAG-CE (Governança)"
  , Tuple "seplagcepessoas" "SEPLAG-CE (Gestão de Pessoas)"
  , Tuple "seplagceplanejamento" "SEPLAG-CE (Planejamento)"
  , Tuple "seplagniteroianalista" "SEPLAG Niterói (Analista de Políticas Públicas)"
  , Tuple "seplagniteroiauditor" "CGM Niterói (Auditor, Auditoria Governamental)"
  , Tuple "seplagniteroicontroladoria" "CGM Niterói (Auditor, Controladoria)"
  , Tuple "seplagniteroigovernanca" "SEPLAG Niterói (Curso de Formação, Semana 1)"
  , Tuple "seplagniteroiinovacao" "SEPLAG Niterói (Curso de Formação, Semana 4, Analista)"
  , Tuple "seplagniteroiintegridade" "SEPLAG Niterói (Curso de Formação, Semana 4, Auditor)"
  , Tuple "seplagniteroipoliticas" "SEPLAG Niterói (Curso de Formação, Semana 3)"
  , Tuple "seplagniteroiprocessos" "SEPLAG Niterói (Curso de Formação, Semana 2)"
  , Tuple "seplagniteroiti" "SEPLAG Niterói (Analista, Tecnologia)"
  , Tuple "seplanrranalista" "SEPLAN-RR (Analista)"
  , Tuple "seplanrranalistati" "SEPLAN-RR (Analista de TI)"
  , Tuple "sepogroanalista" "SEPOG-RO (Analista de Planejamento e Finanças)"
  , Tuple "sepogroespecialista" "SEPOG-RO (Especialista em Políticas Públicas)"
  , Tuple "sepogroformacaoanalista" "SEPOG-RO (Curso de Formação, Analista)"
  , Tuple "sepogroformacaoanalistati" "SEPOG-RO (Curso de Formação, Analista de TI)"
  , Tuple "sepogroformacaoespecialista" "SEPOG-RO (Curso de Formação, Especialista)"
  , Tuple "sepogroformacaotecnico" "SEPOG-RO (Curso de Formação, Técnico)"
  , Tuple "sepogroformacaotecnicoti" "SEPOG-RO (Curso de Formação, Técnico de TI)"
  , Tuple "sepogrotecnico" "SEPOG-RO (Técnico em Políticas Públicas)"
  , Tuple "sepogrotecnicoti" "SEPOG-RO (Técnico em TI)"
  , Tuple "serespeagente" "SERES-PE (Agente)"
  , Tuple "seringueirasroagenteadm" "Pref. Seringueiras (Agente Administrativo)"
  , Tuple "seringueirasroalmoxarife" "Pref. Seringueiras (Almoxarife)"
  , Tuple "seringueirasrofiscalobras" "Pref. Seringueiras (Fiscal de Obras)"
  , Tuple "seringueirasrofiscalpostura" "Pref. Seringueiras (Fiscal de Postura)"
  , Tuple "seringueirasrofiscaltrib" "Pref. Seringueiras (Fiscal Tributário)"
  , Tuple "serproanalista" "Serpro (Analista)"
  , Tuple "sesaualassistente" "SESAU-AL (Assistente em Saúde)"
  , Tuple "sesaualassistentesocial" "SESAU-AL (Especialista, Serviço Social)"
  , Tuple "sesaualespecialista" "SESAU-AL (Especialista em Saúde)"
  , Tuple "sesaualmedio" "SESAU-AL (Nível Médio)"
  , Tuple "sesaualsuperior" "SESAU-AL (Nível Superior)"
  , Tuple "sesmtadministrador" "SES-MT (Administrador)"
  , Tuple "sesmtadvogado" "SES-MT (Advogado)"
  , Tuple "sesmtcontador" "SES-MT (Contador)"
  , Tuple "sesmtestatistico" "SES-MT (Estatístico)"
  , Tuple "sesmttecnico" "SES-MT (Nível Médio, Conhecimentos Gerais)"
  , Tuple "sesspmedicograu" "SES-SP (Médico do GRAU)"
  , Tuple "sestoadministrador" "SES-TO (Administrador Hospitalar)"
  , Tuple "sestoassistente" "SES-TO (Assistente de Serviços de Saúde)"
  , Tuple "sestoexecutivo" "SES-TO (Executivo em Saúde)"
  , Tuple "sestogestor" "SES-TO (Gestor em Saúde)"
  , Tuple "simaescadministrador" "SIMAE-SC (Administrador)"
  , Tuple "simaescadvogado" "SIMAE-SC (Advogado)"
  , Tuple "simaescagente" "SIMAE-SC (Agente Administrativo)"
  , Tuple "simaescanalista" "SIMAE-SC (Analista Administrativo Financeiro)"
  , Tuple "simaescauxiliar" "SIMAE-SC (Auxiliar de Controle Operacional)"
  , Tuple "simaesccontador" "SIMAE-SC (Contador)"
  , Tuple "simaescobras" "SIMAE-SC (Agente de Obras)"
  , Tuple "simaescrh" "SIMAE-SC (Analista em Recursos Humanos)"
  , Tuple "sinopmtfiscaltributario" "Pref. Sinop (Fiscal Tributário)"
  , Tuple "sinopmtmotoristaiv" "Pref. Sinop (Motorista IV)"
  , Tuple "sinopmtoperadormaquinas" "Pref. Sinop (Operador de Máquinas)"
  , Tuple "sinopmtprocuradorjuridico" "Pref. Sinop (Procurador Jurídico)"
  , Tuple "sinopmttecadmeducacional" "Pref. Sinop (Técnico Administrativo Educacional, Administração Escolar)"
  , Tuple "sjcadministracao" "Pref. São José dos Campos (Analista, Administração)"
  , Tuple "sjcagente" "Pref. São José dos Campos (Agentes de Saúde e Educação)"
  , Tuple "sjcanalista" "Pref. São José dos Campos (Analista, Conhecimentos Gerais)"
  , Tuple "sjcanalistaadm" "Pref. São José dos Campos (Analista, Administração)"
  , Tuple "sjcanalistacontabil" "Pref. São José dos Campos (Analista, Contábeis)"
  , Tuple "sjcanalistadireito" "Pref. São José dos Campos (Analista, Direito)"
  , Tuple "sjcanalistasaude" "Pref. São José dos Campos (Analista em Saúde)"
  , Tuple "sjcassistente" "Pref. São José dos Campos (Assistente em Gestão)"
  , Tuple "sjcauditor" "Pref. São José dos Campos (Auditor Tributário)"
  , Tuple "sjccontabeis" "Pref. São José dos Campos (Analista, Contábeis)"
  , Tuple "sjcprocurador" "Pref. São José dos Campos (Procurador)"
  , Tuple "sjcprofessor" "Pref. São José dos Campos (Professor, Português)"
  , Tuple "sjcprofessori" "Pref. São José dos Campos (Professor I, Conhecimentos Gerais)"
  , Tuple "sjcprofessorii" "Pref. São José dos Campos (Professor II, Conhecimentos Gerais)"
  , Tuple "sjcsaudeanalista" "Pref. São José dos Campos (Analista em Saúde)"
  , Tuple "sjcsaudetecnico" "Pref. São José dos Campos (Assistente Técnico em Saúde)"
  , Tuple "sjcservicos" "Pref. São José dos Campos (Agente de Serviços Gerais)"
  , Tuple "sjctecnico" "Pref. São José dos Campos (Técnico Tributário)"
  , Tuple "sjctecnicosaude" "Pref. São José dos Campos (Assistente Técnico em Saúde)"
  , Tuple "sludfadministrador" "SLU-DF (Analista, Administração)"
  , Tuple "sludfcontador" "SLU-DF (Analista Contábil)"
  , Tuple "sludfinformatica" "SLU-DF (Analista, Informática)"
  , Tuple "sludfmodernizacao" "SLU-DF (Analista, Modernização da Gestão)"
  , Tuple "sludfproducao" "SLU-DF (Analista, Engenharia de Produção)"
  , Tuple "sludfrelacoespublicas" "SLU-DF (Analista, Relações Públicas)"
  , Tuple "sludfsegurancatrabalho" "SLU-DF (Analista, Segurança do Trabalho)"
  , Tuple "sludfservicosocial" "SLU-DF (Analista, Serviço Social)"
  , Tuple "smespprofessor" "SME-SP (Professor, Fundamental II e Médio)"
  , Tuple "smespprofessorinfantil" "SME-SP (Professor, Infantil e Fundamental I)"
  , Tuple "smfcuiabaauditor" "SMF Cuiabá (Auditor Fiscal)"
  , Tuple "smfcuiabadireito" "SMF Cuiabá (Auditor, Direito Tributário)"
  , Tuple "smfcuiabagestao" "SMF Cuiabá (Auditor, Gestão Tributária)"
  , Tuple "smfrjanalista" "SMF-RJ (Analista de Planejamento)"
  , Tuple "smfrjanalistafinanceiro" "SMF-RJ (Analista de Planejamento, Prova 2)"
  , Tuple "smfrjfiscal" "SMF-RJ (Fiscal de Rendas)"
  , Tuple "smfrjfiscaltributario" "SMF-RJ (Fiscal de Rendas, Prova 2)"
  , Tuple "soledadersapoio" "Pref. Soledade (Agente de Apoio Educacional)"
  , Tuple "soledaderscontador" "Pref. Soledade (Contador)"
  , Tuple "soledaderscontrole" "Pref. Soledade (Agente de Controle Interno)"
  , Tuple "soledadersoficial" "Pref. Soledade (Oficial Administrativo)"
  , Tuple "soledadersprocurador" "Pref. Soledade (Procurador)"
  , Tuple "soledaderstecnico" "Pref. Soledade (Técnico em Contabilidade)"
  , Tuple "soledaderstesoureiro" "Pref. Soledade (Tesoureiro)"
  , Tuple "soledaderstributario" "Pref. Soledade (Fiscal Tributário)"
  , Tuple "spggrsadministrador" "SPGG-RS (Analista Administrador)"
  , Tuple "spggrscontador" "SPGG-RS (Analista Contador)"
  , Tuple "spggrseconomista" "SPGG-RS (Analista Economista)"
  , Tuple "spggrsestatistico" "SPGG-RS (Analista Estatístico)"
  , Tuple "spggrsgestao" "SPGG-RS (Analista de Gestão Pública)"
  , Tuple "spggrsjuridico" "SPGG-RS (Analista Jurídico)"
  , Tuple "spggrsmedico" "SPGG-RS (Médico Clínico Geral)"
  , Tuple "sspamassistente" "SSP-AM (Assistente Operacional)"
  , Tuple "sspamtecnico" "SSP-AM (Técnico de Nível Superior)"
  , Tuple "stj" "STJ"
  , Tuple "stjadministrativo" "STJ (Analista Administrativo)"
  , Tuple "stjanalista" "STJ (Analista Administrativo)"
  , Tuple "stjapoio" "STJ (Analista, Apoio Especializado)"
  , Tuple "stjcontadoria" "STJ (Analista Contadoria)"
  , Tuple "stjinspetor" "STJ (Inspetor da Polícia Judicial)"
  , Tuple "stjoficial" "STJ (Oficial de Justiça)"
  , Tuple "stjseguranca" "STJ (Analista Segurança)"
  , Tuple "stjtecnico" "STJ (Técnico)"
  , Tuple "stjtecnicosistemas" "STJ (Técnico, Apoio Especializado)"
  , Tuple "stmadministracao" "STM (Analista, Administração)"
  , Tuple "stmadministrativo" "STM (Analista Administrativo)"
  , Tuple "stmagente" "STM (Agente da Polícia Judicial)"
  , Tuple "stmcontabilidade" "STM (Analista, Contabilidade)"
  , Tuple "stmestatistica" "STM (Analista, Estatística)"
  , Tuple "stmprogramacao" "STM (Técnico, Programação)"
  , Tuple "stmrevisor" "STM (Analista, Revisão de Texto)"
  , Tuple "stmtecnico" "STM (Técnico Judiciário)"
  , Tuple "stmtecnicocontabil" "STM (Técnico, Contabilidade)"
  , Tuple "stnauditor" "STN (Auditor Federal de Finanças)"
  , Tuple "stnauditorcontabil" "STN (Auditor Federal, Contábil)"
  , Tuple "stnauditorcontratacoes" "STN (Auditor Federal, Contratações)"
  , Tuple "stnauditoreconomia" "STN (Auditor Federal, Econômico-Financeira)"
  , Tuple "sudeneadministracao" "SUDENE (Analista, Administração)"
  , Tuple "sudeneagente" "SUDENE (Agente Administrativo)"
  , Tuple "sudenecontador" "SUDENE (Contador)"
  , Tuple "sudenecontrole" "SUDENE (Analista, Controle Interno)"
  , Tuple "sudeneestatistico" "SUDENE (Estatístico)"
  , Tuple "sudenejuridico" "SUDENE (Analista, Jurídicas)"
  , Tuple "surubimpeadministrador" "Pref. Surubim (Administrador)"
  , Tuple "surubimpeadvogado" "Pref. Surubim (Advogado)"
  , Tuple "surubimpeagenteouvidoria" "Pref. Surubim (Agente de Ouvidoria)"
  , Tuple "surubimpeagentetransito" "Pref. Surubim (Agente de Trânsito)"
  , Tuple "surubimpeagentetributacao" "Pref. Surubim (Agente de Tributação)"
  , Tuple "surubimpeauditortributos" "Pref. Surubim (Auditor de Tributos)"
  , Tuple "surubimpeauxadm" "Pref. Surubim (Auxiliar Administrativo)"
  , Tuple "surubimpecontador" "Pref. Surubim (Contador)"
  , Tuple "surubimpeguardamunicipal" "Pref. Surubim (Guarda Municipal)"
  , Tuple "surubimpeprofessoriimatematica" "Pref. Surubim (Professor II, Matemática)"
  , Tuple "surubimpepsicologo" "Pref. Surubim (Psicólogo, Secretaria de Assistência Social)"
  , Tuple "surubimpetecnicoadministrativo" "Pref. Surubim (Técnico Administrativo)"
  , Tuple "surubimpetecnicoenfermagem" "Pref. Surubim (Técnico em Enfermagem)"
  , Tuple "susepersagente" "SUSEPE-RS (Agente Penitenciário)"
  , Tuple "suseperscontabeis" "SUSEPE-RS (Técnico Superior Penitenciário, Ciências Contábeis)"
  , Tuple "susepersdireito" "SUSEPE-RS (Técnico Superior Penitenciário, Direito)"
  , Tuple "susepersestatistica" "SUSEPE-RS (Técnico Superior Penitenciário, Estatística)"
  , Tuple "suseperstecnico" "SUSEPE-RS (Agente Penitenciário Administrativo)"
  , Tuple "susepmercados" "SUSEP (Analista, Mercados)"
  , Tuple "svferrerpeguardamunicipal" "Pref. São Vicente Férrer (Guarda Municipal)"
  , Tuple "tangaramtadministrador" "Pref. Tangará da Serra (Administrador)"
  , Tuple "tangaramtagente" "Pref. Tangará da Serra (Agente Administrativo)"
  , Tuple "tangaramtajudante" "Pref. Tangará da Serra (Ajudante de Serviços Gerais, SAMAE)"
  , Tuple "tangaramtalimentacao" "Pref. Tangará da Serra (Apoio Educacional, Alimentação Escolar)"
  , Tuple "tangaramtauditor" "Pref. Tangará da Serra (Auditor Tributário)"
  , Tuple "tangaramtborracheiro" "Pref. Tangará da Serra (Borracheiro)"
  , Tuple "tangaramtcontador" "Pref. Tangará da Serra (Contador)"
  , Tuple "tangaramtcontrolador" "Pref. Tangará da Serra (Controlador Interno)"
  , Tuple "tangaramtfiscal" "Pref. Tangará da Serra (Fiscal de Atividades Urbanas)"
  , Tuple "tangaramtgestaoeduc" "Pref. Tangará da Serra (Técnico em Gestão Educacional)"
  , Tuple "tangaramtprocurador" "Pref. Tangará da Serra (Procurador Municipal)"
  , Tuple "tangaramtrh" "Pref. Tangará da Serra (Técnico em Recursos Humanos)"
  , Tuple "tapejararsadministrador" "Pref. Tapejara (Administrador)"
  , Tuple "tapejararsagente" "Pref. Tapejara (Agente Administrativo)"
  , Tuple "tapejararsatendente" "Pref. Tapejara (Atendente)"
  , Tuple "tapejararscontador" "Pref. Tapejara (Contador)"
  , Tuple "tapejararscozinheiro" "Pref. Tapejara (Cozinheiro)"
  , Tuple "tapejararstributario" "Pref. Tapejara (Fiscal Tributário)"
  , Tuple "tapurahmtanalistaadm" "Pref. Tapurah (Analista Administrativo)"
  , Tuple "tapurahmtassistadmii" "Pref. Tapurah (Assistente Administrativo II)"
  , Tuple "tapurahmtauditortributos" "Pref. Tapurah (Auditor de Tributos)"
  , Tuple "tapurahmtauxvigilancia" "Pref. Tapurah (Auxiliar de Vigilância Epidemiológica)"
  , Tuple "tapurahmtcontroladorinterno" "Pref. Tapurah (Controlador Interno)"
  , Tuple "tapurahmtfiscalobras" "Pref. Tapurah (Fiscal de Obras)"
  , Tuple "tapurahmtlavadorlubrificador" "Pref. Tapurah (Lavador/Lubrificador)"
  , Tuple "tapurahmtprocuradorjuridico" "Pref. Tapurah (Procurador Jurídico)"
  , Tuple "taquarucursagente" "Pref. Taquaruçu do Sul (Agente Administrativo)"
  , Tuple "taquarucursauxiliar" "Pref. Taquaruçu do Sul (Agente Administrativo Auxiliar)"
  , Tuple "taquarucurscontador" "Pref. Taquaruçu do Sul (Contador)"
  , Tuple "taquarucurseletricista" "Pref. Taquaruçu do Sul (Eletricista)"
  , Tuple "taquarucursenfermagem" "Pref. Taquaruçu do Sul (Técnico em Enfermagem)"
  , Tuple "taquarucursoperario" "Pref. Taquaruçu do Sul (Operário)"
  , Tuple "taquarucurstesoureiro" "Pref. Taquaruçu do Sul (Tesoureiro)"
  , Tuple "taubatespguardacivilmunicipal" "Pref. Taubaté (Guarda Civil Municipal)"
  , Tuple "tbgauditoria" "TBG (Analista, Auditoria)"
  , Tuple "tbgcontabil" "TBG (Analista Contábil)"
  , Tuple "tbggestao" "TBG (Analista, Gestão)"
  , Tuple "tbgjuridico" "TBG (Analista Jurídico)"
  , Tuple "tbgtecnico" "TBG (Técnico)"
  , Tuple "tcdfanalista" "TC-DF (Analista Administrativo)"
  , Tuple "tcdfauditor" "TCDF (Auditor)"
  , Tuple "tcdfauditorpsicologia" "TCDF (Auditor, Psicologia)"
  , Tuple "tcdfauditorti" "TCDF (Auditor, TI)"
  , Tuple "tcdfprocurador" "MPC-DF (Procurador)"
  , Tuple "tcdfprocurador2" "MPC-DF (Procurador)"
  , Tuple "tcdfti" "TC-DF (Auditor, TI)"
  , Tuple "tceacanalista" "TCE-AC (Analista)"
  , Tuple "tceacanalistaadm" "TCE-AC (Analista Administrativo)"
  , Tuple "tceacanalistacontabil" "TCE-AC (Analista Contábil)"
  , Tuple "tceacanalistati" "TCE-AC (Analista de TI)"
  , Tuple "tceacauditor" "TCE-AC (Auditor)"
  , Tuple "tceacauditoradm" "TCE-AC (Auditor, Administração)"
  , Tuple "tceacauditorcontabil" "TCE-AC (Auditor, Contabilidade)"
  , Tuple "tceacministerial" "TCE-AC (Analista Ministerial)"
  , Tuple "tceacministerialadm" "TCE-AC (Analista Ministerial, Administração)"
  , Tuple "tceactecnico" "TCE-AC (Técnico)"
  , Tuple "tceactecnicoti" "TCE-AC (Técnico de TI)"
  , Tuple "tceamauditor" "TCE-AM (Auditor Técnico)"
  , Tuple "tceamauditorgov" "TCE-AM (Auditor, Auditoria Governamental)"
  , Tuple "tceamauditormpc" "TCE-AM (Auditor, Ministério Público de Contas)"
  , Tuple "tcebaanalista" "TCE-BA (Analista de Controle Externo)"
  , Tuple "tcebaauditor" "TCE-BA (Auditor de Controle Externo)"
  , Tuple "tceesauditor" "TCE-ES (Auditor de Controle Externo)"
  , Tuple "tceesconselheiro" "TCE-ES (Conselheiro Substituto)"
  , Tuple "tcegocontabil" "TCE-GO (Analista, Contábeis)"
  , Tuple "tcegocontrole" "TCE-GO (Analista, Controle Externo)"
  , Tuple "tcegojuridico" "TCE-GO (Analista, Jurídica)"
  , Tuple "tcemgadministracao" "TCE-MG (Administração)"
  , Tuple "tcemgcontabeis" "TCE-MG (Ciências Contábeis)"
  , Tuple "tcemgdireito" "TCE-MG (Direito)"
  , Tuple "tcemgeconomia" "TCE-MG (Ciências Econômicas)"
  , Tuple "tcemsanalista" "TCE-MS (Analista)"
  , Tuple "tcemsauditor" "TCE-MS (Auditor)"
  , Tuple "tcemsauditorcontabil" "TCE-MS (Auditor, Contabilidade)"
  , Tuple "tcemsauditorti" "TCE-MS (Auditor, TI)"
  , Tuple "tcemsprocurador" "MPC-MS (Procurador)"
  , Tuple "tcepaadministracao" "TCE-PA (Auditor, Administração)"
  , Tuple "tcepaadministrativa" "TCE-PA (Auditor, Administrativa)"
  , Tuple "tcepaatuaria" "TCE-PA (Auditor, Atuária)"
  , Tuple "tcepaatuariais" "TCE-PA (Auditor, Ciências Atuariais)"
  , Tuple "tcepaauditor" "TCE-PA (Auditor)"
  , Tuple "tcepaauditoradministracao" "TCE-PA (Auditor, Administração)"
  , Tuple "tcepaauxiliar" "TCE-PA (Auxiliar)"
  , Tuple "tcepaauxiliarinformatica" "TCE-PA (Auxiliar de Informática)"
  , Tuple "tcepaauxiliartecnico" "TCE-PA (Auxiliar Técnico)"
  , Tuple "tcepacontabilidade" "TCE-PA (Contabilidade)"
  , Tuple "tcepacontador" "TCE-PA (Auditor, Contabilidade)"
  , Tuple "tcepadados" "TCE-PA (Auditor, Ciência de Dados)"
  , Tuple "tcepadireito" "TCE-PA (Direito)"
  , Tuple "tcepaeconomia" "TCE-PA (Auditor, Economia)"
  , Tuple "tcepaeducacional" "TCE-PA (Auditor, Educacional)"
  , Tuple "tcepaestatistica" "TCE-PA (Estatística)"
  , Tuple "tcepafiscaladministracao" "TCE-PA (Auditor, Fiscalização e Administração)"
  , Tuple "tcepafiscalcontabil" "TCE-PA (Auditor, Fiscalização Contábil)"
  , Tuple "tcepafiscaldireito" "TCE-PA (Auditor, Fiscalização Direito)"
  , Tuple "tcepafiscalizacaocontabil" "TCE-PA (Auditor Fiscalização, Contabilidade)"
  , Tuple "tcepafiscalizacaodireito" "TCE-PA (Auditor Fiscalização, Direito)"
  , Tuple "tcepafiscalizacaoestatistica" "TCE-PA (Auditor Fiscalização, Estatística)"
  , Tuple "tcepagestao" "TCE-PA (Auditor, Gestão Governamental)"
  , Tuple "tcepajuridico" "TCE-PA (Auditor, Direito)"
  , Tuple "tcepapessoas" "TCE-PA (Auditor, Gestão de Pessoas)"
  , Tuple "tcepaplanejamento" "TCE-PA (Auditor, Planejamento e Administração)"
  , Tuple "tcepaprocuradoria" "TCE-PA (Auditor, Procuradoria)"
  , Tuple "tcepapsicologia" "TCE-PA (Auditor, Psicologia)"
  , Tuple "tcepbagente" "TCE-PB (Agente de Documentação)"
  , Tuple "tcepbauditor" "TCE-PB (Auditor)"
  , Tuple "tcepbmedico" "TCE-PB (Médico)"
  , Tuple "tcepeanalista" "TCE-PE (Analista)"
  , Tuple "tcepeauditor" "TCE-PE (Auditor)"
  , Tuple "tcepegestao" "TCE-PE (Gestão)"
  , Tuple "tcepejulgamento" "TCE-PE (Analista de Julgamento)"
  , Tuple "tcepeprocurador" "TCE-PE (Procurador)"
  , Tuple "tcepiassistente" "TCE-PI (Assistente de Administração)"
  , Tuple "tcepiauditor" "TCE-PI (Auditor de Controle Externo)"
  , Tuple "tceprauditor" "TCE-PR (Auditor)"
  , Tuple "tceprauditor2" "TCE-PR (Auditor)"
  , Tuple "tceprauditoradm" "TCE-PR (Auditor, Administração)"
  , Tuple "tceprauditorcontabil" "TCE-PR (Auditor, Contabilidade)"
  , Tuple "tceprauditoreconomia" "TCE-PR (Auditor, Economia)"
  , Tuple "tceprauditorjuridico" "TCE-PR (Auditor, Jurídico)"
  , Tuple "tcerjanalista" "TCE-RJ (Analista)"
  , Tuple "tcerjauditor" "TCE-RJ (Auditor Substituto)"
  , Tuple "tcerjcontabil" "TCE-RJ (Contabilidade)"
  , Tuple "tcerjcontrole" "TCE-RJ (Controle Interno)"
  , Tuple "tcerjdireito" "TCE-RJ (Direito)"
  , Tuple "tcerjprocurador" "MPC-RJ (Procurador)"
  , Tuple "tcerjti" "TCE-RJ (TI)"
  , Tuple "tcernadministracao" "TCE-RN (Auditor, Administração)"
  , Tuple "tcernanalista" "TCE-RN (Analista Administrativo)"
  , Tuple "tcernanalistati" "TCE-RN (Analista, TI)"
  , Tuple "tcernassessor" "TCE-RN (Assessor Jurídico)"
  , Tuple "tcernatuaria" "TCE-RN (Auditor, Atuária)"
  , Tuple "tcernauditorti" "TCE-RN (Auditor, TI)"
  , Tuple "tcerninspetor" "TCE-RN (Inspetor)"
  , Tuple "tcernmedico" "TCE-RN (Médico)"
  , Tuple "tceroauditoradministracao" "TCE-RO (Auditor, Administração)"
  , Tuple "tceroauditorcontabil" "TCE-RO (Auditor, Contabilidade)"
  , Tuple "tceroauditordireito" "TCE-RO (Auditor, Direito)"
  , Tuple "tceroauditoreconomia" "TCE-RO (Auditor, Economia)"
  , Tuple "tceroprocurador" "MPC-RO (Procurador)"
  , Tuple "tcerranalista" "TCE-RR (Analista Administrativo)"
  , Tuple "tcerratuarial" "TCE-RR (Auditor, Atuária)"
  , Tuple "tcerrauditor" "TCE-RR (Auditor de Controle Externo)"
  , Tuple "tcerrconselheiro" "TCE-RR (Conselheiro Substituto)"
  , Tuple "tcerrcontabeis" "TCE-RR (Auditor, Contábeis)"
  , Tuple "tcerrdados" "TCE-RR (Auditor, Dados)"
  , Tuple "tcerrjuridicas" "TCE-RR (Auditor, Jurídicas)"
  , Tuple "tcerrtecnico" "TCE-RR (Técnico Administrativo)"
  , Tuple "tcersauditor" "TCE-RS (Auditor de Controle Externo)"
  , Tuple "tcersauditorcontabil" "TCE-RS (Auditor, Contábeis)"
  , Tuple "tcescadministracao" "TCE-SC (Auditor, Administração)"
  , Tuple "tcescatuaria" "TCE-SC (Auditor, Atuária)"
  , Tuple "tcescauditor" "TCE-SC (Auditor)"
  , Tuple "tcesccontabil" "TCE-SC (Auditor, Contabilidade)"
  , Tuple "tcescdireito" "TCE-SC (Auditor, Direito)"
  , Tuple "tcesceconomia" "TCE-SC (Auditor, Economia)"
  , Tuple "tcescti" "TCE-SC (Auditor, Computação)"
  , Tuple "tceseanalista" "TCE-SE (Analista)"
  , Tuple "tcespagente" "TCE-SP (Agente da Fiscalização)"
  , Tuple "tcespauxiliar" "TCE-SP (Auxiliar da Fiscalização)"
  , Tuple "tcetoanalista" "TCE-TO (Analista Técnico)"
  , Tuple "tcetoanalistacontabil" "TCE-TO (Analista, Contábeis)"
  , Tuple "tcetoanalistadireito" "TCE-TO (Analista, Direito)"
  , Tuple "tcetoanalistaletras" "TCE-TO (Analista, Letras)"
  , Tuple "tcetoassistente" "TCE-TO (Assistente de Controle Externo)"
  , Tuple "tcetoauditor" "TCE-TO (Auditor de Controle Externo)"
  , Tuple "tcetoauditoradministracao" "TCE-TO (Auditor, Administração)"
  , Tuple "tcetoauditorcontabil" "TCE-TO (Auditor, Contábeis)"
  , Tuple "tcetoauditordireito" "TCE-TO (Auditor, Direito)"
  , Tuple "tcmbaauditor" "TCM-BA (Auditor)"
  , Tuple "tcmspadministracao" "TCM-SP (Agente de Fiscalização, Administração)"
  , Tuple "tcmspcontabil" "TCM-SP (Agente de Fiscalização, Contábeis)"
  , Tuple "tcmspeconomia" "TCM-SP (Agente de Fiscalização, Economia)"
  , Tuple "tcmspformacao" "TCM-SP (Curso de Formação)"
  , Tuple "tcmspjuridico" "TCM-SP (Agente de Fiscalização, Jurídicas)"
  , Tuple "tcrnauditor" "TCE-RN (Auditor)"
  , Tuple "tcu" "TCU"
  , Tuple "tcuauditor" "TCU (Auditor Federal de Controle Externo)"
  , Tuple "tcuauditorti" "TCU (Auditor, TI)"
  , Tuple "tcuprocurador" "MPTCU (Procurador)"
  , Tuple "telebrasadministrativo" "Telebras (Administrativo)"
  , Tuple "telebrasadministrativo2" "Telebras (Administrativo)"
  , Tuple "telebrasadvogado" "Telebras (Advogado)"
  , Tuple "telebrasadvogado2" "Telebras (Advogado)"
  , Tuple "telebrasaeroespacial" "Telebras (Engenheiro Aeroespacial)"
  , Tuple "telebrasanalista" "Telebras (Analista)"
  , Tuple "telebrasanalista2" "Telebras (Analista)"
  , Tuple "telebrasanalistati" "Telebras (Analista de TI)"
  , Tuple "telebrasassistente2" "Telebras (Assistente)"
  , Tuple "telebrasauditor2" "Telebras (Auditor)"
  , Tuple "telebrascomercial" "Telebras (Comercial)"
  , Tuple "telebrascomercial2" "Telebras (Comercial)"
  , Tuple "telebrascontador" "Telebras (Contador)"
  , Tuple "telebrascontador2" "Telebras (Contador)"
  , Tuple "telebrasengenheirocivil" "Telebras (Engenheiro Civil)"
  , Tuple "telebrasengenheiroredes" "Telebras (Engenheiro de Redes)"
  , Tuple "telebrasengenheirotelecom" "Telebras (Engenheiro de Telecomunicações)"
  , Tuple "telebrasestatistico" "Telebras (Estatístico)"
  , Tuple "telebrasfinancas" "Telebras (Finanças)"
  , Tuple "telebrasfinancas2" "Telebras (Finanças)"
  , Tuple "telebrasmarketing" "Telebras (Marketing)"
  , Tuple "telebraspsicologia" "Telebras (Psicologia)"
  , Tuple "telebrastecnico" "Telebras (Técnico)"
  , Tuple "terezinhapeagenteendemias" "Pref. Terezinha (Agente de Combate às Endemias)"
  , Tuple "terezinhapefisioterapeuta" "Pref. Terezinha (Fisioterapeuta)"
  , Tuple "terezinhapeprofessor" "Pref. Terezinha (Professor do Ensino Fundamental I e Educação Infantil)"
  , Tuple "tjalanalista" "TJ-AL (Analista Judiciário)"
  , Tuple "tjalestatistico" "TJ-AL (Analista, Estatística)"
  , Tuple "tjaloficial" "TJ-AL (Oficial de Justiça)"
  , Tuple "tjaltecnico" "TJ-AL (Técnico Judiciário)"
  , Tuple "tjamadministrador" "TJ-AM (Analista, Administração)"
  , Tuple "tjamadvogado" "TJ-AM (Analista, Direito)"
  , Tuple "tjamanalista" "TJ-AM (Analista Judiciário)"
  , Tuple "tjamassistente" "TJ-AM (Assistente Judiciário)"
  , Tuple "tjamassistentetecnico" "TJ-AM (Assistente Técnico Judiciário)"
  , Tuple "tjamauxiliar" "TJ-AM (Auxiliar Judiciário)"
  , Tuple "tjamcontabilidade" "TJ-AM (Analista, Contabilidade)"
  , Tuple "tjamestatistica" "TJ-AM (Analista, Estatística)"
  , Tuple "tjamjuiz" "TJ-AM (Juiz)"
  , Tuple "tjamoficial" "TJ-AM (Oficial de Justiça)"
  , Tuple "tjamseguranca" "TJ-AM (Segurança do Trabalho)"
  , Tuple "tjapadministrador" "TJ-AP (Analista, Administração)"
  , Tuple "tjapanalista" "TJ-AP (Analista Judiciário)"
  , Tuple "tjapcontador" "TJ-AP (Analista, Contador)"
  , Tuple "tjapcontrole" "TJ-AP (Analista, Controle Interno)"
  , Tuple "tjapestatistico" "TJ-AP (Analista, Estatística)"
  , Tuple "tjapjuiz" "TJ-AP (Juiz)"
  , Tuple "tjapmandados" "TJ-AP (Analista, Execução de Mandados)"
  , Tuple "tjaptecnico" "TJ-AP (Técnico Judiciário)"
  , Tuple "tjbaanalistaadm" "TJ-BA (Analista Administrativo)"
  , Tuple "tjbaanalistaadministracao" "TJ-BA (Analista, Administração)"
  , Tuple "tjbaanalistajud" "TJ-BA (Analista Judiciário)"
  , Tuple "tjbacontador" "TJ-BA (Analista, Contabilidade)"
  , Tuple "tjbaescrevente" "TJ-BA (Técnico, Escrevente)"
  , Tuple "tjbaestatistico" "TJ-BA (Analista, Estatística)"
  , Tuple "tjbajuiz" "TJ-BA (Juiz)"
  , Tuple "tjbatecnicoadm" "TJ-BA (Técnico Administrativo)"
  , Tuple "tjcejuiz" "TJ-CE (Juiz)"
  , Tuple "tjcetecnico" "TJ-CE (Técnico Judiciário)"
  , Tuple "tjcetecnicoadm" "TJ-CE (Técnico Judiciário)"
  , Tuple "tjdft" "TJDFT"
  , Tuple "tjdftadministracao" "TJDFT (Analista, Administração)"
  , Tuple "tjdftcartorios" "TJDFT (Cartórios)"
  , Tuple "tjdftcartoriosremocao" "TJDFT (Cartórios, Remoção)"
  , Tuple "tjdftcontador" "TJDFT (Analista, Contabilidade)"
  , Tuple "tjdftdados" "TJDFT (Analista de Dados)"
  , Tuple "tjdftestatistico" "TJDFT (Analista, Estatística)"
  , Tuple "tjdftjuiz" "TJDFT (Juiz)"
  , Tuple "tjdftjuiz2" "TJDFT (Juiz)"
  , Tuple "tjdftoficial" "TJDFT (Oficial de Justiça)"
  , Tuple "tjdfttecnico" "TJDFT (Técnico Judiciário)"
  , Tuple "tjesadministracao" "TJ-ES (Analista, Administração)"
  , Tuple "tjesadministrativa" "TJ-ES (Analista Administrativo)"
  , Tuple "tjesapoiodireito" "TJ-ES (Analista, Direito)"
  , Tuple "tjescartorios" "TJ-ES (Cartórios, Remoção)"
  , Tuple "tjescartoriosprovimento" "TJ-ES (Cartórios, Provimento)"
  , Tuple "tjescomissario" "TJ-ES (Comissário da Infância)"
  , Tuple "tjescontabilidade" "TJ-ES (Analista, Contabilidade)"
  , Tuple "tjescontador" "TJ-ES (Contador)"
  , Tuple "tjesestatistica" "TJ-ES (Analista, Estatística)"
  , Tuple "tjesexecucaopenal" "TJ-ES (Analista, Execução Penal)"
  , Tuple "tjesjuiz" "TJ-ES (Juiz)"
  , Tuple "tjesletras" "TJ-ES (Analista, Letras)"
  , Tuple "tjestaquigrafia" "TJ-ES (Analista, Taquigrafia)"
  , Tuple "tjgoadministrador" "TJ-GO (Analista, Administração)"
  , Tuple "tjgoanalista" "TJ-GO (Analista Judiciário)"
  , Tuple "tjgoapoio" "TJ-GO (Analista, Apoio Judiciário)"
  , Tuple "tjgocontador" "TJ-GO (Analista, Contador)"
  , Tuple "tjgojuiz" "TJ-GO (Juiz)"
  , Tuple "tjgooficial" "TJ-GO (Oficial de Justiça)"
  , Tuple "tjmajuiz" "TJ-MA (Juiz)"
  , Tuple "tjmsanalista" "TJ-MS (Analista Judiciário)"
  , Tuple "tjmsanalistameio" "TJ-MS (Analista, Área Meio)"
  , Tuple "tjmscartorios" "TJ-MS (Cartórios, Provimento)"
  , Tuple "tjmscartoriosremocao" "TJ-MS (Cartórios, Remoção)"
  , Tuple "tjmscontador" "TJ-MS (Analista Contábil)"
  , Tuple "tjmsestatistico" "TJ-MS (Estatístico)"
  , Tuple "tjmsjuiz" "TJ-MS (Juiz)"
  , Tuple "tjmtadministracao" "TJ-MT (Analista, Administração)"
  , Tuple "tjmtanalista" "TJ-MT (Analista Judiciário)"
  , Tuple "tjmtcartorios" "TJ-MT (Cartórios, Provimento)"
  , Tuple "tjmtcartoriosremocao" "TJ-MT (Cartórios, Remoção)"
  , Tuple "tjmtcontador" "TJ-MT (Analista, Contábeis)"
  , Tuple "tjmtjuiz" "TJ-MT (Juiz)"
  , Tuple "tjmtoficial" "TJ-MT (Oficial de Justiça)"
  , Tuple "tjmttecnico" "TJ-MT (Técnico Judiciário)"
  , Tuple "tjpaadministracao" "TJ-PA (Analista, Administração)"
  , Tuple "tjpaadministrativa" "TJ-PA (Analista Administrativo)"
  , Tuple "tjpaadministrativo" "TJ-PA (Analista Administrativo)"
  , Tuple "tjpaanalistasistemas" "TJ-PA (Analista, Sistemas)"
  , Tuple "tjpaauxiliar" "TJ-PA (Auxiliar Judiciário)"
  , Tuple "tjpacontabeis" "TJ-PA (Analista, Contábeis)"
  , Tuple "tjpacontador" "TJ-PA (Analista, Contábeis)"
  , Tuple "tjpaestatistica" "TJ-PA (Analista, Estatística)"
  , Tuple "tjpaestatistico" "TJ-PA (Analista, Estatística)"
  , Tuple "tjpafiscal" "TJ-PA (Fiscal de Arrecadação)"
  , Tuple "tjpajuiz" "TJ-PA (Juiz)"
  , Tuple "tjpaoficialjustica" "TJ-PA (Oficial de Justiça)"
  , Tuple "tjpaprogramador" "TJ-PA (Programador)"
  , Tuple "tjpbjuiz" "TJ-PB (Juiz)"
  , Tuple "tjpecartorios" "TJ-PE (Cartórios)"
  , Tuple "tjpecartoriosremocao" "TJ-PE (Cartórios, Remoção)"
  , Tuple "tjpejuiz" "TJ-PE (Juiz)"
  , Tuple "tjpiadministrativo" "TJ-PI (Analista Administrativo)"
  , Tuple "tjpiauditor" "TJ-PI (Auditor)"
  , Tuple "tjpicontador" "TJ-PI (Contador)"
  , Tuple "tjpiescrivao" "TJ-PI (Escrivão Judicial)"
  , Tuple "tjpijudicial" "TJ-PI (Analista Judicial)"
  , Tuple "tjpioficial" "TJ-PI (Oficial de Justiça)"
  , Tuple "tjprjuiz" "TJ-PR (Juiz)"
  , Tuple "tjrjanalista" "TJ-RJ (Analista Judiciário)"
  , Tuple "tjrjassistente" "TJ-RJ (Analista, Serviço Social)"
  , Tuple "tjrjcomissario" "TJ-RJ (Comissário de Justiça)"
  , Tuple "tjrjcontador" "TJ-RJ (Analista, Contador)"
  , Tuple "tjrjoficial" "TJ-RJ (Oficial de Justiça)"
  , Tuple "tjrjtecnico" "TJ-RJ (Técnico Judiciário)"
  , Tuple "tjrnanalista" "TJ-RN (Analista Judiciário)"
  , Tuple "tjrncontador" "TJ-RN (Analista, Contabilidade)"
  , Tuple "tjrnoficial" "TJ-RN (Oficial de Justiça)"
  , Tuple "tjrntecnico" "TJ-RN (Técnico Judiciário)"
  , Tuple "tjroadministrador" "TJ-RO (Analista, Administração)"
  , Tuple "tjrocartorios" "TJ-RO (Cartórios, Provimento)"
  , Tuple "tjrocartoriosremocao" "TJ-RO (Cartórios, Remoção)"
  , Tuple "tjrocontador" "TJ-RO (Analista, Contador)"
  , Tuple "tjroeconomista" "TJ-RO (Analista, Economia)"
  , Tuple "tjroestatistico" "TJ-RO (Analista, Estatística)"
  , Tuple "tjrooficial" "TJ-RO (Oficial de Justiça)"
  , Tuple "tjrotecnico" "TJ-RO (Técnico Judiciário)"
  , Tuple "tjrradvogado" "TJ-RR (Analista, Direito)"
  , Tuple "tjrranalista" "TJ-RR (Analista, Apoio à Gestão)"
  , Tuple "tjrrcartorios" "TJ-RR (Cartórios, Provimento)"
  , Tuple "tjrrcartoriosremocao" "TJ-RR (Cartórios, Remoção)"
  , Tuple "tjrrcontador" "TJ-RR (Analista, Contabilidade)"
  , Tuple "tjrrestatistico" "TJ-RR (Analista, Estatística)"
  , Tuple "tjrrtecnico" "TJ-RR (Técnico Judiciário)"
  , Tuple "tjrsanalista" "TJ-RS (Analista Administrativo)"
  , Tuple "tjrsanalistajud" "TJ-RS (Analista Judiciário)"
  , Tuple "tjrsassistentesocial" "TJ-RS (Analista Judiciário, Serviço Social)"
  , Tuple "tjrsoficial" "TJ-RS (Oficial de Justiça)"
  , Tuple "tjrstecnico" "TJ-RS (Técnico Judiciário)"
  , Tuple "tjscanalista" "TJ-SC (Analista Administrativo)"
  , Tuple "tjscanalistaadm" "TJ-SC (Analista Administrativo)"
  , Tuple "tjscanalistajuridico" "TJ-SC (Analista Jurídico)"
  , Tuple "tjsccartorios" "TJ-SC (Cartórios)"
  , Tuple "tjsccartoriosremocao" "TJ-SC (Cartórios, Remoção)"
  , Tuple "tjscjuiz" "TJ-SC (Juiz)"
  , Tuple "tjscjuiz2" "TJ-SC (Juiz, 2024)"
  , Tuple "tjscoficial" "TJ-SC (Oficial de Justiça)"
  , Tuple "tjscoficialinfancia" "TJ-SC (Oficial da Infância e Juventude)"
  , Tuple "tjsctecnico" "TJ-SC (Técnico Judiciário)"
  , Tuple "tjseanalista" "TJ-SE (Analista Judiciário)"
  , Tuple "tjsecartorios" "TJ-SE (Cartórios, Provimento)"
  , Tuple "tjsecartoriosremocao" "TJ-SE (Cartórios, Remoção)"
  , Tuple "tjseestatistico" "TJ-SE (Analista, Estatística)"
  , Tuple "tjsejuiz" "TJ-SE (Juiz)"
  , Tuple "tjsetecnico" "TJ-SE (Técnico Judiciário)"
  , Tuple "tjtocontador" "TJ-TO (Contador)"
  , Tuple "tjtoinformatica" "TJ-TO (Técnico, Informática)"
  , Tuple "tjtojuiz" "TJ-TO (Juiz)"
  , Tuple "tjtotecnico" "TJ-TO (Técnico Judiciário)"
  , Tuple "tramandairsassistente" "Pref. Tramandaí (Assistente Administrativo)"
  , Tuple "tramandairsauxiliar" "Pref. Tramandaí (Auxiliar Administrativo)"
  , Tuple "tramandairscontador" "Pref. Tramandaí (Contador)"
  , Tuple "tramandairsguarda" "Pref. Tramandaí (Guarda Municipal)"
  , Tuple "tramandairsoficial" "Pref. Tramandaí (Oficial Administrativo)"
  , Tuple "tramandairspatrimonio" "Pref. Tramandaí (Oficial de Patrimônio)"
  , Tuple "tramandairsprocurador" "Pref. Tramandaí (Procurador Jurídico)"
  , Tuple "tramandairsprofessor" "Pref. Tramandaí (Professor de Séries Iniciais)"
  , Tuple "tramandairssecretario" "Pref. Tramandaí (Secretário de Escola)"
  , Tuple "tramandairstesoureiro" "Pref. Tramandaí (Tesoureiro)"
  , Tuple "tramandairstributos" "Pref. Tramandaí (Fiscal de Tributos)"
  , Tuple "transpetroadministrador" "Transpetro (Administração)"
  , Tuple "transpetroadvogado" "Transpetro (Advocacia)"
  , Tuple "transpetroanalistasap" "Transpetro (Análise de Sistemas SAP)"
  , Tuple "transpetroauxiliar" "Transpetro (Auxiliar de Saúde)"
  , Tuple "transpetrocomercial" "Transpetro (Comércio e Suprimentos)"
  , Tuple "transpetrocontador" "Transpetro (Contabilidade)"
  , Tuple "transpetrooficial" "Transpetro (Segundo Oficial)"
  , Tuple "transpetroproducao" "Transpetro (Engenharia de Produção)"
  , Tuple "transpetrotecnico" "Transpetro (Nível Médio)"
  , Tuple "trebaadministrativo" "TRE-BA (Analista Administrativo)"
  , Tuple "trebacontador" "TRE-BA (Analista, Contabilidade)"
  , Tuple "trebaseguranca" "TRE-BA (Técnico, Segurança)"
  , Tuple "trebatecnico" "TRE-BA (Técnico Judiciário)"
  , Tuple "trebatecnicocontabil" "TRE-BA (Técnico, Contabilidade)"
  , Tuple "trepeadministrativo" "TRE-PE (Analista Administrativo)"
  , Tuple "trepeanalista" "TRE-PE (Analista Judiciário)"
  , Tuple "trepeanalistasistemas" "TRE-PE (Analista Judiciário, Análise de Sistemas)"
  , Tuple "trepecontabilidade" "TRE-PE (Analista, Contabilidade)"
  , Tuple "trepetecnico" "TRE-PE (Técnico)"
  , Tuple "trespalmeirasrsagente" "Pref. Três Palmeiras (Agente Administrativo)"
  , Tuple "trespalmeirasrsassist" "Pref. Três Palmeiras (Assistente Social)"
  , Tuple "trespalmeirasrseletric" "Pref. Três Palmeiras (Eletricista)"
  , Tuple "tretoadministrativo" "TRE-TO (Analista Administrativo)"
  , Tuple "tretocontador" "TRE-TO (Analista, Contabilidade)"
  , Tuple "tretotecnico" "TRE-TO (Técnico Judiciário)"
  , Tuple "trf1administrativo" "TRF-1 (Analista Administrativo)"
  , Tuple "trf1agente" "TRF-1 (Agente de Polícia Judicial)"
  , Tuple "trf1contador" "TRF-1 (Analista, Contabilidade)"
  , Tuple "trf1dados" "TRF-1 (Analista, Dados)"
  , Tuple "trf1inspetor" "TRF-1 (Inspetor de Polícia Judicial)"
  , Tuple "trf1judiciaria" "TRF-1 (Analista Judiciário)"
  , Tuple "trf1juiz" "TRF-1 (Juiz Federal)"
  , Tuple "trf1juiz2" "TRF-1 (Juiz Federal)"
  , Tuple "trf1oficial" "TRF-1 (Oficial de Justiça)"
  , Tuple "trf1seguranca" "TRF-1 (Técnico, Segurança)"
  , Tuple "trf1tecnico" "TRF-1 (Técnico Judiciário)"
  , Tuple "trf1tecnicocontabil" "TRF-1 (Técnico, Contabilidade)"
  , Tuple "trf2juiz" "TRF-2 (Juiz Federal)"
  , Tuple "trf3juiz" "TRF-3 (Juiz Federal)"
  , Tuple "trf5juiz" "TRF5 (Juiz)"
  , Tuple "trf6analista" "TRF6 (Analista Administrativo)"
  , Tuple "trf6contador" "TRF6 (Analista, Contabilidade)"
  , Tuple "trf6dados" "TRF6 (Analista Judiciário, Análise de Dados)"
  , Tuple "trf6estatistico" "TRF6 (Analista, Estatística)"
  , Tuple "trf6governancati" "TRF6 (Analista Judiciário, Governança e Gestão de TI)"
  , Tuple "trf6informacao" "TRF6 (Analista Judiciário, Tecnologia da Informação)"
  , Tuple "trf6judiciaria" "TRF6 (Analista Judiciário)"
  , Tuple "trf6juiz" "TRF-6 (Juiz Federal)"
  , Tuple "trf6medico" "TRF6 (Analista, Medicina)"
  , Tuple "trf6policiajudicial" "TRF6 (Agente de Polícia Judicial)"
  , Tuple "trf6psicologia" "TRF6 (Analista Judiciário, Psicologia)"
  , Tuple "trf6suporte" "TRF6 (Técnico Judiciário, Suporte Técnico)"
  , Tuple "trf6tecnico" "TRF6 (Técnico Administrativo)"
  , Tuple "trf6tecnicocontabil" "TRF6 (Técnico, Contabilidade)"
  , Tuple "trt10contador" "TRT-10 (Analista, Contabilidade)"
  , Tuple "trt10estatistico" "TRT-10 (Analista, Estatística)"
  , Tuple "trt10policia" "TRT-10 (Polícia Judicial)"
  , Tuple "trt10tecnico" "TRT-10 (Técnico Judiciário)"
  , Tuple "trt10ti" "TRT-10 (Analista, TI)"
  , Tuple "trt13analistaadm" "TRT-13 (Analista Administrativo)"
  , Tuple "trt13contador" "TRT-13 (Analista, Contador)"
  , Tuple "trt13estatistico" "TRT-13 (Analista, Estatística)"
  , Tuple "trt13oficial" "TRT-13 (Oficial de Justiça)"
  , Tuple "trt13policial" "TRT-13 (Polícia Judicial)"
  , Tuple "trt13tecnico" "TRT-13 (Técnico Judiciário)"
  , Tuple "trt16analista" "TRT-16 (Analista Administrativo)"
  , Tuple "trt16contador" "TRT-16 (Analista, Contabilidade)"
  , Tuple "trt16estatistico" "TRT-16 (Analista, Estatística)"
  , Tuple "trt16oficial" "TRT-16 (Oficial de Justiça)"
  , Tuple "trt16tecnico" "TRT-16 (Técnico Judiciário)"
  , Tuple "trt24administrativo" "TRT-24 (Analista Administrativo)"
  , Tuple "trt24analista" "TRT-24 (Analista Judiciário)"
  , Tuple "trt24contabilidade" "TRT-24 (Analista, Contabilidade)"
  , Tuple "trt24estatistica" "TRT-24 (Analista, Estatística)"
  , Tuple "trt24oficial" "TRT-24 (Oficial de Justiça)"
  , Tuple "trt24tecnico" "TRT-24 (Técnico Judiciário)"
  , Tuple "trt7administrativo" "TRT-7 (Analista Administrativo)"
  , Tuple "trt7apoio" "TRT-7 (Analista, Apoio Especializado)"
  , Tuple "trt7contador" "TRT-7 (Analista, Contabilidade)"
  , Tuple "trt7tecnico" "TRT-7 (Técnico Judiciário)"
  , Tuple "trt7tecnicoti" "TRT-7 (Técnico, TI)"
  , Tuple "trt8administrativo" "TRT-8 (Analista Administrativo)"
  , Tuple "trt8contador" "TRT-8 (Analista, Contabilidade)"
  , Tuple "trt8estatistico" "TRT-8 (Analista, Estatística)"
  , Tuple "trt8oficial" "TRT-8 (Oficial de Justiça)"
  , Tuple "trtscadministrativo" "TRT-12 (Analista Administrativo)"
  , Tuple "trtscanalista" "TRT-12 (Analista Judiciário)"
  , Tuple "trtscoficial" "TRT-12 (Oficial de Justiça)"
  , Tuple "trtsctecnico" "TRT-12 (Técnico Judiciário)"
  , Tuple "tstanalista" "TST (Analista)"
  , Tuple "tsttecnico" "TST (Técnico)"
  , Tuple "tunasrsagenteadm" "Pref. Tunas (Agente Administrativo)"
  , Tuple "tunasrsagentecamara" "Pref. Tunas (Agente Administrativo da Câmara)"
  , Tuple "tunasrscontabil" "Pref. Tunas (Técnico Contábil)"
  , Tuple "tunasrsfarmaceutico" "Pref. Tunas (Farmacêutico)"
  , Tuple "tunasrsmotorista" "Pref. Tunas (Motorista)"
  , Tuple "tupandirsagenteadm" "Pref. Tupandi (Agente Administrativo)"
  , Tuple "tupandirsfiscal" "Pref. Tupandi (Fiscal)"
  , Tuple "tupandirsmotorista" "Pref. Tupandi (Motorista)"
  , Tuple "tupandirsservente" "Pref. Tupandi (Servente)"
  , Tuple "tuparendirsatendente" "Pref. Tuparendi (Atendente de Farmácia)"
  , Tuple "tuparendirscontador" "Pref. Tuparendi (Contador)"
  , Tuple "tuparendirscontrole" "Pref. Tuparendi (Agente de Controle Interno)"
  , Tuple "tuparendirsfiscal" "Pref. Tuparendi (Agente de Fiscalização)"
  , Tuple "tuparendirsobras" "Pref. Tuparendi (Agente de Obras e Serviços Públicos)"
  , Tuple "tuparendirsprocurador" "Pref. Tuparendi (Procurador Jurídico)"
  , Tuple "tuparetamapeauxiliaradm" "Pref. Tuparetama (Auxiliar Administrativo)"
  , Tuple "tuparetamapeprofessor" "Pref. Tuparetama (Professor de Educação Infantil)"
  , Tuple "tuparetamapepsicologo" "Pref. Tuparetama (Psicólogo)"
  , Tuple "udescadministrador" "UDESC (Administrador)"
  , Tuple "udescassistente" "UDESC (Assistente Administrativo)"
  , Tuple "udescpedagogo" "UDESC (Pedagogo)"
  , Tuple "udescsegurancatrabalho" "UDESC (Técnico em Segurança do Trabalho)"
  , Tuple "udesctecnicoeducacao" "UDESC (Técnico em Educação)"
  , Tuple "uergsagenteadm" "UERGS (Agente Administrativo)"
  , Tuple "uergsbibliotecario" "UERGS (Analista, Bibliotecário)"
  , Tuple "ufcspaassistente" "UFCSPA (Assistente em Administração)"
  , Tuple "ufcspacontador" "UFCSPA (Contador)"
  , Tuple "ufcspatecnicocontabil" "UFCSPA (Técnico em Contabilidade)"
  , Tuple "ufrgsarquivista" "UFRGS (Arquivista)"
  , Tuple "ufrgsassistente" "UFRGS (Assistente em Administração)"
  , Tuple "ufrgscontador" "UFRGS (Contador)"
  , Tuple "ufrgsestatistico" "UFRGS (Estatístico)"
  , Tuple "ufrgstecnicocontabil" "UFRGS (Técnico em Contabilidade)"
  , Tuple "unealassistenciasocial" "UNEAL (Analista, Assistência Social)"
  , Tuple "unealassuntoseducacionais" "UNEAL (Analista, Técnico em Assuntos Educacionais)"
  , Tuple "unealcontabil" "UNEAL (Analista, Ciências Contábeis)"
  , Tuple "unealdireito" "UNEAL (Analista, Direito)"
  , Tuple "unealgestao" "UNEAL (Gestor, Gestão)"
  , Tuple "unealinovacao" "UNEAL (Analista, Desenvolvimento e Inovação)"
  , Tuple "unealplanejamento" "UNEAL (Gestor, Planejamento)"
  , Tuple "unealpsicologia" "UNEAL (Analista, Psicologia)"
  , Tuple "unealsecretariado" "UNEAL (Analista, Secretariado)"
  , Tuple "unematadministrador" "UNEMAT (Administrador)"
  , Tuple "unematadvogado" "UNEMAT (Advogado)"
  , Tuple "unematcontador" "UNEMAT (Contador)"
  , Tuple "unemattecnico" "UNEMAT (Técnico Administrativo)"
  , Tuple "univespadvogado" "UNIVESP (Advogado)"
  , Tuple "univespdesigner" "UNIVESP (Designer Gráfico e de Interface)"
  , Tuple "univesptecnicoinformatica" "UNIVESP (Técnico em Suporte de Microinformática)"
  , Tuple "vacariarsadvogado" "Pref. Vacaria (Advogado da Assistência Judiciária Gratuita)"
  , Tuple "vacariarsagenteadm" "Pref. Vacaria (Agente Administrativo)"
  , Tuple "vacariarsauxiliar" "Pref. Vacaria (Auxiliar de Serviços)"
  , Tuple "vacariarsauxiliaradm" "Pref. Vacaria (Agente Administrativo Auxiliar)"
  , Tuple "vacariarscarpinteiro" "Pref. Vacaria (Carpinteiro)"
  , Tuple "vacariarscontador" "Pref. Vacaria (Contador)"
  , Tuple "vacariarscontrolador" "Pref. Vacaria (Controlador Interno)"
  , Tuple "vacariarslicitacoes" "Pref. Vacaria (Agente de Licitações e Pregoeiro)"
  , Tuple "vacariarsmerendeira" "Pref. Vacaria (Merendeira)"
  , Tuple "vacariarsmotorista" "Pref. Vacaria (Motorista)"
  , Tuple "vacariarsoperador" "Pref. Vacaria (Operador de Máquinas)"
  , Tuple "vacariarsprocurador" "Pref. Vacaria (Procurador do Município)"
  , Tuple "vacariarstecnicocontabil" "Pref. Vacaria (Técnico em Contabilidade)"
  , Tuple "valinhosspguardacivilmunicipal" "Pref. Valinhos (Guarda Civil Municipal)"
  , Tuple "varginhamgadministrador" "Pref. Varginha (Administrador)"
  , Tuple "varginhamgagentefiscal" "Pref. Varginha (Agente Fiscal)"
  , Tuple "varginhamgarquiteto" "Pref. Varginha (Arquiteto)"
  , Tuple "varginhamgauditorfiscal" "Pref. Varginha (Auditor Fiscal Tributário)"
  , Tuple "varginhamgauxiliarcreche" "Pref. Varginha (Auxiliar de Creche)"
  , Tuple "varginhamgauxiliardentista" "Pref. Varginha (Auxiliar de Dentista)"
  , Tuple "varginhamgcontador" "Pref. Varginha (Contador)"
  , Tuple "varginhamgeconomista" "Pref. Varginha (Economista)"
  , Tuple "varginhamgmotorista" "Pref. Varginha (Motorista)"
  , Tuple "varginhamgoficialadministracao" "Pref. Varginha (Oficial de Administração)"
  , Tuple "varginhamgoperadorveiculos" "Pref. Varginha (Operador de Veículos Pesados)"
  , Tuple "varginhamgtecnicolaboratorio" "Pref. Varginha (Técnico em Laboratório)"
  , Tuple "varginhamgtratorista" "Pref. Varginha (Tratorista)"
  , Tuple "varzeagrandemtguarda" "Pref. Várzea Grande (Guarda Municipal)"
  , Tuple "venancioairesrsjuridico" "Pref. Venâncio Aires (Assistente Jurídico)"
  , Tuple "venancioairesrsproc" "Pref. Venâncio Aires (Procurador Jurídico)"
  , Tuple "venancioairesrsrh" "Pref. Venâncio Aires (Analista de Recursos Humanos)"
  , Tuple "venancioairesrstecnico" "Pref. Venâncio Aires (Técnico Administrativo)"
  , Tuple "viamaorsadvogado" "Pref. Viamão (Advogado)"
  , Tuple "viamaorsatuario" "IPREV Viamão (Atuário)"
  , Tuple "viamaorsauxiliar" "Pref. Viamão (Auxiliar Administrativo)"
  , Tuple "viamaorscontador" "Pref. Viamão (Contador)"
  , Tuple "viamaorseptvadvogado" "EPTV Viamão (Advogado)"
  , Tuple "viamaorseptvcontador" "EPTV Viamão (Contador)"
  , Tuple "viamaorsfiscalsaude" "Pref. Viamão (Fiscal da Área da Saúde)"
  , Tuple "viamaorsfiscaltributario" "Pref. Viamão (Fiscal Tributário)"
  , Tuple "viamaorsguarda" "Pref. Viamão (Guarda Municipal)"
  , Tuple "viamaorsinfraestrutura" "Pref. Viamão (Auxiliar de Infraestrutura)"
  , Tuple "viamaorslicitacoes" "Pref. Viamão (Analista de Licitações)"
  , Tuple "vilavelhaesagentefarmacia" "Pref. Vila Velha (Agente de Farmácia)"
  , Tuple "vilavelhaesassistenteadm" "Pref. Vila Velha (Assistente Público Administrativo)"
  , Tuple "vilavelhaesdentista" "Pref. Vila Velha (Cirurgião Dentista)"
  , Tuple "vilavelhaesdesenvolvimento" "Pref. Vila Velha (Analista de Desenvolvimento)"
  , Tuple "vilavelhaesgestaoadm" "Pref. Vila Velha (Analista Público de Gestão, Administração)"
  , Tuple "vilavelhaesgestaodireito" "Pref. Vila Velha (Analista Público de Gestão, Direito)"
  , Tuple "vilavelhaesgestaoeconomia" "Pref. Vila Velha (Analista Público de Gestão, Economista)"
  , Tuple "vilavelhaesgestaoestat" "Pref. Vila Velha (Analista Público de Gestão, Estatístico)"
  , Tuple "vilavelhaesprofessorartes" "Pref. Vila Velha (Professor de Artes)"
  , Tuple "vilavelhaesprofessorseries" "Pref. Vila Velha (Professor de Séries Iniciais)"
  , Tuple "vilavelhaessuporte" "Pref. Vila Velha (Analista de Suporte)"
  , Tuple "vilavelhaestecinformatica" "Pref. Vila Velha (Técnico de Informática)"
  , Tuple "vilhenaroadministrador" "Pref. Vilhena (Administrador de Empresas)"
  , Tuple "vilhenaroadvogado" "Pref. Vilhena (Advogado)"
  , Tuple "vilhenaroagenteadm" "Pref. Vilhena (Agente Administrativo)"
  , Tuple "vilhenaroanalistasistemas" "Pref. Vilhena (Analista de Sistemas)"
  , Tuple "vilhenaroauxiliaradm" "Pref. Vilhena (Auxiliar Administrativo)"
  , Tuple "vilhenaroauxmecanico" "Pref. Vilhena (Auxiliar de Mecânico)"
  , Tuple "vilhenarocontador" "Pref. Vilhena (Contador)"
  , Tuple "vilhenarofiscalitbi" "Pref. Vilhena (Fiscal de ITBI)"
  , Tuple "vilhenarofiscaltributario" "Pref. Vilhena (Fiscal Tributário)"
  , Tuple "vilhenaroprofhistoria" "Pref. Vilhena (Professor Nível III, História)"
  , Tuple "vilhenarotecinformatica" "Pref. Vilhena (Técnico em Informática)"
  , Tuple "vinhedospauxadm" "Pref. Vinhedo (Auxiliar Administrativo)"
  , Tuple "vinhedospcontador" "Pref. Vinhedo (Contador)"
  , Tuple "vinhedospcoveiro" "Pref. Vinhedo (Coveiro)"
  , Tuple "vinhedospeducadorsocial" "Pref. Vinhedo (Educador Social)"
  , Tuple "vinhedospenfermeiro" "Pref. Vinhedo (Enfermeiro de Nível Universitário)"
  , Tuple "vinhedospescriturario" "Pref. Vinhedo (Escriturário)"
  , Tuple "vinhedospfiscaltributos" "Pref. Vinhedo (Fiscal de Tributos)"
  , Tuple "vinhedospmotorista" "Pref. Vinhedo (Motorista de Veículo de Passageiro)"
  , Tuple "vinhedosprecepcionista" "Pref. Vinhedo (Recepcionista)"
  , Tuple "vinhedosptrabalhadorbracal" "Pref. Vinhedo (Trabalhador Braçal)"
  , Tuple "vistagaucharsagente" "Pref. Vista Gaúcha (Agente Administrativo)"
  , Tuple "vistagaucharscontador" "Pref. Vista Gaúcha (Contador)"
  , Tuple "vistagaucharsoficial" "Pref. Vista Gaúcha (Oficial Administrativo)"
  , Tuple "vistagaucharsservente" "Pref. Vista Gaúcha (Servente)"
  , Tuple "vitoriaanalista" "Pref. Vitória (Analista, Administrador)"
  , Tuple "vitoriaauditor" "Pref. Vitória (Auditor de Controle Interno)"
  , Tuple "vitoriaauditorcontabil" "Pref. Vitória (Auditor, Contábeis)"
  , Tuple "vitoriaauditorjuridico" "Pref. Vitória (Auditor, Jurídicas)"
  , Tuple "vitoriacontador" "Pref. Vitória (Analista, Contador)"
  , Tuple "vitoriaescoordenador" "Pref. Vitória (Coordenador de Turno)"
  , Tuple "vitoriaespedagogico" "Pref. Vitória (Professor PEB IV, Função Pedagógica)"
  , Tuple "vitoriaesprofessor1" "Pref. Vitória (Professor PEB I)"
  , Tuple "vitoriaesprofessor2" "Pref. Vitória (Professor PEB II)"
  , Tuple "vitoriaesprofessorportugues" "Pref. Vitória (Professor de Língua Portuguesa)"
  , Tuple "vitoriaestatistico" "Pref. Vitória (Analista, Estatístico)"
  , Tuple "vitoriaguarda" "Pref. Vitória (Guarda Municipal)"
  , Tuple "vitoriaprocurador" "Pref. Vitória (Procurador)"
  , Tuple "vitoriaprofessor" "Pref. Vitória (Professor, Português)"
  , Tuple "xangrilarsassistente" "Pref. Xangri-lá (Assistente Administrativo)"
  , Tuple "xangrilarscadastro" "Pref. Xangri-lá (Agente de Cadastro Imobiliário)"
  , Tuple "xangrilarscontabil" "Pref. Xangri-lá (Técnico em Contabilidade II)"
  , Tuple "xangrilarscontador" "Pref. Xangri-lá (Contador)"
  , Tuple "xangrilarsprofessor" "Pref. Xangri-lá (Professor de Anos Iniciais)"
  , Tuple "xangrilarstributario" "Pref. Xangri-lá (Fiscal Tributário)"
  ]

avancaYears :: Map String (Array Int)
avancaYears = Map.fromFoldable
  [ Tuple "aracariguamaspguardacivil" [ 2024 ]
  , Tuple "cabreuvaspassistentedesenv" [ 2026 ]
  , Tuple "cabreuvaspassistentesocial" [ 2026 ]
  , Tuple "cerquilhospagenteendemias" [ 2025 ]
  , Tuple "cerquilhospagenteescolar" [ 2025 ]
  , Tuple "cerquilhospagenteoperacional" [ 2025 ]
  , Tuple "cerquilhospalmoxarife" [ 2025 ]
  , Tuple "cerquilhospauxiliarescritorio" [ 2025 ]
  , Tuple "cerquilhospauxiliarlimpeza" [ 2025 ]
  , Tuple "cerquilhospcontador" [ 2025 ]
  , Tuple "cerquilhospcozinheira" [ 2025 ]
  , Tuple "cerquilhospeletricistaautos" [ 2025 ]
  , Tuple "cerquilhospfiscalobrasposturas" [ 2025 ]
  , Tuple "cerquilhospfiscalrendas" [ 2025 ]
  , Tuple "cerquilhospguardacivil" [ 2025 ]
  , Tuple "cerquilhosplavador" [ 2025 ]
  , Tuple "cerquilhospmerendeiraservente" [ 2025 ]
  , Tuple "cerquilhospmotoristapesados" [ 2025 ]
  , Tuple "cerquilhospoperarioservgerais" [ 2025 ]
  , Tuple "cerquilhosppebinfantil" [ 2025 ]
  , Tuple "cerquilhosppebpreescola" [ 2025 ]
  , Tuple "cerquilhospprocuradorjur" [ 2025 ]
  , Tuple "cerquilhosptesoureiro" [ 2025 ]
  , Tuple "cmfmoratospagentemanutencao" [ 2026 ]
  , Tuple "cmfmoratospassessorcomsocial" [ 2026 ]
  , Tuple "cmfmoratospcontroladorinterno" [ 2026 ]
  , Tuple "cmfmoratospoficialadm" [ 2026 ]
  , Tuple "cmfmoratospoficialestoque" [ 2026 ]
  , Tuple "cmfmoratosptecnicoinformatica" [ 2026 ]
  , Tuple "cmfmoratosptecnicolegislativo" [ 2026 ]
  , Tuple "cmsorocabaspanalistaorcamento" [ 2022 ]
  , Tuple "cmsorocabaspanalistarh" [ 2022 ]
  , Tuple "cmsorocabaspcontadorii" [ 2022 ]
  , Tuple "cmsorocabaspoficialcomunicacao" [ 2022 ]
  , Tuple "cmsorocabaspoficiallegislativo" [ 2022 ]
  , Tuple "cmsorocabaspportaria" [ 2022 ]
  , Tuple "cmsorocabaspprocuradorleg" [ 2022 ]
  , Tuple "cmsorocabaspprodutorconteudo" [ 2022 ]
  , Tuple "conchasspguardamunicipal" [ 2023 ]
  , Tuple "gmamericanaspencarregadoalmox" [ 2026 ]
  , Tuple "gmamericanaspencarregadopessoal" [ 2026 ]
  , Tuple "gmamericanaspteccontabilidade" [ 2026 ]
  , Tuple "gmamericanasptecseguranca" [ 2026 ]
  , Tuple "potimspagenteadministrativo" [ 2026 ]
  , Tuple "potimspagentefiscaltransito" [ 2026 ]
  , Tuple "potimspagenteoperacional" [ 2026 ]
  , Tuple "potimspanalistaorcamento" [ 2026 ]
  , Tuple "potimspassistentesocial" [ 2026 ]
  , Tuple "potimspcozinheiro" [ 2026 ]
  , Tuple "potimspoperadormaquinas" [ 2026 ]
  , Tuple "potimspprocuradorjur" [ 2026 ]
  , Tuple "sesspmedicograu" [ 2026 ]
  , Tuple "taubatespguardacivilmunicipal" [ 2024 ]
  , Tuple "valinhosspguardacivilmunicipal" [ 2024 ]
  , Tuple "varginhamgadministrador" [ 2025 ]
  , Tuple "varginhamgagentefiscal" [ 2025 ]
  , Tuple "varginhamgarquiteto" [ 2025 ]
  , Tuple "varginhamgauditorfiscal" [ 2025 ]
  , Tuple "varginhamgauxiliarcreche" [ 2025 ]
  , Tuple "varginhamgauxiliardentista" [ 2025 ]
  , Tuple "varginhamgcontador" [ 2025 ]
  , Tuple "varginhamgeconomista" [ 2025 ]
  , Tuple "varginhamgmotorista" [ 2025 ]
  , Tuple "varginhamgoficialadministracao" [ 2025 ]
  , Tuple "varginhamgoperadorveiculos" [ 2025 ]
  , Tuple "varginhamgtecnicolaboratorio" [ 2025 ]
  , Tuple "varginhamgtratorista" [ 2025 ]
  , Tuple "vinhedospauxadm" [ 2026 ]
  , Tuple "vinhedospcontador" [ 2026 ]
  , Tuple "vinhedospcoveiro" [ 2026 ]
  , Tuple "vinhedospeducadorsocial" [ 2025 ]
  , Tuple "vinhedospenfermeiro" [ 2026 ]
  , Tuple "vinhedospescriturario" [ 2026 ]
  , Tuple "vinhedospfiscaltributos" [ 2026 ]
  , Tuple "vinhedospmotorista" [ 2025 ]
  , Tuple "vinhedosprecepcionista" [ 2026 ]
  , Tuple "vinhedosptrabalhadorbracal" [ 2026 ]
  ]

cesgranrioYears :: Map String (Array Int)
cesgranrioYears = Map.fromFoldable
  [ Tuple "agerioadvogado" [ 2023 ]
  , Tuple "ageriocontador" [ 2023 ]
  , Tuple "ageriofinancas" [ 2023 ]
  , Tuple "ageriogestao" [ 2023 ]
  , Tuple "ageriotecnico" [ 2023 ]
  , Tuple "banesetecnicoti" [ 2025 ]
  , Tuple "basatecnicocientifico" [ 2024 ]
  , Tuple "bndesadministrador" [ 2024 ]
  , Tuple "bndesadvogado" [ 2024 ]
  , Tuple "bndescienciadados" [ 2024 ]
  , Tuple "bndescontador" [ 2024 ]
  , Tuple "bndeseconomista" [ 2024 ]
  , Tuple "caixaadvogado" [ 2012 ]
  , Tuple "caixaarquiteto" [ 2026 ]
  , Tuple "casadamoedadesigner" [ 2024 ]
  , Tuple "casadamoedatecnico" [ 2024 ]
  , Tuple "eletronuclearadministrador" [ 2022 ]
  , Tuple "eletronuclearadvogado" [ 2022 ]
  , Tuple "eletronuclearauditor" [ 2022 ]
  , Tuple "eletronuclearcontador" [ 2022 ]
  , Tuple "eletronucleareconomista" [ 2022 ]
  , Tuple "eletronuclearproducao" [ 2022 ]
  , Tuple "eletronucleartecnico" [ 2022 ]
  , Tuple "ipeaavaliacao" [ 2024 ]
  , Tuple "ipeacienciadados" [ 2024 ]
  , Tuple "ipeadesenvolvimento" [ 2024 ]
  , Tuple "ipeaeditorial" [ 2024 ]
  , Tuple "ipeageral" [ 2024 ]
  , Tuple "ipeagestao" [ 2024 ]
  , Tuple "ipeasociedade" [ 2024 ]
  , Tuple "transpetroadministrador" [ 2023 ]
  , Tuple "transpetroadvogado" [ 2023 ]
  , Tuple "transpetroanalistasap" [ 2023 ]
  , Tuple "transpetroauxiliar" [ 2023 ]
  , Tuple "transpetrocomercial" [ 2023 ]
  , Tuple "transpetrocontador" [ 2023 ]
  , Tuple "transpetrooficial" [ 2023 ]
  , Tuple "transpetroproducao" [ 2023 ]
  , Tuple "transpetrotecnico" [ 2023 ]
  , Tuple "unematadministrador" [ 2024 ]
  , Tuple "unematadvogado" [ 2024 ]
  , Tuple "unematcontador" [ 2024 ]
  , Tuple "unemattecnico" [ 2024 ]
  ]

fgvYears :: Map String (Array Int)
fgvYears = Map.fromFoldable
  [ Tuple "abreuelimaassistente" [ 2024 ]
  , Tuple "abreuelimacontrole" [ 2024 ]
  , Tuple "abreuelimaenfermagem" [ 2024 ]
  , Tuple "abreuelimaprocurador" [ 2025 ]
  , Tuple "adabfiscal" [ 2024 ]
  , Tuple "adabtecnico" [ 2024 ]
  , Tuple "agemgprocurador" [ 2022 ]
  , Tuple "agenersaanalista" [ 2023 ]
  , Tuple "agenersaassistente" [ 2023 ]
  , Tuple "agenersaespecialista" [ 2023 ]
  , Tuple "agesanadministrativo" [ 2025 ]
  , Tuple "agesancontrole" [ 2025 ]
  , Tuple "albaadministrador" [ 2014 ]
  , Tuple "albaassessor" [ 2014 ]
  , Tuple "albaauditor" [ 2014 ]
  , Tuple "albacontabilidade" [ 2014 ]
  , Tuple "albacontador" [ 2014 ]
  , Tuple "albarevisor" [ 2014 ]
  , Tuple "albatecnico" [ 2014 ]
  , Tuple "aleamagente" [ 2025 ]
  , Tuple "aleamanalista" [ 2025 ]
  , Tuple "aleamassessor" [ 2025 ]
  , Tuple "aleamcontador" [ 2025 ]
  , Tuple "aleamcontrole" [ 2025 ]
  , Tuple "aleamprocurador" [ 2025 ]
  , Tuple "aleamsistemas" [ 2025 ]
  , Tuple "alemaadministrador" [ 2023 ]
  , Tuple "alemaadvogado" [ 2023 ]
  , Tuple "alemaagente" [ 2013, 2023 ]
  , Tuple "alemaauxiliar" [ 2013 ]
  , Tuple "alemaconsultor" [ 2013, 2023 ]
  , Tuple "alemaconsultororcamento" [ 2013 ]
  , Tuple "alemaconsultortributario" [ 2013 ]
  , Tuple "alemacontador" [ 2023 ]
  , Tuple "alemacontrolador" [ 2023 ]
  , Tuple "alemaeconomista" [ 2023 ]
  , Tuple "alemafinancas" [ 2023 ]
  , Tuple "alemarevisor" [ 2023 ]
  , Tuple "alemarh" [ 2023 ]
  , Tuple "alepadministrador" [ 2024 ]
  , Tuple "alepadvogado" [ 2024 ]
  , Tuple "alepassessor" [ 2024 ]
  , Tuple "alepcontador" [ 2024 ]
  , Tuple "alepeconomista" [ 2024 ]
  , Tuple "alepprocurador" [ 2024 ]
  , Tuple "aleprevisor" [ 2024 ]
  , Tuple "aleptecnico" [ 2024 ]
  , Tuple "aleptecnicoadm" [ 2024 ]
  , Tuple "aleptecnicocontabil" [ 2024 ]
  , Tuple "alerjcontador" [ 2017 ]
  , Tuple "alerjdebates" [ 2017 ]
  , Tuple "alerjelaboracao" [ 2026 ]
  , Tuple "alerjespecialista" [ 2017, 2026 ]
  , Tuple "alerjespecialistamedio" [ 2026 ]
  , Tuple "alerjorcamento" [ 2026 ]
  , Tuple "alerjprocurador" [ 2017, 2026 ]
  , Tuple "alerjrecursoshumanos" [ 2026 ]
  , Tuple "aleroadvocacia" [ 2026 ]
  , Tuple "aleroadvogado" [ 2018 ]
  , Tuple "aleroanalista" [ 2018, 2026 ]
  , Tuple "aleroanalistacontabil" [ 2018 ]
  , Tuple "aleroanalistaestatistica" [ 2018 ]
  , Tuple "aleroanalistaprocesso" [ 2018 ]
  , Tuple "aleroanalistarevisao" [ 2018 ]
  , Tuple "aleroanalistati" [ 2026 ]
  , Tuple "aleroareaadministrativa" [ 2026 ]
  , Tuple "aleroassistente" [ 2018, 2026 ]
  , Tuple "aleroassistentecontabil" [ 2018 ]
  , Tuple "aleroassistenteeletro" [ 2018 ]
  , Tuple "aleroassistenteinformatica" [ 2018 ]
  , Tuple "aleroconsultor" [ 2018, 2026 ]
  , Tuple "aleroconsultororcamento" [ 2018, 2026 ]
  , Tuple "alerocontabilidade" [ 2026 ]
  , Tuple "aleroestatistica" [ 2026 ]
  , Tuple "aleromatematica" [ 2026 ]
  , Tuple "aleroprocessolegislativo" [ 2026 ]
  , Tuple "alerorevisor" [ 2026 ]
  , Tuple "alerotecnicocontabil" [ 2026 ]
  , Tuple "alerotecnicoinformatica" [ 2026 ]
  , Tuple "alescadministrador" [ 2024 ]
  , Tuple "alescanalista" [ 2024 ]
  , Tuple "alesccontador" [ 2024 ]
  , Tuple "alescdireito" [ 2024 ]
  , Tuple "alesceconomista" [ 2024 ]
  , Tuple "aletoadministrador" [ 2024 ]
  , Tuple "aletoanalista" [ 2024 ]
  , Tuple "aletocontador" [ 2024 ]
  , Tuple "aletodireito" [ 2024 ]
  , Tuple "aletoeconomista" [ 2024 ]
  , Tuple "aletojuridico" [ 2024 ]
  , Tuple "aletopolicial" [ 2024 ]
  , Tuple "aletoprocurador" [ 2024 ]
  , Tuple "aletorevisor" [ 2024 ]
  , Tuple "aletotecnico" [ 2024 ]
  , Tuple "almtalmoxarife" [ 2013 ]
  , Tuple "almtcontador" [ 2013 ]
  , Tuple "almtoperador" [ 2013 ]
  , Tuple "almtprocurador" [ 2013 ]
  , Tuple "almttecnico" [ 2013 ]
  , Tuple "almttecnicosuperior" [ 2013 ]
  , Tuple "amazuladvogado" [ 2026 ]
  , Tuple "amazulanalista" [ 2026 ]
  , Tuple "amazulassistente" [ 2026 ]
  , Tuple "amazulauditor" [ 2026 ]
  , Tuple "amazulcontador" [ 2026 ]
  , Tuple "amazulestatistico" [ 2026 ]
  , Tuple "amazulnegocios" [ 2026 ]
  , Tuple "amazulrh" [ 2026 ]
  , Tuple "amazulsecretariado" [ 2026 ]
  , Tuple "amazultecnicocontabil" [ 2026 ]
  , Tuple "angrabercarista" [ 2019 ]
  , Tuple "angradesportos" [ 2019 ]
  , Tuple "angradocente" [ 2019 ]
  , Tuple "angradocentearte" [ 2019 ]
  , Tuple "angrainspetor" [ 2019 ]
  , Tuple "angramonitor" [ 2019 ]
  , Tuple "banestesanalista" [ 2023 ]
  , Tuple "banestesanalistati" [ 2021 ]
  , Tuple "banestessecuritario" [ 2023 ]
  , Tuple "banestestecnico" [ 2023 ]
  , Tuple "bbtsanalista" [ 2023 ]
  , Tuple "bbtstecnico" [ 2023 ]
  , Tuple "bnbanalista" [ 2014 ]
  , Tuple "cagersauditor" [ 2025 ]
  , Tuple "cagersauditortarde" [ 2025 ]
  , Tuple "camarasalvadoradministrativo" [ 2018 ]
  , Tuple "camarasalvadoradvogado" [ 2018 ]
  , Tuple "camarasalvadorassistente" [ 2018 ]
  , Tuple "camarasalvadorcontratos" [ 2018 ]
  , Tuple "camarasalvadorcontroladoria" [ 2018 ]
  , Tuple "camarasalvadordesenvolvimento" [ 2018 ]
  , Tuple "camarasalvadorlegislativo" [ 2018 ]
  , Tuple "camarasalvadorouvidoria" [ 2018 ]
  , Tuple "camarasalvadorpessoas" [ 2018 ]
  , Tuple "camarasalvadorqualidade" [ 2018 ]
  , Tuple "camarasalvadortaquigrafia" [ 2018 ]
  , Tuple "camarasalvadortramitacao" [ 2018 ]
  , Tuple "canaaadministrativo" [ 2025 ]
  , Tuple "canaaagente" [ 2025 ]
  , Tuple "canaacontrole" [ 2025 ]
  , Tuple "canaaenfermeiro" [ 2025 ]
  , Tuple "canaafundamental" [ 2025 ]
  , Tuple "canaageral" [ 2025 ]
  , Tuple "canaapedagogo" [ 2025 ]
  , Tuple "canaaprocurador" [ 2025 ]
  , Tuple "canaaprofessor" [ 2025 ]
  , Tuple "canaasaude" [ 2025 ]
  , Tuple "canaaseguranca" [ 2025 ]
  , Tuple "canaatecnico" [ 2025 ]
  , Tuple "caraguatatubaadvogado" [ 2024 ]
  , Tuple "caraguatatubaagente" [ 2024 ]
  , Tuple "caraguatatubaauxiliar" [ 2024 ]
  , Tuple "caraguatatubacontabilidade" [ 2024 ]
  , Tuple "caraguatatubacontador" [ 2024 ]
  , Tuple "caraguatatubacontrolador" [ 2024 ]
  , Tuple "caraguatatubafiscal" [ 2024 ]
  , Tuple "caraguatatubamotorista" [ 2024 ]
  , Tuple "caraguatatubapeb" [ 2024 ]
  , Tuple "caraguatatubaposturas" [ 2024 ]
  , Tuple "caraguatatubaprocurador" [ 2024 ]
  , Tuple "caraguatatubatributos" [ 2024 ]
  , Tuple "caruaruadministracao" [ 2015 ]
  , Tuple "caruarucontabilidade" [ 2015 ]
  , Tuple "caruarudireito" [ 2015 ]
  , Tuple "caruarutecnico" [ 2015 ]
  , Tuple "cbmamoficial" [ 2022 ]
  , Tuple "cbmamsoldado" [ 2022 ]
  , Tuple "cbmerjcadete" [ 2022, 2024 ]
  , Tuple "cdeputadoscoff" [ 2024 ]
  , Tuple "cdeputadosconsultorarea1" [ 2023 ]
  , Tuple "cdeputadosconsultorarea10" [ 2024 ]
  , Tuple "cdeputadosconsultorarea12" [ 2024 ]
  , Tuple "cdeputadosconsultorarea13" [ 2023 ]
  , Tuple "cdeputadosconsultorarea14" [ 2024 ]
  , Tuple "cdeputadosconsultorarea15" [ 2024 ]
  , Tuple "cdeputadosconsultorarea16" [ 2023 ]
  , Tuple "cdeputadosconsultorarea17" [ 2023 ]
  , Tuple "cdeputadosconsultorarea19" [ 2024 ]
  , Tuple "cdeputadosconsultorarea2" [ 2023 ]
  , Tuple "cdeputadosconsultorarea20" [ 2023 ]
  , Tuple "cdeputadosconsultorarea21" [ 2023 ]
  , Tuple "cdeputadosconsultorarea22" [ 2024 ]
  , Tuple "cdeputadosconsultorarea3" [ 2024 ]
  , Tuple "cdeputadosconsultorarea4" [ 2024 ]
  , Tuple "cdeputadosconsultorarea5" [ 2024 ]
  , Tuple "cdeputadosconsultorarea7" [ 2023 ]
  , Tuple "cdeputadosconsultorarea8" [ 2023 ]
  , Tuple "cdeputadosconsultorarea9" [ 2023 ]
  , Tuple "cdeputadosconsultorgerais" [ 2023 ]
  , Tuple "cdeputadoscontador" [ 2023 ]
  , Tuple "cdeputadosgerais" [ 2023 ]
  , Tuple "cdeputadosinformatica" [ 2023 ]
  , Tuple "cdeputadosmaterial" [ 2023 ]
  , Tuple "cdeputadossaude" [ 2023 ]
  , Tuple "cdeputadostecnica" [ 2023 ]
  , Tuple "cdeputadostecnicagerais" [ 2023 ]
  , Tuple "cgemaauditor" [ 2014 ]
  , Tuple "cgemaauditorbasicos" [ 2014 ]
  , Tuple "cgepbauditor" [ 2024 ]
  , Tuple "cgepbgovernamental" [ 2024 ]
  , Tuple "cgepbobras" [ 2024 ]
  , Tuple "cgescadministracao" [ 2023 ]
  , Tuple "cgescauditor" [ 2023 ]
  , Tuple "cgesccontabeis" [ 2023 ]
  , Tuple "cgescdireito" [ 2023 ]
  , Tuple "cgesceconomia" [ 2023 ]
  , Tuple "cgespauditor" [ 2025 ]
  , Tuple "cgespauditoria" [ 2025 ]
  , Tuple "cgespcontabilidade" [ 2025 ]
  , Tuple "cgespcorreicao" [ 2025 ]
  , Tuple "cgespobras" [ 2025 ]
  , Tuple "cgmcuiabaauditor" [ 2025 ]
  , Tuple "cgmrjcontador" [ 2023 ]
  , Tuple "cgmrjtecnico" [ 2023 ]
  , Tuple "cguauditor" [ 2022 ]
  , Tuple "cguauditorcontabil" [ 2022 ]
  , Tuple "cguauditorcorreicao" [ 2022 ]
  , Tuple "cgutecnico" [ 2022 ]
  , Tuple "cmaanalista" [ 2021 ]
  , Tuple "cmaanalistalegislativo" [ 2021 ]
  , Tuple "cmaassistente" [ 2021 ]
  , Tuple "cmaassistentelegislativo" [ 2021 ]
  , Tuple "cmacontador" [ 2021 ]
  , Tuple "cmaprocurador" [ 2021 ]
  , Tuple "cmaredator" [ 2021 ]
  , Tuple "cmataquigrafo" [ 2021 ]
  , Tuple "cmforadvogado" [ 2024 ]
  , Tuple "cmforagente" [ 2024 ]
  , Tuple "cmforconsultoradm" [ 2024 ]
  , Tuple "cmforconsultordh" [ 2024 ]
  , Tuple "cmforconsultorlegislativo" [ 2024 ]
  , Tuple "cmforconsultororcamento" [ 2024 ]
  , Tuple "cmforcontador" [ 2024 ]
  , Tuple "cmforengenheiro" [ 2024 ]
  , Tuple "cmforgestaopessoas" [ 2024 ]
  , Tuple "cmforredacao" [ 2024 ]
  , Tuple "cmforrevisao" [ 2024 ]
  , Tuple "cmrecifeassessor" [ 2014 ]
  , Tuple "cmrecifeassistente" [ 2014 ]
  , Tuple "cmrecifeconsultor" [ 2014 ]
  , Tuple "cmrecifeconsultorseg" [ 2014 ]
  , Tuple "cmrecifecontador" [ 2014 ]
  , Tuple "cmrecifegestor" [ 2014 ]
  , Tuple "cmspadministracao" [ 2024 ]
  , Tuple "cmspcontador" [ 2024 ]
  , Tuple "cmspeconomia" [ 2024 ]
  , Tuple "cmspprocurador" [ 2024 ]
  , Tuple "cmsprevisao" [ 2024 ]
  , Tuple "cmsptaquigrafia" [ 2024 ]
  , Tuple "cmsptecnico" [ 2024 ]
  , Tuple "cmsptecnicocontabil" [ 2024 ]
  , Tuple "codebaadministrador" [ 2016 ]
  , Tuple "codebaadvogado" [ 2016 ]
  , Tuple "codebacontador" [ 2016 ]
  , Tuple "codebaeconomista" [ 2016 ]
  , Tuple "codebagestao" [ 2016 ]
  , Tuple "codebaguarda" [ 2016 ]
  , Tuple "codebatecnico" [ 2016 ]
  , Tuple "codemigadvogado" [ 2015 ]
  , Tuple "codemiganalista" [ 2015 ]
  , Tuple "codemigcontador" [ 2015 ]
  , Tuple "codemigestrategico" [ 2015 ]
  , Tuple "codemigestrategicoprojetos" [ 2015 ]
  , Tuple "codemignegocios" [ 2015 ]
  , Tuple "codemigparticipacoes" [ 2015 ]
  , Tuple "codemigprojetos" [ 2015 ]
  , Tuple "compesaadministrador" [ 2014 ]
  , Tuple "compesaadvogado" [ 2016 ]
  , Tuple "compesaagente" [ 2014 ]
  , Tuple "compesaanalista" [ 2018 ]
  , Tuple "compesaanalistapessoas" [ 2018 ]
  , Tuple "compesaassistente" [ 2014, 2016, 2018 ]
  , Tuple "compesaassistenteti" [ 2016 ]
  , Tuple "compesacomercial" [ 2014 ]
  , Tuple "compesacontabilidade" [ 2014 ]
  , Tuple "compesacontador" [ 2016 ]
  , Tuple "compesaeconomista" [ 2014, 2016 ]
  , Tuple "compesagestaopessoas" [ 2014 ]
  , Tuple "compesatecnicocontabil" [ 2018 ]
  , Tuple "conderadministrador" [ 2013 ]
  , Tuple "conderadvogado" [ 2013 ]
  , Tuple "condercontador" [ 2013 ]
  , Tuple "condertecnicoadm" [ 2013 ]
  , Tuple "condertecnicocontabil" [ 2013 ]
  , Tuple "cprmanalista" [ 2025 ]
  , Tuple "cprmassistente" [ 2025 ]
  , Tuple "cprmcontabil" [ 2025 ]
  , Tuple "cprmdireito" [ 2025 ]
  , Tuple "cprmpesquisador" [ 2025 ]
  , Tuple "csjt" [ 2023 ]
  , Tuple "cuiabaadministrador" [ 2015 ]
  , Tuple "cuiabaauditor" [ 2016 ]
  , Tuple "cuiabaauditortarde" [ 2016 ]
  , Tuple "cuiabafazendaauditor" [ 2014 ]
  , Tuple "cuiabafazendatributario" [ 2014 ]
  , Tuple "cuiabasaudemedico" [ 2015 ]
  , Tuple "cuiabasaudetecnico" [ 2015 ]
  , Tuple "cvmanalista" [ 2024 ]
  , Tuple "cvmanalistagestao" [ 2024 ]
  , Tuple "cvminspetor" [ 2024 ]
  , Tuple "cvminspetorcontabil" [ 2024 ]
  , Tuple "dataprevadministracao" [ 2024 ]
  , Tuple "dataprevadministrador" [ 2026 ]
  , Tuple "dataprevadvogado" [ 2024, 2026 ]
  , Tuple "dataprevauxiliar" [ 2024 ]
  , Tuple "dataprevcontabil" [ 2026 ]
  , Tuple "dataprevcontabilidade" [ 2024 ]
  , Tuple "dataprevfinanceiro" [ 2024, 2026 ]
  , Tuple "dnitanalista" [ 2024 ]
  , Tuple "dpdfanalista" [ 2014 ]
  , Tuple "dpepedefensor" [ 2025 ]
  , Tuple "dperjdefensor" [ 2021, 2026 ]
  , Tuple "dperjestatistico" [ 2019 ]
  , Tuple "dperjjuridico" [ 2019 ]
  , Tuple "dperjtecnico" [ 2019 ]
  , Tuple "dperjtecnicosuperior" [ 2019 ]
  , Tuple "dperoadministracao" [ 2015 ]
  , Tuple "dperoadministrador" [ 2025 ]
  , Tuple "dperocontabil" [ 2015, 2025 ]
  , Tuple "dperojuridico" [ 2015, 2025 ]
  , Tuple "dperooficial" [ 2015 ]
  , Tuple "dperoredacao" [ 2025 ]
  , Tuple "dperotecnicoadm" [ 2015, 2025 ]
  , Tuple "dperotecnicocontabil" [ 2015, 2025 ]
  , Tuple "dpersadministracao" [ 2023 ]
  , Tuple "dpersanalista" [ 2023 ]
  , Tuple "dperscontador" [ 2023 ]
  , Tuple "dperstecnico" [ 2023 ]
  , Tuple "dpgemsdefensor" [ 2022 ]
  , Tuple "dpgerjadministrador" [ 2014 ]
  , Tuple "dpgerjcontador" [ 2014 ]
  , Tuple "dpgerjdefensor" [ 2023 ]
  , Tuple "dpgerjestatistico" [ 2014 ]
  , Tuple "dpgerjjuridico" [ 2014 ]
  , Tuple "dpgerjtecnico" [ 2014 ]
  , Tuple "dpmtadministrador" [ 2015 ]
  , Tuple "dpmtadvogado" [ 2015 ]
  , Tuple "dpmtassistente" [ 2015 ]
  , Tuple "dpmtcontador" [ 2015 ]
  , Tuple "dpmtgabinete" [ 2015 ]
  , Tuple "ebserhadvogado" [ 2025 ]
  , Tuple "ebserhassistencial" [ 2025 ]
  , Tuple "ebserhassistente" [ 2025 ]
  , Tuple "ebserheconomia" [ 2025 ]
  , Tuple "ebserhgestao" [ 2025 ]
  , Tuple "ebserhmedico" [ 2025 ]
  , Tuple "ebserhmedico2" [ 2026 ]
  , Tuple "ebserhtecnicosaude" [ 2025 ]
  , Tuple "enamjuiz" [ 2024 ]
  , Tuple "enamjuizreaplicacao" [ 2024 ]
  , Tuple "epeadministracao" [ 2024 ]
  , Tuple "epeadvogado" [ 2024 ]
  , Tuple "epecontabilidade" [ 2024 ]
  , Tuple "epegovernanca" [ 2024 ]
  , Tuple "epepesquisa" [ 2024 ]
  , Tuple "eperh" [ 2024 ]
  , Tuple "fbnassistente" [ 2013 ]
  , Tuple "fbnassistentetarde" [ 2013 ]
  , Tuple "fbntecnico" [ 2013 ]
  , Tuple "fhemigadministrador" [ 2023 ]
  , Tuple "fhemigauxiliar" [ 2023 ]
  , Tuple "fhemigcontador" [ 2023 ]
  , Tuple "fhemigdireito" [ 2023 ]
  , Tuple "fpsadvogado" [ 2013 ]
  , Tuple "fpsanalista" [ 2013 ]
  , Tuple "fpsauditor" [ 2013 ]
  , Tuple "fpsauxiliar" [ 2013 ]
  , Tuple "fpsservicosgerais" [ 2013 ]
  , Tuple "funarteassistenteadm" [ 2014 ]
  , Tuple "funarteplanejamento" [ 2014 ]
  , Tuple "gestorsegurancario" [ 2025 ]
  , Tuple "ibgeanalista" [ 2016 ]
  , Tuple "ibgedesenvolvimento" [ 2016 ]
  , Tuple "ibgedisciplinar" [ 2016 ]
  , Tuple "ibgeeducacao" [ 2016 ]
  , Tuple "ibgeestatistica" [ 2016 ]
  , Tuple "ibgegestao" [ 2016 ]
  , Tuple "ibgelogistica" [ 2016 ]
  , Tuple "ibgeorcamento" [ 2016 ]
  , Tuple "ibgepessoal" [ 2016 ]
  , Tuple "ibgeprojetos" [ 2016 ]
  , Tuple "ibgetecnico" [ 2016 ]
  , Tuple "ineaadvogado" [ 2013 ]
  , Tuple "ineacontador" [ 2013 ]
  , Tuple "ineaestatistico" [ 2013 ]
  , Tuple "ineatecnico" [ 2013 ]
  , Tuple "iphananalista" [ 2025 ]
  , Tuple "jaboataoprofessori" [ 2023 ]
  , Tuple "jaboataoprofessorii" [ 2023 ]
  , Tuple "macaeanalista" [ 2024 ]
  , Tuple "macaeassistentesocial" [ 2024 ]
  , Tuple "macaeauditorfiscal" [ 2024 ]
  , Tuple "macaeauxiliar" [ 2024 ]
  , Tuple "macaecontador" [ 2024 ]
  , Tuple "macaecontrole" [ 2024 ]
  , Tuple "macaedentista" [ 2026 ]
  , Tuple "macaemedico" [ 2024 ]
  , Tuple "macaeprev" [ 2024 ]
  , Tuple "macaeprevadm" [ 2024 ]
  , Tuple "macaeprevarquivo" [ 2024 ]
  , Tuple "macaeprevassistente" [ 2024 ]
  , Tuple "macaeprevatuaria" [ 2024 ]
  , Tuple "macaeprevauditoria" [ 2024 ]
  , Tuple "macaeprevcontabil" [ 2024 ]
  , Tuple "macaeprevdireito" [ 2024 ]
  , Tuple "macaepreveconomia" [ 2024 ]
  , Tuple "macaeprevinformatica" [ 2024 ]
  , Tuple "macaeprevouvidoria" [ 2024 ]
  , Tuple "macaeprocurador" [ 2024 ]
  , Tuple "macaeprofessor" [ 2024 ]
  , Tuple "macaeprofessorc" [ 2024 ]
  , Tuple "macaetecnico" [ 2026 ]
  , Tuple "mpalanalista" [ 2018 ]
  , Tuple "mpalanalistajuridico" [ 2018 ]
  , Tuple "mpalauditor" [ 2018 ]
  , Tuple "mpalcontador" [ 2018 ]
  , Tuple "mpaltecnico" [ 2018 ]
  , Tuple "mpaltecnicoti" [ 2018 ]
  , Tuple "mpbaanalista" [ 2017 ]
  , Tuple "mpbaassistente" [ 2017 ]
  , Tuple "mpbaestatistico" [ 2017 ]
  , Tuple "mpbaletras" [ 2017 ]
  , Tuple "mpesadministrador" [ 2026 ]
  , Tuple "mpesagente" [ 2026 ]
  , Tuple "mpesatuarial" [ 2026 ]
  , Tuple "mpescontador" [ 2026 ]
  , Tuple "mpeseconomista" [ 2026 ]
  , Tuple "mpesestatistico" [ 2026 ]
  , Tuple "mpesinovacao" [ 2026 ]
  , Tuple "mpespromotor" [ 2025 ]
  , Tuple "mpgoanalistacontabil" [ 2022 ]
  , Tuple "mpgoanalistajuridico" [ 2022 ]
  , Tuple "mpgoassistente" [ 2022 ]
  , Tuple "mpgopromotor" [ 2022, 2024 ]
  , Tuple "mpgosecretario" [ 2022 ]
  , Tuple "mpmsanalista" [ 2013 ]
  , Tuple "mpmscontador" [ 2013 ]
  , Tuple "mpmsdireito" [ 2013 ]
  , Tuple "mpmsmotorista" [ 2013 ]
  , Tuple "mpmstecnico" [ 2013 ]
  , Tuple "mpmstecnicoadm" [ 2013 ]
  , Tuple "mpmstecnicoii" [ 2013 ]
  , Tuple "mpmtpromotor" [ 2026 ]
  , Tuple "mprjanalista" [ 2016, 2019, 2025 ]
  , Tuple "mprjnotificacao" [ 2016, 2025 ]
  , Tuple "mprjoficial" [ 2019 ]
  , Tuple "mprjprocessual" [ 2016, 2019, 2025 ]
  , Tuple "mprjpromotor" [ 2025, 2026 ]
  , Tuple "mprjtecnico" [ 2016, 2019, 2025 ]
  , Tuple "mpscadministracao" [ 2022 ]
  , Tuple "mpscanalista" [ 2022 ]
  , Tuple "mpscauxiliar" [ 2022 ]
  , Tuple "mpsccontabilidade" [ 2022 ]
  , Tuple "mpspanalista" [ 2023 ]
  , Tuple "mpspoficial" [ 2023 ]
  , Tuple "mpuanalistageral" [ 2025 ]
  , Tuple "mpuatuarial" [ 2025 ]
  , Tuple "mpudireito" [ 2025 ]
  , Tuple "mpueconomia" [ 2025 ]
  , Tuple "mpuperito" [ 2025 ]
  , Tuple "mpupolicia" [ 2025 ]
  , Tuple "mputecnicoadm" [ 2025 ]
  , Tuple "mreoficial" [ 2016 ]
  , Tuple "navbrasilpedagogo" [ 2026 ]
  , Tuple "niteroiagente" [ 2015, 2023 ]
  , Tuple "niteroiarquiteto" [ 2023 ]
  , Tuple "niteroicontador" [ 2015, 2024 ]
  , Tuple "niteroicontrole" [ 2024 ]
  , Tuple "niteroidireito" [ 2024 ]
  , Tuple "niteroifiscal" [ 2015, 2023 ]
  , Tuple "niteroigestao" [ 2024 ]
  , Tuple "niteroiposturas" [ 2015 ]
  , Tuple "nittransadministrador" [ 2025 ]
  , Tuple "nittransadvogado" [ 2025 ]
  , Tuple "nittransagente" [ 2025 ]
  , Tuple "nittransassistente" [ 2025 ]
  , Tuple "nittranscontador" [ 2025 ]
  , Tuple "novaiguacuanalista" [ 2024 ]
  , Tuple "novaiguacuauditor" [ 2024 ]
  , Tuple "novaiguacucontador" [ 2024 ]
  , Tuple "osascoagentefunerario" [ 2014 ]
  , Tuple "osascoagentetransito" [ 2014 ]
  , Tuple "osascoajudante" [ 2014 ]
  , Tuple "osascoanalistarh" [ 2014 ]
  , Tuple "osascoanestesista" [ 2014 ]
  , Tuple "osascoatendente" [ 2014 ]
  , Tuple "osascoauxiliarcopa" [ 2014 ]
  , Tuple "osascoauxiliarservicos" [ 2014 ]
  , Tuple "osascobibliotecario" [ 2014 ]
  , Tuple "osascocardiologista" [ 2014 ]
  , Tuple "osascocarpinteiro" [ 2014 ]
  , Tuple "osascodefesacivil" [ 2014 ]
  , Tuple "osascoenfermeiroobstetrico" [ 2014 ]
  , Tuple "osascofiscalposturas" [ 2014 ]
  , Tuple "osascofiscaltributario" [ 2014 ]
  , Tuple "osascoguardacivil" [ 2014 ]
  , Tuple "osascomotoristaambulancia" [ 2014 ]
  , Tuple "osascomotoristafuneraria" [ 2014 ]
  , Tuple "osascomotoristaleves" [ 2014 ]
  , Tuple "osascomotoristapesados" [ 2014 ]
  , Tuple "osascooficialadm" [ 2014 ]
  , Tuple "osascooficialescola" [ 2014 ]
  , Tuple "osascoprofessorauditiva" [ 2014 ]
  , Tuple "osascoprofessorpdi" [ 2014 ]
  , Tuple "osascoprofessorpebi" [ 2014 ]
  , Tuple "osascotecnicoenfermagem" [ 2014 ]
  , Tuple "osascovigia" [ 2014 ]
  , Tuple "pauliniaagente" [ 2016 ]
  , Tuple "pauliniacontador" [ 2016 ]
  , Tuple "pauliniadiretor" [ 2016 ]
  , Tuple "pauliniafiscal" [ 2016 ]
  , Tuple "pauliniaguarda" [ 2015 ]
  , Tuple "pauliniaprocurador" [ 2016 ]
  , Tuple "pbhagente" [ 2023 ]
  , Tuple "pbhanalistaadm" [ 2023 ]
  , Tuple "pbhanalistacontabil" [ 2023 ]
  , Tuple "pbhanalistaeconomia" [ 2023 ]
  , Tuple "pbhauditor" [ 2024 ]
  , Tuple "pbhauditoradm" [ 2024 ]
  , Tuple "pbhengenheiro" [ 2023 ]
  , Tuple "pcam" [ 2022 ]
  , Tuple "pcamescrivao" [ 2022 ]
  , Tuple "pcaminvestigador" [ 2022 ]
  , Tuple "pcamperito" [ 2022 ]
  , Tuple "pcmgdelegado" [ 2025 ]
  , Tuple "pcmginvestigador" [ 2025 ]
  , Tuple "pcmgmedico" [ 2025 ]
  , Tuple "pcmgperito" [ 2025 ]
  , Tuple "pcpidelegado" [ 2026 ]
  , Tuple "pcpragente" [ 2026 ]
  , Tuple "pcprdelegado" [ 2026 ]
  , Tuple "pcprpapiloscopista" [ 2026 ]
  , Tuple "pcrjauxiliar" [ 2022 ]
  , Tuple "pcrjinspetor" [ 2022 ]
  , Tuple "pcrjinvestigador" [ 2022 ]
  , Tuple "pcrjperito" [ 2021 ]
  , Tuple "pcrjtecnico" [ 2022 ]
  , Tuple "pcrnagente" [ 2021 ]
  , Tuple "pcrndelegado" [ 2021 ]
  , Tuple "pcscdelegado" [ 2024 ]
  , Tuple "pcscpsicologo" [ 2024 ]
  , Tuple "pgeacprocurador" [ 2026 ]
  , Tuple "pgeroadministrador" [ 2015 ]
  , Tuple "pgeroanalista" [ 2015 ]
  , Tuple "pgerocontador" [ 2015 ]
  , Tuple "pgerorelacoes" [ 2015 ]
  , Tuple "pgerotecnico" [ 2015 ]
  , Tuple "pgmniteroianalista" [ 2023 ]
  , Tuple "pgmniteroicontador" [ 2023 ]
  , Tuple "pgmniteroiprocurador" [ 2014, 2023 ]
  , Tuple "pgmniteroitecnico" [ 2023 ]
  , Tuple "pgmrioadministrativa" [ 2025 ]
  , Tuple "pgmrioanalista" [ 2025 ]
  , Tuple "pgmriogestao" [ 2025 ]
  , Tuple "pmacoficial" [ 2023 ]
  , Tuple "pmacsaude" [ 2023 ]
  , Tuple "pmamoficial" [ 2022 ]
  , Tuple "pmamsaude" [ 2022 ]
  , Tuple "pmamsoldado" [ 2022 ]
  , Tuple "pmcesoldado" [ 2021 ]
  , Tuple "pmerjcabo" [ 2025 ]
  , Tuple "pmerjmedico" [ 2025 ]
  , Tuple "pmerjoficial" [ 2021, 2024 ]
  , Tuple "pmerjsoldado" [ 2024 ]
  , Tuple "pmespcabo" [ 2023 ]
  , Tuple "pmespoficial" [ 2021, 2025 ]
  , Tuple "pmespsoldado" [ 2022, 2024, 2025 ]
  , Tuple "pmfadministrador" [ 2014 ]
  , Tuple "pmffiscal" [ 2014 ]
  , Tuple "pmpboficial" [ 2021 ]
  , Tuple "pmtocadete" [ 2025 ]
  , Tuple "pmtomusico" [ 2025 ]
  , Tuple "pmtopraca" [ 2025 ]
  , Tuple "prefsjcguarda" [ 2023, 2024 ]
  , Tuple "procempaadvogado" [ 2014 ]
  , Tuple "procempaassistente" [ 2014 ]
  , Tuple "procempacontador" [ 2014 ]
  , Tuple "procempafinanceiro" [ 2014 ]
  , Tuple "procempalogistica" [ 2014 ]
  , Tuple "procemparh" [ 2014 ]
  , Tuple "receita" [ 2023 ]
  , Tuple "recifeagente" [ 2015 ]
  , Tuple "recifeanalista" [ 2014 ]
  , Tuple "recifeauditor" [ 2014 ]
  , Tuple "recifeauditorb" [ 2014 ]
  , Tuple "rfbauditor" [ 2023 ]
  , Tuple "rfbformacao" [ 2025 ]
  , Tuple "salvadoragentefiscal" [ 2019 ]
  , Tuple "salvadoranalista" [ 2019 ]
  , Tuple "salvadorcoordenador" [ 2026 ]
  , Tuple "salvadorespecialista" [ 2019 ]
  , Tuple "salvadorfiscal" [ 2019 ]
  , Tuple "salvadorguarda" [ 2019 ]
  , Tuple "salvadorprofessor" [ 2019, 2026 ]
  , Tuple "salvadortecnico" [ 2019 ]
  , Tuple "salvadortransito" [ 2019 ]
  , Tuple "santoandreagente" [ 2022 ]
  , Tuple "saolourencoprofessor" [ 2024 ]
  , Tuple "saolourencoprofessormulti" [ 2024 ]
  , Tuple "sasdhassistente" [ 2018 ]
  , Tuple "sasdhauxiliar" [ 2018 ]
  , Tuple "seadapauxiliar" [ 2022 ]
  , Tuple "seadapcuidador" [ 2022 ]
  , Tuple "seadappedagogo" [ 2023 ]
  , Tuple "seadapperito" [ 2022 ]
  , Tuple "seadapprofessor" [ 2022 ]
  , Tuple "seadaptecnico" [ 2022 ]
  , Tuple "seadaptradutor" [ 2022 ]
  , Tuple "seadseespecialista" [ 2025 ]
  , Tuple "seadsemodulo1" [ 2026 ]
  , Tuple "seadsemodulo4" [ 2026 ]
  , Tuple "seadsemodulo5" [ 2026 ]
  , Tuple "seapbaagente" [ 2024 ]
  , Tuple "seapprauditor" [ 2025 ]
  , Tuple "seapprauditortarde" [ 2025 ]
  , Tuple "seasicanalista" [ 2025 ]
  , Tuple "secadtoprofessor" [ 2023 ]
  , Tuple "seducamassistente" [ 2014 ]
  , Tuple "seducamcontador" [ 2014 ]
  , Tuple "seducamestatistico" [ 2014 ]
  , Tuple "seducammerendeiro" [ 2014 ]
  , Tuple "seducamprofessor" [ 2014 ]
  , Tuple "seecrnprofessor" [ 2025 ]
  , Tuple "seemganalista" [ 2023 ]
  , Tuple "seemginspetor" [ 2023 ]
  , Tuple "seemgprofessor" [ 2023 ]
  , Tuple "seemgtecnico" [ 2023 ]
  , Tuple "seepeespecial" [ 2016 ]
  , Tuple "seepeespecialsuperior" [ 2016 ]
  , Tuple "seepeprofissional" [ 2016 ]
  , Tuple "sefazamanalistati" [ 2022 ]
  , Tuple "sefazamarrecadacao" [ 2022 ]
  , Tuple "sefazamassistente" [ 2022 ]
  , Tuple "sefazamauditorfinancas" [ 2022, 2024 ]
  , Tuple "sefazamauditorfinancasp2" [ 2022 ]
  , Tuple "sefazamauditorfiscal" [ 2022 ]
  , Tuple "sefazamauditorfiscalp2" [ 2022 ]
  , Tuple "sefazamtecnico" [ 2022 ]
  , Tuple "sefazamtecnicop2" [ 2022 ]
  , Tuple "sefazbaagente" [ 2022 ]
  , Tuple "sefazbaagenteti" [ 2022 ]
  , Tuple "sefazbaagentetrib" [ 2022 ]
  , Tuple "sefazes" [ 2021 ]
  , Tuple "sefazesconsultor" [ 2022 ]
  , Tuple "sefazesconsultorcontabil" [ 2022 ]
  , Tuple "sefazesconsultoreconomia" [ 2022 ]
  , Tuple "sefazmtfiscal" [ 2023 ]
  , Tuple "sefazmtfiscaltarde" [ 2023 ]
  , Tuple "sefinroauditor" [ 2018 ]
  , Tuple "sefinrocontador" [ 2018 ]
  , Tuple "sefinrotecnico" [ 2018 ]
  , Tuple "sefmgauditor" [ 2023 ]
  , Tuple "sefmgauditoria" [ 2023 ]
  , Tuple "sefmgtributacao" [ 2023 ]
  , Tuple "segepmaauxiliar" [ 2012 ]
  , Tuple "segepmadelegado" [ 2012 ]
  , Tuple "segepmaescrivao" [ 2012 ]
  , Tuple "segepmainvestigador" [ 2012 ]
  , Tuple "segepmasoldado" [ 2012 ]
  , Tuple "sejapmaagente" [ 2013 ]
  , Tuple "semadassistente" [ 2022 ]
  , Tuple "semadassistente30h" [ 2022 ]
  , Tuple "semadcondutor" [ 2022 ]
  , Tuple "semadmedico" [ 2022 ]
  , Tuple "semadmotolancia" [ 2022 ]
  , Tuple "semusniagente" [ 2025 ]
  , Tuple "semusnijuridico" [ 2025 ]
  , Tuple "senadoadvogado" [ 2022 ]
  , Tuple "senadoanalista" [ 2022 ]
  , Tuple "senadoanalistacontabil" [ 2022 ]
  , Tuple "senadoanalistaprocesso" [ 2022 ]
  , Tuple "senadoconsultorcivil" [ 2022 ]
  , Tuple "senadoconsultorconstitucional" [ 2022 ]
  , Tuple "senadoconsultordh" [ 2022 ]
  , Tuple "senadoconsultoreconomico" [ 2022 ]
  , Tuple "senadoconsultorfinanceiro" [ 2022 ]
  , Tuple "senadoconsultorpenal" [ 2022 ]
  , Tuple "senadoconsultorprevidencia" [ 2022 ]
  , Tuple "senadoconsultorpronunciamentos" [ 2022 ]
  , Tuple "senadoconsultortrabalho" [ 2022 ]
  , Tuple "senadoconsultortributario" [ 2022 ]
  , Tuple "senadopolicial" [ 2022 ]
  , Tuple "senadoredacao" [ 2022 ]
  , Tuple "seplagniteroianalista" [ 2018 ]
  , Tuple "seplagniteroiauditor" [ 2018 ]
  , Tuple "seplagniteroicontroladoria" [ 2018 ]
  , Tuple "seplagniteroigovernanca" [ 2018 ]
  , Tuple "seplagniteroiinovacao" [ 2018 ]
  , Tuple "seplagniteroiintegridade" [ 2018 ]
  , Tuple "seplagniteroipoliticas" [ 2018 ]
  , Tuple "seplagniteroiprocessos" [ 2018 ]
  , Tuple "seplagniteroiti" [ 2018 ]
  , Tuple "sepogroanalista" [ 2017 ]
  , Tuple "sepogroespecialista" [ 2017 ]
  , Tuple "sepogroformacaoanalista" [ 2018 ]
  , Tuple "sepogroformacaoanalistati" [ 2018 ]
  , Tuple "sepogroformacaoespecialista" [ 2018 ]
  , Tuple "sepogroformacaotecnico" [ 2018 ]
  , Tuple "sepogroformacaotecnicoti" [ 2018 ]
  , Tuple "sepogrotecnico" [ 2017 ]
  , Tuple "sepogrotecnicoti" [ 2017 ]
  , Tuple "sesmtadministrador" [ 2024 ]
  , Tuple "sesmtadvogado" [ 2024 ]
  , Tuple "sesmtcontador" [ 2024 ]
  , Tuple "sesmtestatistico" [ 2024 ]
  , Tuple "sesmttecnico" [ 2024 ]
  , Tuple "sestoadministrador" [ 2026 ]
  , Tuple "sestoassistente" [ 2026 ]
  , Tuple "sestoexecutivo" [ 2026 ]
  , Tuple "sestogestor" [ 2026 ]
  , Tuple "sjcadministracao" [ 2025 ]
  , Tuple "sjcagente" [ 2023 ]
  , Tuple "sjcanalista" [ 2024 ]
  , Tuple "sjcanalistaadm" [ 2024 ]
  , Tuple "sjcanalistacontabil" [ 2024 ]
  , Tuple "sjcanalistadireito" [ 2024 ]
  , Tuple "sjcanalistasaude" [ 2025 ]
  , Tuple "sjcassistente" [ 2024, 2025 ]
  , Tuple "sjcauditor" [ 2024 ]
  , Tuple "sjccontabeis" [ 2025 ]
  , Tuple "sjcprocurador" [ 2024 ]
  , Tuple "sjcprofessor" [ 2026 ]
  , Tuple "sjcprofessori" [ 2023 ]
  , Tuple "sjcprofessorii" [ 2023 ]
  , Tuple "sjcsaudeanalista" [ 2023 ]
  , Tuple "sjcsaudetecnico" [ 2023 ]
  , Tuple "sjcservicos" [ 2024 ]
  , Tuple "sjctecnico" [ 2024 ]
  , Tuple "sjctecnicosaude" [ 2025 ]
  , Tuple "smespprofessor" [ 2023 ]
  , Tuple "smespprofessorinfantil" [ 2023 ]
  , Tuple "smfcuiabaauditor" [ 2024 ]
  , Tuple "smfcuiabadireito" [ 2024 ]
  , Tuple "smfcuiabagestao" [ 2024 ]
  , Tuple "smfrjanalista" [ 2023 ]
  , Tuple "smfrjanalistafinanceiro" [ 2023 ]
  , Tuple "smfrjfiscal" [ 2023 ]
  , Tuple "smfrjfiscaltributario" [ 2023 ]
  , Tuple "sspamassistente" [ 2015, 2022 ]
  , Tuple "sspamtecnico" [ 2015, 2022 ]
  , Tuple "stnauditor" [ 2024 ]
  , Tuple "stnauditorcontabil" [ 2024 ]
  , Tuple "stnauditorcontratacoes" [ 2024 ]
  , Tuple "stnauditoreconomia" [ 2024 ]
  , Tuple "sudeneadministracao" [ 2013 ]
  , Tuple "sudeneagente" [ 2013 ]
  , Tuple "sudenecontador" [ 2013 ]
  , Tuple "sudenecontrole" [ 2013 ]
  , Tuple "sudeneestatistico" [ 2013 ]
  , Tuple "sudenejuridico" [ 2013 ]
  , Tuple "tceamauditor" [ 2021 ]
  , Tuple "tceamauditorgov" [ 2021 ]
  , Tuple "tceamauditormpc" [ 2021 ]
  , Tuple "tcebaanalista" [ 2013 ]
  , Tuple "tcebaauditor" [ 2023 ]
  , Tuple "tceesauditor" [ 2023 ]
  , Tuple "tceesconselheiro" [ 2023 ]
  , Tuple "tcegocontabil" [ 2024 ]
  , Tuple "tcegocontrole" [ 2024 ]
  , Tuple "tcegojuridico" [ 2024 ]
  , Tuple "tcepaadministracao" [ 2024 ]
  , Tuple "tcepaatuaria" [ 2024 ]
  , Tuple "tcepaauxiliartecnico" [ 2024 ]
  , Tuple "tcepacontador" [ 2024 ]
  , Tuple "tcepadados" [ 2024 ]
  , Tuple "tcepaeconomia" [ 2024 ]
  , Tuple "tcepafiscalcontabil" [ 2024 ]
  , Tuple "tcepafiscaldireito" [ 2024 ]
  , Tuple "tcepagestao" [ 2024 ]
  , Tuple "tcepajuridico" [ 2024 ]
  , Tuple "tcepeanalista" [ 2025, 2026 ]
  , Tuple "tcepeauditor" [ 2025 ]
  , Tuple "tcepegestao" [ 2025, 2026 ]
  , Tuple "tcepejulgamento" [ 2025 ]
  , Tuple "tcepeprocurador" [ 2025 ]
  , Tuple "tcepiassistente" [ 2021 ]
  , Tuple "tcepiauditor" [ 2021, 2025 ]
  , Tuple "tcerjauditor" [ 2015 ]
  , Tuple "tcerranalista" [ 2025 ]
  , Tuple "tcerratuarial" [ 2025 ]
  , Tuple "tcerrauditor" [ 2025 ]
  , Tuple "tcerrconselheiro" [ 2025 ]
  , Tuple "tcerrcontabeis" [ 2025 ]
  , Tuple "tcerrdados" [ 2025 ]
  , Tuple "tcerrjuridicas" [ 2025 ]
  , Tuple "tcerrtecnico" [ 2025 ]
  , Tuple "tcescadministracao" [ 2026 ]
  , Tuple "tcescatuaria" [ 2026 ]
  , Tuple "tcesccontabil" [ 2026 ]
  , Tuple "tcescdireito" [ 2026 ]
  , Tuple "tcesceconomia" [ 2026 ]
  , Tuple "tcescti" [ 2026 ]
  , Tuple "tceseanalista" [ 2015 ]
  , Tuple "tcespagente" [ 2023 ]
  , Tuple "tcespauxiliar" [ 2023 ]
  , Tuple "tcetoanalista" [ 2022 ]
  , Tuple "tcetoanalistacontabil" [ 2022 ]
  , Tuple "tcetoanalistadireito" [ 2022 ]
  , Tuple "tcetoanalistaletras" [ 2022 ]
  , Tuple "tcetoassistente" [ 2022 ]
  , Tuple "tcetoauditor" [ 2022 ]
  , Tuple "tcetoauditoradministracao" [ 2022 ]
  , Tuple "tcetoauditorcontabil" [ 2022 ]
  , Tuple "tcetoauditordireito" [ 2022 ]
  , Tuple "tcmspadministracao" [ 2015 ]
  , Tuple "tcmspcontabil" [ 2015 ]
  , Tuple "tcmspeconomia" [ 2015 ]
  , Tuple "tcmspformacao" [ 2015, 2016, 2017, 2023 ]
  , Tuple "tcmspjuridico" [ 2015 ]
  , Tuple "tcuauditor" [ 2022 ]
  , Tuple "tjalanalista" [ 2018 ]
  , Tuple "tjalestatistico" [ 2018 ]
  , Tuple "tjaloficial" [ 2018 ]
  , Tuple "tjaltecnico" [ 2018 ]
  , Tuple "tjamadministrador" [ 2013 ]
  , Tuple "tjamadvogado" [ 2013 ]
  , Tuple "tjamanalista" [ 2013 ]
  , Tuple "tjamassistente" [ 2013 ]
  , Tuple "tjamassistentetecnico" [ 2013 ]
  , Tuple "tjamauxiliar" [ 2013 ]
  , Tuple "tjamjuiz" [ 2013 ]
  , Tuple "tjamoficial" [ 2013 ]
  , Tuple "tjapadministrador" [ 2024 ]
  , Tuple "tjapanalista" [ 2024 ]
  , Tuple "tjapcontador" [ 2024 ]
  , Tuple "tjapcontrole" [ 2024 ]
  , Tuple "tjapestatistico" [ 2024 ]
  , Tuple "tjapjuiz" [ 2022 ]
  , Tuple "tjapmandados" [ 2024 ]
  , Tuple "tjaptecnico" [ 2024 ]
  , Tuple "tjbaanalistaadm" [ 2015 ]
  , Tuple "tjbaanalistaadministracao" [ 2015 ]
  , Tuple "tjbaanalistajud" [ 2015 ]
  , Tuple "tjbacontador" [ 2015 ]
  , Tuple "tjbaescrevente" [ 2015 ]
  , Tuple "tjbaestatistico" [ 2015 ]
  , Tuple "tjbatecnicoadm" [ 2015 ]
  , Tuple "tjcejuiz" [ 2025 ]
  , Tuple "tjcetecnico" [ 2019 ]
  , Tuple "tjcetecnicoadm" [ 2019 ]
  , Tuple "tjdft" [ 2022 ]
  , Tuple "tjdftadministracao" [ 2022 ]
  , Tuple "tjdftcontador" [ 2022 ]
  , Tuple "tjdftdados" [ 2022 ]
  , Tuple "tjdftestatistico" [ 2022 ]
  , Tuple "tjdftoficial" [ 2022 ]
  , Tuple "tjdfttecnico" [ 2022 ]
  , Tuple "tjescartorios" [ 2025 ]
  , Tuple "tjescartoriosprovimento" [ 2025 ]
  , Tuple "tjesjuiz" [ 2023 ]
  , Tuple "tjgoadministrador" [ 2014 ]
  , Tuple "tjgoanalista" [ 2014 ]
  , Tuple "tjgoapoio" [ 2014 ]
  , Tuple "tjgocontador" [ 2014 ]
  , Tuple "tjgojuiz" [ 2023, 2026 ]
  , Tuple "tjgooficial" [ 2014 ]
  , Tuple "tjmsanalista" [ 2022, 2024, 2026 ]
  , Tuple "tjmsanalistameio" [ 2024 ]
  , Tuple "tjmscartorios" [ 2026 ]
  , Tuple "tjmscartoriosremocao" [ 2026 ]
  , Tuple "tjmscontador" [ 2024 ]
  , Tuple "tjmsestatistico" [ 2024 ]
  , Tuple "tjmsjuiz" [ 2023, 2025 ]
  , Tuple "tjmtadministracao" [ 2024 ]
  , Tuple "tjmtanalista" [ 2024 ]
  , Tuple "tjmtcontador" [ 2024 ]
  , Tuple "tjmtjuiz" [ 2024 ]
  , Tuple "tjmtoficial" [ 2024 ]
  , Tuple "tjmttecnico" [ 2024 ]
  , Tuple "tjpejuiz" [ 2022, 2024, 2026 ]
  , Tuple "tjpiadministrativo" [ 2015 ]
  , Tuple "tjpiauditor" [ 2015 ]
  , Tuple "tjpicontador" [ 2015 ]
  , Tuple "tjpiescrivao" [ 2015 ]
  , Tuple "tjpijudicial" [ 2015 ]
  , Tuple "tjpioficial" [ 2015 ]
  , Tuple "tjprjuiz" [ 2021, 2023, 2026 ]
  , Tuple "tjrjanalista" [ 2026 ]
  , Tuple "tjrjassistente" [ 2014 ]
  , Tuple "tjrjcomissario" [ 2014, 2026 ]
  , Tuple "tjrjcontador" [ 2026 ]
  , Tuple "tjrjoficial" [ 2014, 2026 ]
  , Tuple "tjrjtecnico" [ 2014, 2026 ]
  , Tuple "tjrnanalista" [ 2023 ]
  , Tuple "tjrncontador" [ 2023 ]
  , Tuple "tjrnoficial" [ 2023 ]
  , Tuple "tjrntecnico" [ 2023 ]
  , Tuple "tjroadministrador" [ 2015 ]
  , Tuple "tjrocontador" [ 2015 ]
  , Tuple "tjroeconomista" [ 2015 ]
  , Tuple "tjroestatistico" [ 2015 ]
  , Tuple "tjrooficial" [ 2015 ]
  , Tuple "tjrotecnico" [ 2015 ]
  , Tuple "tjrradvogado" [ 2024 ]
  , Tuple "tjrranalista" [ 2024 ]
  , Tuple "tjrrcontador" [ 2024 ]
  , Tuple "tjrrestatistico" [ 2024 ]
  , Tuple "tjrrtecnico" [ 2024 ]
  , Tuple "tjrsanalista" [ 2025 ]
  , Tuple "tjrsanalistajud" [ 2025 ]
  , Tuple "tjrsoficial" [ 2020 ]
  , Tuple "tjrstecnico" [ 2025 ]
  , Tuple "tjscanalista" [ 2015, 2018 ]
  , Tuple "tjscanalistaadm" [ 2024 ]
  , Tuple "tjscanalistajuridico" [ 2018, 2024 ]
  , Tuple "tjsccartorios" [ 2021 ]
  , Tuple "tjsccartoriosremocao" [ 2021 ]
  , Tuple "tjscjuiz" [ 2022, 2024, 2025 ]
  , Tuple "tjscjuiz2" [ 2024 ]
  , Tuple "tjscoficial" [ 2018, 2024 ]
  , Tuple "tjscoficialinfancia" [ 2018 ]
  , Tuple "tjsctecnico" [ 2015, 2018, 2024 ]
  , Tuple "tjseanalista" [ 2023 ]
  , Tuple "tjsecartorios" [ 2023 ]
  , Tuple "tjsecartoriosremocao" [ 2023 ]
  , Tuple "tjseestatistico" [ 2023 ]
  , Tuple "tjsejuiz" [ 2024 ]
  , Tuple "tjsetecnico" [ 2023 ]
  , Tuple "tjtocontador" [ 2022 ]
  , Tuple "tjtoinformatica" [ 2022 ]
  , Tuple "tjtojuiz" [ 2025 ]
  , Tuple "tjtotecnico" [ 2022 ]
  , Tuple "trf1administrativo" [ 2024 ]
  , Tuple "trf1agente" [ 2024 ]
  , Tuple "trf1contador" [ 2024 ]
  , Tuple "trf1dados" [ 2024 ]
  , Tuple "trf1inspetor" [ 2024 ]
  , Tuple "trf1judiciaria" [ 2024 ]
  , Tuple "trf1juiz" [ 2025 ]
  , Tuple "trf1juiz2" [ 2023 ]
  , Tuple "trf1oficial" [ 2024 ]
  , Tuple "trf1tecnico" [ 2024 ]
  , Tuple "trf1tecnicocontabil" [ 2024 ]
  , Tuple "trf2juiz" [ 2026 ]
  , Tuple "trf3juiz" [ 2025 ]
  , Tuple "trf5juiz" [ 2025 ]
  , Tuple "trf6juiz" [ 2025 ]
  , Tuple "trt13" [ 2022 ]
  , Tuple "trt13analistaadm" [ 2022 ]
  , Tuple "trt13contador" [ 2022 ]
  , Tuple "trt13estatistico" [ 2022 ]
  , Tuple "trt13oficial" [ 2022 ]
  , Tuple "trt13policial" [ 2022 ]
  , Tuple "trt13tecnico" [ 2022 ]
  , Tuple "trt16" [ 2022 ]
  , Tuple "trt16analista" [ 2022 ]
  , Tuple "trt16contador" [ 2022 ]
  , Tuple "trt16estatistico" [ 2022 ]
  , Tuple "trt16oficial" [ 2022 ]
  , Tuple "trt16tecnico" [ 2022 ]
  , Tuple "trt24administrativo" [ 2025 ]
  , Tuple "trt24analista" [ 2025 ]
  , Tuple "trt24contabilidade" [ 2025 ]
  , Tuple "trt24estatistica" [ 2025 ]
  , Tuple "trt24oficial" [ 2025 ]
  , Tuple "trt24tecnico" [ 2025 ]
  , Tuple "trtscadministrativo" [ 2017 ]
  , Tuple "trtscanalista" [ 2017 ]
  , Tuple "trtscoficial" [ 2017 ]
  , Tuple "trtsctecnico" [ 2017 ]
  , Tuple "vitoriaanalista" [ 2024 ]
  , Tuple "vitoriaauditor" [ 2024 ]
  , Tuple "vitoriaauditorcontabil" [ 2024 ]
  , Tuple "vitoriaauditorjuridico" [ 2024 ]
  , Tuple "vitoriacontador" [ 2024 ]
  , Tuple "vitoriaestatistico" [ 2024 ]
  , Tuple "vitoriaguarda" [ 2024 ]
  , Tuple "vitoriaprocurador" [ 2024 ]
  , Tuple "vitoriaprofessor" [ 2024 ]
  ]

fundatecYears :: Map String (Array Int)
fundatecYears = Map.fromFoldable
  [ Tuple "agergsadvogado" [ 2022 ]
  , Tuple "agergsauxadministrador" [ 2022 ]
  , Tuple "agergscontador" [ 2022 ]
  , Tuple "agergseconomista" [ 2022 ]
  , Tuple "aguadeivotiadvogado" [ 2024 ]
  , Tuple "aguadeivotiagenteadm" [ 2023 ]
  , Tuple "aguadeivotiagenteoper" [ 2023 ]
  , Tuple "aguadeivoticontador" [ 2023 ]
  , Tuple "aguadeivotitecnicocont" [ 2023 ]
  , Tuple "aguasantaagenteendemias" [ 2024 ]
  , Tuple "aguasantaassistsocial" [ 2024 ]
  , Tuple "aguasantamotorista" [ 2024 ]
  , Tuple "agudoagenteendemias" [ 2026 ]
  , Tuple "agudocontador" [ 2026 ]
  , Tuple "agudofiscalambiental" [ 2026 ]
  , Tuple "agudofiscaltributos" [ 2026 ]
  , Tuple "alrsadministrador" [ 2018, 2024 ]
  , Tuple "alrsagentelegislativo" [ 2018 ]
  , Tuple "alrsagentepolicia" [ 2024 ]
  , Tuple "alrsconsultor" [ 2024 ]
  , Tuple "alrscontador" [ 2018, 2024 ]
  , Tuple "alrsprocurador" [ 2018, 2024 ]
  , Tuple "alrstecnicolegislativo" [ 2018, 2024 ]
  , Tuple "araricaagenteadm" [ 2024 ]
  , Tuple "araricaagentepatrimonio" [ 2024 ]
  , Tuple "araricacontador" [ 2024 ]
  , Tuple "araricadesenhista" [ 2024 ]
  , Tuple "araricaprocurador" [ 2024 ]
  , Tuple "arroiosaladvogado" [ 2024 ]
  , Tuple "arroiosalagenteadm" [ 2024 ]
  , Tuple "arroiosalagenteendemias" [ 2024 ]
  , Tuple "arroiosalauxiliaradm" [ 2024 ]
  , Tuple "arroiosalcontador" [ 2024 ]
  , Tuple "arroiosalcontrolador" [ 2024 ]
  , Tuple "arroiosaleletricista" [ 2024 ]
  , Tuple "arroiosaltecnicocontabil" [ 2024 ]
  , Tuple "bagealmoxarife" [ 2024 ]
  , Tuple "bageatendenteinfantil" [ 2020 ]
  , Tuple "bageauditor" [ 2020 ]
  , Tuple "bageauditorinterno" [ 2024 ]
  , Tuple "bageauxiliaradm" [ 2020, 2024 ]
  , Tuple "bagecalceteiro" [ 2020 ]
  , Tuple "bagecontador" [ 2020, 2024 ]
  , Tuple "bageengseguranca" [ 2024 ]
  , Tuple "bagefiscaltributos" [ 2020, 2024 ]
  , Tuple "bagegeomensor" [ 2020 ]
  , Tuple "bageguardacivil" [ 2024 ]
  , Tuple "bageguardamunicipal" [ 2020 ]
  , Tuple "bagemotoristaviatura" [ 2024 ]
  , Tuple "bageprofadministracao" [ 2020 ]
  , Tuple "bageprofdireito" [ 2020 ]
  , Tuple "bageronda" [ 2024 ]
  , Tuple "balnpinhalrsadvogado" [ 2023 ]
  , Tuple "balnpinhalrsassistente" [ 2023 ]
  , Tuple "balnpinhalrsauxiliar" [ 2023 ]
  , Tuple "balnpinhalrscontador" [ 2023 ]
  , Tuple "balnpinhalrscontrole" [ 2023 ]
  , Tuple "balnpinhalrsfiscaltrib" [ 2023 ]
  , Tuple "balnpinhalrsoperario" [ 2023 ]
  , Tuple "balnpinhalrsorientador" [ 2023 ]
  , Tuple "balnpinhalrsprofessor" [ 2023 ]
  , Tuple "barradosulcmauxiliar" [ 2024 ]
  , Tuple "barradosulcmtecnico" [ 2024 ]
  , Tuple "barradosulscadvogado" [ 2024 ]
  , Tuple "barradosulsccontabil" [ 2024 ]
  , Tuple "barradosulsccontrole" [ 2024 ]
  , Tuple "barradosulscfiscal" [ 2024 ]
  , Tuple "barradosulscfiscalfaz" [ 2024 ]
  , Tuple "barradosulsclicitacoes" [ 2024 ]
  , Tuple "barradosulscpessoas" [ 2024 ]
  , Tuple "bentorsagentetributario" [ 2026 ]
  , Tuple "bentorscontador" [ 2026 ]
  , Tuple "bentorseletricista" [ 2026 ]
  , Tuple "bentorsfiscalobras" [ 2026 ]
  , Tuple "bentorsfiscaltributario" [ 2026 ]
  , Tuple "bentorstecnicocontabil" [ 2026 ]
  , Tuple "bentorstecnicotributario" [ 2026 ]
  , Tuple "bentorstesoureiro" [ 2026 ]
  , Tuple "bomjesusrsassistente" [ 2026 ]
  , Tuple "bomjesusrsauxiliar" [ 2026 ]
  , Tuple "bomjesusrsfiscal" [ 2026 ]
  , Tuple "bomjesusrsoficial" [ 2026 ]
  , Tuple "bomjesusrstecnico" [ 2026 ]
  , Tuple "bragarsagente" [ 2023 ]
  , Tuple "bragarsauditor" [ 2023 ]
  , Tuple "bragarsoficial" [ 2023 ]
  , Tuple "bragarsprocurador" [ 2023 ]
  , Tuple "bragarsservicos" [ 2023 ]
  , Tuple "bragarstesoureiro" [ 2023 ]
  , Tuple "brdeadministrador" [ 2023, 2025 ]
  , Tuple "brdeassistente" [ 2023, 2025 ]
  , Tuple "brdecontador" [ 2023, 2025 ]
  , Tuple "brdedireito" [ 2023, 2025 ]
  , Tuple "brdeeconomista" [ 2023, 2025 ]
  , Tuple "buricarscontrole" [ 2023 ]
  , Tuple "buricarsmotorista" [ 2023 ]
  , Tuple "buricarsoperador" [ 2023 ]
  , Tuple "buricarsprocurador" [ 2023 ]
  , Tuple "buricarsprofessorartes" [ 2023 ]
  , Tuple "buricarstecnicocontabil" [ 2023 ]
  , Tuple "cacapavarsadvogado" [ 2021 ]
  , Tuple "cacapavarsagente" [ 2021 ]
  , Tuple "cacapavarsauxiliar" [ 2021 ]
  , Tuple "cacapavarsprofessor" [ 2021 ]
  , Tuple "cacapavarstecnico" [ 2021 ]
  , Tuple "campobomrsassistente" [ 2019, 2023 ]
  , Tuple "campobomrsauxiliar" [ 2019 ]
  , Tuple "campobomrscontador" [ 2019, 2023 ]
  , Tuple "campobomrscozinha" [ 2019, 2023 ]
  , Tuple "campobomrsmanutencao" [ 2019, 2023 ]
  , Tuple "campobomrsprocurador" [ 2019, 2023 ]
  , Tuple "campobomrstecnico" [ 2019, 2023 ]
  , Tuple "campobomrstesouraria" [ 2019 ]
  , Tuple "campobomrstesoureiro" [ 2019 ]
  , Tuple "campobomrstransito" [ 2019 ]
  , Tuple "camposborgesrsassistente" [ 2019 ]
  , Tuple "camposborgesrsmecanico" [ 2019 ]
  , Tuple "camposborgesrsmotorista" [ 2019 ]
  , Tuple "camposborgesrsoficial" [ 2019 ]
  , Tuple "capaocanoarsadvogado" [ 2019 ]
  , Tuple "capaocanoarsagente" [ 2019 ]
  , Tuple "capaocanoarsfiscal" [ 2019 ]
  , Tuple "capaocanoarsinstalador" [ 2019 ]
  , Tuple "capaocanoarsreceita" [ 2019 ]
  , Tuple "capaocanoarstecnicoadm" [ 2019 ]
  , Tuple "capaocanoarstecnicocont" [ 2019 ]
  , Tuple "capivarirsadvogado" [ 2024 ]
  , Tuple "capivarirsagenteadm" [ 2024 ]
  , Tuple "capivarirsauditortrib" [ 2024 ]
  , Tuple "capivarirscontador" [ 2024 ]
  , Tuple "capivarirscontrole" [ 2024 ]
  , Tuple "capivarirsservicos" [ 2024 ]
  , Tuple "capivarirstecnicorh" [ 2024 ]
  , Tuple "capivarirstesoureiro" [ 2024 ]
  , Tuple "carlosbarbosarsauditor" [ 2024 ]
  , Tuple "carlosbarbosarscontador" [ 2024 ]
  , Tuple "carlosbarbosarsenferm" [ 2024 ]
  , Tuple "carlosbarbosarsproc" [ 2024 ]
  , Tuple "caursadministrador" [ 2023 ]
  , Tuple "caursassessorjuridico" [ 2023 ]
  , Tuple "caursassistente" [ 2023 ]
  , Tuple "caurscontador" [ 2023 ]
  , Tuple "caursfinanceiro" [ 2023 ]
  , Tuple "ceasarsadministrador" [ 2022 ]
  , Tuple "ceasarsadvogado" [ 2022 ]
  , Tuple "ceasarsagronomo" [ 2022 ]
  , Tuple "ceasarscontador" [ 2022 ]
  , Tuple "ceasarsteccontabil" [ 2022 ]
  , Tuple "ceeedadministrador" [ 2010 ]
  , Tuple "ceeedadvogado" [ 2010 ]
  , Tuple "ceeedassistentecomercial" [ 2010 ]
  , Tuple "ceeedassistenteservicos" [ 2010 ]
  , Tuple "ceeedcontador" [ 2010 ]
  , Tuple "ceeedeconomista" [ 2010 ]
  , Tuple "ceeedtecnicocontabil" [ 2010 ]
  , Tuple "ceeedteleatendimento" [ 2010 ]
  , Tuple "cerrograndecmdiretor" [ 2025 ]
  , Tuple "cerrograndersagente" [ 2025 ]
  , Tuple "cerrograndersauditor" [ 2025 ]
  , Tuple "cerrogranderscontador" [ 2025 ]
  , Tuple "cerrograndersmonitor" [ 2025 ]
  , Tuple "cerrograndersoficial" [ 2025 ]
  , Tuple "cerrograndersprocurador" [ 2025 ]
  , Tuple "chuirsadvogado" [ 2019 ]
  , Tuple "chuirsagenteadm" [ 2019 ]
  , Tuple "chuirscontador" [ 2019 ]
  , Tuple "chuirscontroleinterno" [ 2019 ]
  , Tuple "chuirscoveiro" [ 2019 ]
  , Tuple "chuirsfiscaltributos" [ 2019 ]
  , Tuple "chuirsmonitor" [ 2019 ]
  , Tuple "cmbragarsprocurador" [ 2023 ]
  , Tuple "cmbragarsservente" [ 2023 ]
  , Tuple "cmbragarstecnico" [ 2023 ]
  , Tuple "cmimbersadvogado" [ 2020 ]
  , Tuple "cmimbersassistenteadm" [ 2020 ]
  , Tuple "cmimbersrh" [ 2020 ]
  , Tuple "cmimbersservicosgerais" [ 2020 ]
  , Tuple "cmimberstecnicocontabil" [ 2020 ]
  , Tuple "congonhinhaspradvogado" [ 2019 ]
  , Tuple "congonhinhaspragente" [ 2019 ]
  , Tuple "congonhinhasprconstrucao" [ 2019 ]
  , Tuple "congonhinhasprcontador" [ 2019 ]
  , Tuple "congonhinhasprfiscal" [ 2019 ]
  , Tuple "coqueiralmgadvogado" [ 2024 ]
  , Tuple "coqueiralmgauxiliar" [ 2024 ]
  , Tuple "coqueiralmgauxiliar2" [ 2024 ]
  , Tuple "coqueiralmgcontador" [ 2024 ]
  , Tuple "coqueiralmgfiscal" [ 2024 ]
  , Tuple "cordilheiracmanalista" [ 2026 ]
  , Tuple "cordilheiracmprocurador" [ 2026 ]
  , Tuple "cordilheirascagentesaude" [ 2026 ]
  , Tuple "cordilheirascanalistarh" [ 2026 ]
  , Tuple "cordilheirascfiscal" [ 2026 ]
  , Tuple "coronelbicacorsagente" [ 2024 ]
  , Tuple "coronelbicacorscontador" [ 2024 ]
  , Tuple "coronelbicacorscontrole" [ 2024 ]
  , Tuple "coronelbicacorseducacion" [ 2019 ]
  , Tuple "coronelbicacorsfiscal" [ 2024 ]
  , Tuple "coronelbicacorsinfantil" [ 2024 ]
  , Tuple "coronelbicacorsmerendeir" [ 2019, 2024 ]
  , Tuple "coronelbicacorsmotorista" [ 2019, 2024 ]
  , Tuple "coronelbicacorspreviden" [ 2019, 2024 ]
  , Tuple "coronelbicacorsprocura" [ 2019, 2024 ]
  , Tuple "coronelbicacorssaude" [ 2019 ]
  , Tuple "crarsadministrador" [ 2026 ]
  , Tuple "crarsadvogado" [ 2026 ]
  , Tuple "crarsauxiliar" [ 2026 ]
  , Tuple "crarsauxiliaradm" [ 2021 ]
  , Tuple "crarscontador" [ 2026 ]
  , Tuple "crarsfiscal" [ 2021, 2026 ]
  , Tuple "crarsrecursoshumanos" [ 2026 ]
  , Tuple "crefrsadministrador" [ 2026 ]
  , Tuple "crefrsadvogado" [ 2026 ]
  , Tuple "crefrsauxiliar" [ 2026 ]
  , Tuple "crefrscontador" [ 2026 ]
  , Tuple "crefrsfiscal" [ 2026 ]
  , Tuple "cremersassistente" [ 2024 ]
  , Tuple "cremerscontabil" [ 2024 ]
  , Tuple "cremersfiscal" [ 2024 ]
  , Tuple "cremersprocurador" [ 2024 ]
  , Tuple "crfrsadvogado" [ 2024 ]
  , Tuple "crfrsagenteadm" [ 2024 ]
  , Tuple "crfrsassistenterh" [ 2024 ]
  , Tuple "crfrscontador" [ 2024 ]
  , Tuple "criciumascauditor" [ 2024 ]
  , Tuple "criciumascfiscaltributos" [ 2024 ]
  , Tuple "criciumaschigienizador" [ 2024 ]
  , Tuple "criciumascmanutencao" [ 2024 ]
  , Tuple "criciumascprocurador" [ 2024 ]
  , Tuple "criciumascsocial" [ 2024 ]
  , Tuple "criciumasctecnico" [ 2024 ]
  , Tuple "crmvrsadministrativoa" [ 2011 ]
  , Tuple "crmvrsadministrativob" [ 2011 ]
  , Tuple "crmvrsadministrativod" [ 2011 ]
  , Tuple "crmvrsadvogado" [ 2011 ]
  , Tuple "crmvrsalmoxarife" [ 2011 ]
  , Tuple "crmvrsauxiliarcontabil" [ 2011 ]
  , Tuple "crmvrsauxiliarfinanceiro" [ 2011 ]
  , Tuple "crmvrsauxiliarpatrimonio" [ 2011 ]
  , Tuple "crmvrstecnicocontabil" [ 2011 ]
  , Tuple "crprsadministrador" [ 2019 ]
  , Tuple "crprsassistente" [ 2026 ]
  , Tuple "crprsassistenteadm" [ 2019 ]
  , Tuple "crprscontador" [ 2019, 2026 ]
  , Tuple "crprsteccontabil" [ 2019 ]
  , Tuple "crprstecnico" [ 2026 ]
  , Tuple "crqprauxiliar" [ 2023 ]
  , Tuple "crqprcontador" [ 2023 ]
  , Tuple "crqprfiscal" [ 2023 ]
  , Tuple "crqprjuridico" [ 2023 ]
  , Tuple "crqprtecnico" [ 2023 ]
  , Tuple "cruzaltarsadministrador" [ 2024 ]
  , Tuple "cruzaltarsagenteii" [ 2024 ]
  , Tuple "cruzaltarsagenteiii" [ 2024 ]
  , Tuple "cruzaltarsagentetransito" [ 2024 ]
  , Tuple "cruzaltarsauxiliar" [ 2024 ]
  , Tuple "cruzaltarscontador" [ 2024 ]
  , Tuple "cruzaltarsfiscambiental" [ 2024 ]
  , Tuple "cruzaltarsfiscavaliador" [ 2024 ]
  , Tuple "cruzaltarsprocurador" [ 2024 ]
  , Tuple "cruzaltarsprofinfantil" [ 2024 ]
  , Tuple "cruzaltarsteccontabil" [ 2024 ]
  , Tuple "cruzaltarstesouraria" [ 2024 ]
  , Tuple "cruzaltarstesoureiro" [ 2024 ]
  , Tuple "cruzaltensersagricola" [ 2024 ]
  , Tuple "cruzaltensersatendente" [ 2024 ]
  , Tuple "cruzaltenserscontrole" [ 2024 ]
  , Tuple "cruzaltensersmerendeira" [ 2024 ]
  , Tuple "cruzaltensersprocurador" [ 2024 ]
  , Tuple "cruzaltensersservicos" [ 2024 ]
  , Tuple "cruzaltensersvigilante" [ 2024 ]
  , Tuple "dompedritorsagente" [ 2023 ]
  , Tuple "dompedritorsauxiliar" [ 2023 ]
  , Tuple "dompedritorscontador" [ 2023 ]
  , Tuple "dompedritorsprocurador" [ 2023 ]
  , Tuple "dompedritorstecnico" [ 2023 ]
  , Tuple "eldoradorsadministrador" [ 2018 ]
  , Tuple "eldoradorsatendente" [ 2018 ]
  , Tuple "eldoradorsauxiliar" [ 2018 ]
  , Tuple "eldoradorscontador" [ 2018 ]
  , Tuple "eldoradorsmotorista" [ 2018 ]
  , Tuple "eldoradorstesoureiro" [ 2018 ]
  , Tuple "eletrocaradministrador" [ 2023 ]
  , Tuple "eletrocaradvogado" [ 2023 ]
  , Tuple "eletrocarcontador" [ 2023 ]
  , Tuple "eletrocareconomista" [ 2023 ]
  , Tuple "eletrocareletrotecnico" [ 2023 ]
  , Tuple "eletrocaroficialadm" [ 2023 ]
  , Tuple "eletrocarteccontabil" [ 2023 ]
  , Tuple "erechimprevtecnico" [ 2022 ]
  , Tuple "erechimrsadministrador" [ 2022 ]
  , Tuple "erechimrsassistente" [ 2022 ]
  , Tuple "erechimrsassistentesup" [ 2022 ]
  , Tuple "erechimrsauditorfiscal" [ 2022 ]
  , Tuple "erechimrsauxiliar" [ 2022 ]
  , Tuple "erechimrseletricista" [ 2022 ]
  , Tuple "erechimrsprocurador" [ 2022 ]
  , Tuple "erechimrsprofessor" [ 2022 ]
  , Tuple "erechimrstecnicocontabil" [ 2022 ]
  , Tuple "erechimrstecnicopatrim" [ 2022 ]
  , Tuple "erechimrstecnicotributos" [ 2022 ]
  , Tuple "erechimrstesoureiro" [ 2022 ]
  , Tuple "espumosorsagente" [ 2023 ]
  , Tuple "espumosorscontador" [ 2023 ]
  , Tuple "espumosorscontrole" [ 2023 ]
  , Tuple "espumosorsmotorista" [ 2023 ]
  , Tuple "estacaorsagentesaude" [ 2025 ]
  , Tuple "estacaorsanalista" [ 2025 ]
  , Tuple "estacaorscontador" [ 2025 ]
  , Tuple "estacaorsfiscal" [ 2025 ]
  , Tuple "estacaorsprofessor" [ 2025 ]
  , Tuple "estanciarsagente" [ 2025 ]
  , Tuple "estanciarsassistente" [ 2025 ]
  , Tuple "estanciarsauxiliar" [ 2025 ]
  , Tuple "estanciarstesoureiro" [ 2025 ]
  , Tuple "estanciavelharsagente" [ 2020 ]
  , Tuple "estanciavelharsassistsoc" [ 2020 ]
  , Tuple "estanciavelharsauxiliar" [ 2020 ]
  , Tuple "estanciavelharsoperac" [ 2020 ]
  , Tuple "estanciavelharstecnico" [ 2020 ]
  , Tuple "estanciavelharstelefone" [ 2020 ]
  , Tuple "estanciavelharstesouro" [ 2020 ]
  , Tuple "esteiorsadvogado" [ 2022 ]
  , Tuple "esteiorsanalista" [ 2022 ]
  , Tuple "esteiorsassistente" [ 2022 ]
  , Tuple "esteiorsauditorfiscal" [ 2022 ]
  , Tuple "esteiorscontador" [ 2022 ]
  , Tuple "esteiorsguarda" [ 2022 ]
  , Tuple "esteiorsmecanico" [ 2022 ]
  , Tuple "esteiorssepultador" [ 2022 ]
  , Tuple "estrelavelharsagente" [ 2026 ]
  , Tuple "estrelavelharscontador" [ 2026 ]
  , Tuple "estrelavelharscontrole" [ 2026 ]
  , Tuple "estrelavelharsmotorista" [ 2026 ]
  , Tuple "estrelavelharsoperador" [ 2026 ]
  , Tuple "farroupilharsadm" [ 2023 ]
  , Tuple "farroupilharsagente" [ 2023 ]
  , Tuple "farroupilharsauditor" [ 2023 ]
  , Tuple "farroupilharscontador" [ 2023 ]
  , Tuple "farroupilharscontrole" [ 2023 ]
  , Tuple "farroupilharsengenheiro" [ 2023 ]
  , Tuple "farroupilharsjuridico" [ 2023 ]
  , Tuple "farroupilharsprocurador" [ 2023 ]
  , Tuple "farroupilharsredutor" [ 2023 ]
  , Tuple "farroupilharstecnico" [ 2023 ]
  , Tuple "faxinalrsagentefiscal" [ 2019 ]
  , Tuple "faxinalrsalmoxarife" [ 2019 ]
  , Tuple "faxinalrsauxiliar" [ 2019 ]
  , Tuple "faxinalrseletricista" [ 2019 ]
  , Tuple "faxinalrsfiscal" [ 2019 ]
  , Tuple "faxinalrsoperario" [ 2019 ]
  , Tuple "fmscanoasrsauxiliar" [ 2021 ]
  , Tuple "fmscanoasrscontabil" [ 2021 ]
  , Tuple "fmscanoasrscontador" [ 2021 ]
  , Tuple "fmscanoasrstecnico" [ 2021 ]
  , Tuple "fozpragentefiscal" [ 2018 ]
  , Tuple "fozpragentesaude" [ 2018 ]
  , Tuple "fozpranalista" [ 2018 ]
  , Tuple "fozprarquiteto" [ 2018 ]
  , Tuple "fozprauxiliarturismo" [ 2018 ]
  , Tuple "fozpreducacaofisica" [ 2018 ]
  , Tuple "fozprfiscaltributos" [ 2018 ]
  , Tuple "fozprmotorista" [ 2018 ]
  , Tuple "fozproperador" [ 2018 ]
  , Tuple "getuliovargasrsauxiliar" [ 2026 ]
  , Tuple "getuliovargasrscontabil" [ 2026 ]
  , Tuple "getuliovargasrscontrole" [ 2026 ]
  , Tuple "getuliovargasrsescola" [ 2026 ]
  , Tuple "getuliovargasrslavador" [ 2026 ]
  , Tuple "getuliovargasrsoficial" [ 2026 ]
  , Tuple "ghcadministrador" [ 2025 ]
  , Tuple "ghcadvogado" [ 2025 ]
  , Tuple "ghcauditoria" [ 2025 ]
  , Tuple "ghcauxiliar" [ 2025 ]
  , Tuple "ghccontador" [ 2025 ]
  , Tuple "ghcgestaohospitalar" [ 2025 ]
  , Tuple "ghcgestaopessoas" [ 2025 ]
  , Tuple "giruarsauditorfiscal" [ 2024 ]
  , Tuple "giruarsauxiliaradm" [ 2022 ]
  , Tuple "giruarscontador" [ 2024 ]
  , Tuple "giruarscontroleinterno" [ 2022 ]
  , Tuple "giruarsencanador" [ 2022 ]
  , Tuple "giruarsfiscalambiente" [ 2022 ]
  , Tuple "giruarsfiscalposturas" [ 2024 ]
  , Tuple "giruarsfiscaltributario" [ 2024 ]
  , Tuple "giruarsprocurador" [ 2022 ]
  , Tuple "giruarsprofartes" [ 2022 ]
  , Tuple "giruarsprofespecial" [ 2022 ]
  , Tuple "giruarstecnicocontabil" [ 2024 ]
  , Tuple "gramadorsadvogado" [ 2019 ]
  , Tuple "gramadorsadvogadoi" [ 2019 ]
  , Tuple "gramadorsauditor" [ 2019 ]
  , Tuple "gramadorsauxiliar" [ 2019 ]
  , Tuple "gramadorsauxiliarturismo" [ 2019 ]
  , Tuple "gramadorscontador" [ 2019 ]
  , Tuple "gramadorscozinheira" [ 2019 ]
  , Tuple "gramadorstesoureiro" [ 2019 ]
  , Tuple "gramadoturassistente" [ 2019 ]
  , Tuple "gramadoturtesoureiro" [ 2019 ]
  , Tuple "gravatairsagenteadm" [ 2026 ]
  , Tuple "gravatairseconomista" [ 2026 ]
  , Tuple "gravatairseletrotecnico" [ 2026 ]
  , Tuple "gravatairsposturas" [ 2026 ]
  , Tuple "ibaramarsalmoxarife" [ 2023 ]
  , Tuple "ibaramarsdentista" [ 2023 ]
  , Tuple "ibaramarsfazendario" [ 2023 ]
  , Tuple "ibaramarsgari" [ 2023 ]
  , Tuple "ibaramarsoficialadm" [ 2023 ]
  , Tuple "ibaramarsoperador" [ 2023 ]
  , Tuple "ibaramarssecretario" [ 2023 ]
  , Tuple "ibaramarstesoureiro" [ 2023 ]
  , Tuple "ifamgestaofinanceira" [ 2025 ]
  , Tuple "ifamgestaopublica" [ 2025 ]
  , Tuple "ifamtecnicocontabil" [ 2025 ]
  , Tuple "ifapadministrador" [ 2024 ]
  , Tuple "ifapassistenteadm" [ 2024 ]
  , Tuple "ifapcontador" [ 2024 ]
  , Tuple "ifaptecnicocontabil" [ 2024 ]
  , Tuple "ifcadministrador" [ 2023 ]
  , Tuple "ifcagronomo" [ 2026 ]
  , Tuple "ifcassistenteadm" [ 2023, 2026 ]
  , Tuple "ifcassistentealuno" [ 2023 ]
  , Tuple "ifcauditor" [ 2023 ]
  , Tuple "ifcprofadministracao" [ 2026 ]
  , Tuple "ifctecnicocontabil" [ 2023 ]
  , Tuple "ifscassistenteadm" [ 2024 ]
  , Tuple "ifscassistentesocial" [ 2024 ]
  , Tuple "ifscprofartes" [ 2024 ]
  , Tuple "ifsctecnicocontabil" [ 2024 ]
  , Tuple "ifsertaopeadministrador" [ 2025 ]
  , Tuple "ifsertaopeassistente" [ 2025 ]
  , Tuple "ifsertaopeprofadm" [ 2025 ]
  , Tuple "imbersadvogado" [ 2025 ]
  , Tuple "imbersagente" [ 2020 ]
  , Tuple "imbersagenteadm" [ 2025 ]
  , Tuple "imbersassistentefiscal" [ 2020 ]
  , Tuple "imbersassistentesocial" [ 2020 ]
  , Tuple "imbersauditor" [ 2020 ]
  , Tuple "imbersauditorbloco2" [ 2020 ]
  , Tuple "imbersauditorfiscal" [ 2025 ]
  , Tuple "imbersauxcozinheiro" [ 2020, 2025 ]
  , Tuple "imbersauxdisciplina" [ 2020 ]
  , Tuple "imbersauxhigienizacao" [ 2020 ]
  , Tuple "imbersauxinfantil" [ 2020 ]
  , Tuple "imbersbiblioteca" [ 2025 ]
  , Tuple "imberscadastrador" [ 2020 ]
  , Tuple "imberscontador" [ 2020, 2025 ]
  , Tuple "imberscontinuo" [ 2020 ]
  , Tuple "imberscoveiro" [ 2020 ]
  , Tuple "imberscozinheiro" [ 2020, 2025 ]
  , Tuple "imberscuidadorsocial" [ 2020 ]
  , Tuple "imbersengenheirocivil" [ 2020 ]
  , Tuple "imbersexecucaofiscal" [ 2020, 2025 ]
  , Tuple "imbersfiscalambiental" [ 2020, 2025 ]
  , Tuple "imbersfiscalizacao" [ 2025 ]
  , Tuple "imbersfiscalobras" [ 2020 ]
  , Tuple "imberslicenciamento" [ 2025 ]
  , Tuple "imbersmanutencao" [ 2020, 2025 ]
  , Tuple "imbersmarceneiro" [ 2020 ]
  , Tuple "imbersmecanico" [ 2020 ]
  , Tuple "imbersmedico" [ 2020 ]
  , Tuple "imbersmotorista" [ 2020, 2025 ]
  , Tuple "imbersnutricionista" [ 2020 ]
  , Tuple "imberspedreiro" [ 2020, 2025 ]
  , Tuple "imberspintor" [ 2020 ]
  , Tuple "imberspulverizador" [ 2020, 2025 ]
  , Tuple "imbersrecepcionista" [ 2020 ]
  , Tuple "imberssecretario" [ 2020 ]
  , Tuple "imbersservente" [ 2020 ]
  , Tuple "imberssupervisor" [ 2020 ]
  , Tuple "imberssupervisorescolar" [ 2025 ]
  , Tuple "imberstecnicocontabil" [ 2025 ]
  , Tuple "imberstelefonista" [ 2020 ]
  , Tuple "imberstesoureiro" [ 2020 ]
  , Tuple "imesfadministrador" [ 2019 ]
  , Tuple "imesfassessorjuridico" [ 2019 ]
  , Tuple "imesfassistente" [ 2019 ]
  , Tuple "imesfcontador" [ 2019 ]
  , Tuple "imesfendemias" [ 2019 ]
  , Tuple "imesftecnicocontabil" [ 2019 ]
  , Tuple "iomerescagente" [ 2023 ]
  , Tuple "iomeresccontador" [ 2023 ]
  , Tuple "iomeresccontrolador" [ 2023 ]
  , Tuple "iomeresccoordenador" [ 2023 ]
  , Tuple "iomerescfiscaltributos" [ 2023 ]
  , Tuple "iomeresclicitacoes" [ 2023 ]
  , Tuple "iomerescpsicopedagogo" [ 2023 ]
  , Tuple "iomerescrh" [ 2023 ]
  , Tuple "iomerescservicosgerais" [ 2023 ]
  , Tuple "iomeresctesouraria" [ 2023 ]
  , Tuple "ipamcaxiasagente" [ 2026 ]
  , Tuple "ipamcaxiascontador" [ 2026 ]
  , Tuple "ipamcaxiastecnicocontab" [ 2026 ]
  , Tuple "ipbsadministrador" [ 2024 ]
  , Tuple "ipeprevadministracao" [ 2026 ]
  , Tuple "ipeprevassistente" [ 2026 ]
  , Tuple "ipeprevatuario" [ 2026 ]
  , Tuple "ipeprevcontabeis" [ 2026 ]
  , Tuple "ipeprevdireito" [ 2026 ]
  , Tuple "ipepreveconomia" [ 2026 ]
  , Tuple "ipeprevsecretariado" [ 2026 ]
  , Tuple "itaararsagente" [ 2024 ]
  , Tuple "itaararsagenteauxiliar" [ 2024 ]
  , Tuple "itaararsassessor" [ 2024 ]
  , Tuple "itaararscontador" [ 2024 ]
  , Tuple "itaararsoperador" [ 2024 ]
  , Tuple "itaararstecnicocontab" [ 2024 ]
  , Tuple "ivorarsauxiliar" [ 2026 ]
  , Tuple "ivorarscontroleinterno" [ 2026 ]
  , Tuple "ivorarseletricista" [ 2026 ]
  , Tuple "ivotirsadvogado" [ 2021 ]
  , Tuple "ivotirsagente" [ 2021 ]
  , Tuple "ivotirsagentefazendario" [ 2021 ]
  , Tuple "ivotirsalmoxarife" [ 2021 ]
  , Tuple "ivotirscontador" [ 2021 ]
  , Tuple "ivotirsgestorrh" [ 2021 ]
  , Tuple "ivotirsmotorista" [ 2021 ]
  , Tuple "ivotirsprofessor" [ 2021 ]
  , Tuple "ivotirsprofessorcie" [ 2021 ]
  , Tuple "ivotirssecretario" [ 2021 ]
  , Tuple "ivotirstecnicocontabil" [ 2021 ]
  , Tuple "jarirsagente" [ 2024 ]
  , Tuple "jarirsauxiliar" [ 2024 ]
  , Tuple "jarirscontador" [ 2024 ]
  , Tuple "jarirsfiscaltributario" [ 2024 ]
  , Tuple "jarirsmotorista" [ 2024 ]
  , Tuple "jarirsoperario" [ 2024 ]
  , Tuple "limeiraspanalista" [ 2023 ]
  , Tuple "limeiraspassistente" [ 2023 ]
  , Tuple "limeiraspcoveiro" [ 2023 ]
  , Tuple "limeiraspguardavidas" [ 2023 ]
  , Tuple "limeiraspprocurador" [ 2023 ]
  , Tuple "limeiraspzoonoses" [ 2023 ]
  , Tuple "londrinapradministrador" [ 2024 ]
  , Tuple "londrinapragente" [ 2024 ]
  , Tuple "londrinaprauditor" [ 2024 ]
  , Tuple "londrinaprcontador" [ 2024 ]
  , Tuple "londrinaprfiscal" [ 2024 ]
  , Tuple "londrinaprtecnico" [ 2024 ]
  , Tuple "macambararsagente" [ 2019 ]
  , Tuple "macambararsauditinterno" [ 2019 ]
  , Tuple "macambararsauditorfiscal" [ 2019 ]
  , Tuple "macambararscontabilista" [ 2019 ]
  , Tuple "macambararseletricista" [ 2019 ]
  , Tuple "macambararsmecanico" [ 2019 ]
  , Tuple "macambararsoperario" [ 2019 ]
  , Tuple "macambararsprocurador" [ 2019 ]
  , Tuple "maraursagente" [ 2025 ]
  , Tuple "maraursauditor" [ 2025 ]
  , Tuple "maraurscontador" [ 2025 ]
  , Tuple "maraursmotorista" [ 2025 ]
  , Tuple "montebelorsauxiliar" [ 2022 ]
  , Tuple "montebelorscontabil" [ 2022 ]
  , Tuple "montebelorsfiscal" [ 2022 ]
  , Tuple "montebelorsmotorista" [ 2022 ]
  , Tuple "montebelorssaude" [ 2022 ]
  , Tuple "novacandelariarsagente" [ 2026 ]
  , Tuple "novacandelariarsauditor" [ 2026 ]
  , Tuple "novacandelariarsmotor" [ 2026 ]
  , Tuple "novacandelariarsoperador" [ 2026 ]
  , Tuple "novacandelariarsoperario" [ 2026 ]
  , Tuple "novacandelariarssecret" [ 2026 ]
  , Tuple "novapalmarsagente" [ 2020 ]
  , Tuple "novapalmarscarpinteiro" [ 2020 ]
  , Tuple "novapalmarscontabil" [ 2020 ]
  , Tuple "novapalmarscontador" [ 2020 ]
  , Tuple "novasantaritarsadvogado" [ 2023 ]
  , Tuple "novasantaritarsalmox" [ 2023 ]
  , Tuple "novasantaritarsauxiliar" [ 2023 ]
  , Tuple "novasantaritarscontabil" [ 2023 ]
  , Tuple "novasantaritarscontador" [ 2023 ]
  , Tuple "novasantaritarsmotor" [ 2023 ]
  , Tuple "novocabraisrsagente" [ 2023 ]
  , Tuple "novocabraisrscontador" [ 2023 ]
  , Tuple "novocabraisrscontrole" [ 2023 ]
  , Tuple "novocabraisrseletricista" [ 2023 ]
  , Tuple "novocabraisrsmonitor" [ 2023 ]
  , Tuple "novocabraisrstecnico" [ 2023 ]
  , Tuple "novohamburgorsadvogado" [ 2026 ]
  , Tuple "novohamburgorsassistente" [ 2026 ]
  , Tuple "novohamburgorsauditor" [ 2026 ]
  , Tuple "novohamburgorscontador" [ 2026 ]
  , Tuple "palhocasccontador" [ 2026 ]
  , Tuple "palhocasccontrole" [ 2026 ]
  , Tuple "palhocasctecnico" [ 2026 ]
  , Tuple "palmeiramissoesagente" [ 2023 ]
  , Tuple "palmeiramissoescontador" [ 2019 ]
  , Tuple "palmeiramissoescontrole" [ 2019 ]
  , Tuple "palmeiramissoescozinha" [ 2019 ]
  , Tuple "palmeiramissoeseletro" [ 2023 ]
  , Tuple "palmeiramissoesfiscal" [ 2019 ]
  , Tuple "palmeiramissoesmecanico" [ 2023 ]
  , Tuple "palmeiramissoesmonitor" [ 2019 ]
  , Tuple "palmeiramissoesprocura" [ 2023 ]
  , Tuple "palmeiramissoestributos" [ 2023 ]
  , Tuple "panambirscontador" [ 2024 ]
  , Tuple "panambirsfiscal" [ 2024 ]
  , Tuple "panambirsmotorista" [ 2024 ]
  , Tuple "panambirsprocurador" [ 2024 ]
  , Tuple "panambirstransito" [ 2024 ]
  , Tuple "paraisosulrsagente" [ 2022 ]
  , Tuple "paraisosulrscontrole" [ 2022 ]
  , Tuple "paraisosulrsfiscal" [ 2022 ]
  , Tuple "paraisosulrsleiturista" [ 2022 ]
  , Tuple "paraisosulrsoperario" [ 2022 ]
  , Tuple "passofundorsadmin" [ 2024 ]
  , Tuple "passofundorscontador" [ 2024 ]
  , Tuple "passofundorsprocurador" [ 2024 ]
  , Tuple "passofundorstransito" [ 2024 ]
  , Tuple "passosobradorscontabil" [ 2024 ]
  , Tuple "passosobradorscontador" [ 2024 ]
  , Tuple "passosobradorsfazendario" [ 2024 ]
  , Tuple "passosobradorslegisl" [ 2024 ]
  , Tuple "passosobradorsprocurador" [ 2024 ]
  , Tuple "passosobradorssemae" [ 2024 ]
  , Tuple "paulobentorsagente" [ 2024 ]
  , Tuple "paulobentorsagenteesp" [ 2024 ]
  , Tuple "paulobentorsartifice" [ 2024 ]
  , Tuple "paulobentorscontador" [ 2024 ]
  , Tuple "paulobentorscontinuo" [ 2024 ]
  , Tuple "paulobentorscontrole" [ 2024 ]
  , Tuple "paulobentorsfiscal" [ 2024 ]
  , Tuple "paulobentorsservente" [ 2024 ]
  , Tuple "paulobentorstecnico" [ 2024 ]
  , Tuple "pinheiropretoscagente" [ 2019 ]
  , Tuple "pinheiropretosclicitacao" [ 2019 ]
  , Tuple "pinheiropretoscmotorista" [ 2019 ]
  , Tuple "pinheiropretosctecnico" [ 2019 ]
  , Tuple "policiapenalrsadm" [ 2026 ]
  , Tuple "policiapenalrscontabeis" [ 2026 ]
  , Tuple "policiapenalrsdireito" [ 2026 ]
  , Tuple "policiapenalrsestat" [ 2026 ]
  , Tuple "policiapenalrspolicial" [ 2026 ]
  , Tuple "policiapenalrstecnico" [ 2026 ]
  , Tuple "portomauarsagronomo" [ 2025 ]
  , Tuple "portomauarsarquiteto" [ 2019 ]
  , Tuple "portomauarsauxiliar" [ 2019 ]
  , Tuple "portomauarscontrole" [ 2025 ]
  , Tuple "portomauarsoficial" [ 2019, 2025 ]
  , Tuple "portomauarsoperario" [ 2025 ]
  , Tuple "prevesteioadvogado" [ 2024 ]
  , Tuple "prevesteioassistente" [ 2024 ]
  , Tuple "prevesteiocontador" [ 2024 ]
  , Tuple "prevesteiogestor" [ 2024 ]
  , Tuple "prevesteiotecnico" [ 2024 ]
  , Tuple "procergsadministracao" [ 2023 ]
  , Tuple "procergsadvogado" [ 2023 ]
  , Tuple "procergsanalista" [ 2025 ]
  , Tuple "procergsassistente" [ 2025 ]
  , Tuple "procergscontabilidade" [ 2023 ]
  , Tuple "quatroirmaosrsadm" [ 2023 ]
  , Tuple "quatroirmaosrsauxiliar" [ 2023 ]
  , Tuple "quatroirmaosrscontabil" [ 2023 ]
  , Tuple "quatroirmaosrscontrole" [ 2023 ]
  , Tuple "quatroirmaosrsoperario" [ 2023 ]
  , Tuple "quatroirmaosrsrh" [ 2023 ]
  , Tuple "rolantersagenteadm" [ 2023 ]
  , Tuple "rolantersatendente" [ 2023 ]
  , Tuple "rolantersauxcontabil" [ 2023 ]
  , Tuple "rolantersfinancas" [ 2023 ]
  , Tuple "rolantersfiscaltrib" [ 2023 ]
  , Tuple "saaevicosaajudanteadm" [ 2024 ]
  , Tuple "saaevicosacontabil" [ 2024 ]
  , Tuple "saaevicosaprocurador" [ 2024 ]
  , Tuple "saltojacuirsauditor" [ 2024 ]
  , Tuple "saltojacuirscontador" [ 2019, 2024 ]
  , Tuple "saltojacuirscontrole" [ 2024 ]
  , Tuple "saltojacuirsgestorrh" [ 2024 ]
  , Tuple "saltojacuirsoficialadm" [ 2019, 2024 ]
  , Tuple "saltojacuirsoperador" [ 2019, 2024 ]
  , Tuple "saltojacuirsprocurador" [ 2019, 2024 ]
  , Tuple "samaecnovosanalista" [ 2026 ]
  , Tuple "samaecnovosassistadm" [ 2026 ]
  , Tuple "samaecnovosauxadm" [ 2026 ]
  , Tuple "samaecnovosauxoper" [ 2026 ]
  , Tuple "samaecnovosoperador" [ 2026 ]
  , Tuple "santoaugustorsadvogado" [ 2020 ]
  , Tuple "santoaugustorsauditor" [ 2020 ]
  , Tuple "santoaugustorsauxcozinha" [ 2020 ]
  , Tuple "santoaugustorsauxodonto" [ 2020 ]
  , Tuple "santoaugustorscompras" [ 2024 ]
  , Tuple "santoaugustorscontador" [ 2020 ]
  , Tuple "santoaugustorscontrole" [ 2024 ]
  , Tuple "santoaugustorsencanador" [ 2024 ]
  , Tuple "santoaugustorsmonitor" [ 2024 ]
  , Tuple "santoaugustorsoficialadm" [ 2020 ]
  , Tuple "santoaugustorsoperario" [ 2020 ]
  , Tuple "santoaugustorsrecepcao" [ 2024 ]
  , Tuple "santoaugustorsservente" [ 2024 ]
  , Tuple "santoaugustorstecrh" [ 2024 ]
  , Tuple "santoaugustorstesoureiro" [ 2020, 2024 ]
  , Tuple "saofrpaularsauditor" [ 2023 ]
  , Tuple "saofrpaularsfiscal" [ 2023 ]
  , Tuple "saofrpaularsjuridico" [ 2023 ]
  , Tuple "saofrpaularsoperador" [ 2023 ]
  , Tuple "saomartinhocmtesoureiro" [ 2024 ]
  , Tuple "saomartinhorsagente" [ 2024 ]
  , Tuple "saomartinhorsagenteadm" [ 2022 ]
  , Tuple "saomartinhorsajudante" [ 2024 ]
  , Tuple "saomartinhorsassistadm" [ 2026 ]
  , Tuple "saomartinhorsauxiliar" [ 2024 ]
  , Tuple "saomartinhorscontador" [ 2026 ]
  , Tuple "saomartinhorscontrole" [ 2026 ]
  , Tuple "saomartinhorsdomestica" [ 2022, 2026 ]
  , Tuple "saomartinhorsfiscaltrib" [ 2022 ]
  , Tuple "saomartinhorsmanutencao" [ 2024 ]
  , Tuple "saomartinhorsmotorista" [ 2022, 2026 ]
  , Tuple "saomartinhorsprocurador" [ 2022 ]
  , Tuple "saomartinhorssecretario" [ 2022 ]
  , Tuple "saomartinhorsteccontabil" [ 2022, 2026 ]
  , Tuple "saomartinhorstecnico" [ 2024 ]
  , Tuple "saomartinhoserrarscontador" [ 2024 ]
  , Tuple "sapucaiarsadministrador" [ 2023 ]
  , Tuple "sapucaiarsadvogado" [ 2023 ]
  , Tuple "sapucaiarscontador" [ 2023 ]
  , Tuple "sapucaiarsmotorista" [ 2023 ]
  , Tuple "sapucaiarstecnico" [ 2023 ]
  , Tuple "sapucaiarstributario" [ 2023 ]
  , Tuple "sapucaiarsurbanismo" [ 2023 ]
  , Tuple "seberirsagente" [ 2019 ]
  , Tuple "seberirscontrolador" [ 2019 ]
  , Tuple "seberirsdomestica" [ 2019 ]
  , Tuple "seberirsoficial" [ 2019 ]
  , Tuple "segredorsassistente" [ 2024 ]
  , Tuple "segredorsauxiliar" [ 2024 ]
  , Tuple "segredorsmonitor" [ 2024 ]
  , Tuple "simaescadministrador" [ 2024 ]
  , Tuple "simaescadvogado" [ 2024 ]
  , Tuple "simaescagente" [ 2024 ]
  , Tuple "simaescanalista" [ 2024 ]
  , Tuple "simaescauxiliar" [ 2024 ]
  , Tuple "simaesccontador" [ 2024 ]
  , Tuple "simaescobras" [ 2024 ]
  , Tuple "simaescrh" [ 2024 ]
  , Tuple "soledadersapoio" [ 2025 ]
  , Tuple "soledaderscontador" [ 2025 ]
  , Tuple "soledaderscontrole" [ 2025 ]
  , Tuple "soledadersoficial" [ 2025 ]
  , Tuple "soledadersprocurador" [ 2025 ]
  , Tuple "soledaderstecnico" [ 2025 ]
  , Tuple "soledaderstesoureiro" [ 2025 ]
  , Tuple "soledaderstributario" [ 2025 ]
  , Tuple "spggrsadministrador" [ 2022 ]
  , Tuple "spggrscontador" [ 2022 ]
  , Tuple "spggrseconomista" [ 2022 ]
  , Tuple "spggrsestatistico" [ 2022 ]
  , Tuple "spggrsgestao" [ 2022 ]
  , Tuple "spggrsjuridico" [ 2022 ]
  , Tuple "spggrsmedico" [ 2023 ]
  , Tuple "susepersagente" [ 2022 ]
  , Tuple "suseperscontabeis" [ 2022 ]
  , Tuple "susepersdireito" [ 2022 ]
  , Tuple "susepersestatistica" [ 2022 ]
  , Tuple "suseperstecnico" [ 2022 ]
  , Tuple "tangaramtadministrador" [ 2025 ]
  , Tuple "tangaramtagente" [ 2025 ]
  , Tuple "tangaramtajudante" [ 2025 ]
  , Tuple "tangaramtalimentacao" [ 2025 ]
  , Tuple "tangaramtauditor" [ 2025 ]
  , Tuple "tangaramtborracheiro" [ 2025 ]
  , Tuple "tangaramtcontador" [ 2025 ]
  , Tuple "tangaramtcontrolador" [ 2025 ]
  , Tuple "tangaramtfiscal" [ 2025 ]
  , Tuple "tangaramtgestaoeduc" [ 2025 ]
  , Tuple "tangaramtprocurador" [ 2025 ]
  , Tuple "tangaramtrh" [ 2025 ]
  , Tuple "tapejararsadministrador" [ 2023 ]
  , Tuple "tapejararsagente" [ 2023 ]
  , Tuple "tapejararsatendente" [ 2023 ]
  , Tuple "tapejararscontador" [ 2023 ]
  , Tuple "tapejararscozinheiro" [ 2023 ]
  , Tuple "tapejararstributario" [ 2023 ]
  , Tuple "taquarucursagente" [ 2024 ]
  , Tuple "taquarucursauxiliar" [ 2024 ]
  , Tuple "taquarucurscontador" [ 2024 ]
  , Tuple "taquarucurseletricista" [ 2024 ]
  , Tuple "taquarucursenfermagem" [ 2024 ]
  , Tuple "taquarucursoperario" [ 2024 ]
  , Tuple "taquarucurstesoureiro" [ 2024 ]
  , Tuple "tramandairsassistente" [ 2021 ]
  , Tuple "tramandairsauxiliar" [ 2021 ]
  , Tuple "tramandairscontador" [ 2021 ]
  , Tuple "tramandairsguarda" [ 2021 ]
  , Tuple "tramandairsoficial" [ 2021 ]
  , Tuple "tramandairspatrimonio" [ 2021 ]
  , Tuple "tramandairsprocurador" [ 2021 ]
  , Tuple "tramandairsprofessor" [ 2021 ]
  , Tuple "tramandairssecretario" [ 2021 ]
  , Tuple "tramandairstesoureiro" [ 2021 ]
  , Tuple "tramandairstributos" [ 2021 ]
  , Tuple "trespalmeirasrsagente" [ 2019 ]
  , Tuple "trespalmeirasrsassist" [ 2019 ]
  , Tuple "trespalmeirasrseletric" [ 2019 ]
  , Tuple "tunasrsagenteadm" [ 2022 ]
  , Tuple "tunasrsagentecamara" [ 2022 ]
  , Tuple "tunasrscontabil" [ 2022 ]
  , Tuple "tunasrsfarmaceutico" [ 2022 ]
  , Tuple "tunasrsmotorista" [ 2022 ]
  , Tuple "tupandirsagenteadm" [ 2018 ]
  , Tuple "tupandirsfiscal" [ 2018 ]
  , Tuple "tupandirsmotorista" [ 2018 ]
  , Tuple "tupandirsservente" [ 2018 ]
  , Tuple "tuparendirsatendente" [ 2021 ]
  , Tuple "tuparendirscontador" [ 2021 ]
  , Tuple "tuparendirscontrole" [ 2021 ]
  , Tuple "tuparendirsfiscal" [ 2021 ]
  , Tuple "tuparendirsobras" [ 2021 ]
  , Tuple "tuparendirsprocurador" [ 2021 ]
  , Tuple "uergsagenteadm" [ 2024 ]
  , Tuple "uergsbibliotecario" [ 2024 ]
  , Tuple "ufcspaassistente" [ 2024 ]
  , Tuple "ufcspacontador" [ 2024 ]
  , Tuple "ufcspatecnicocontabil" [ 2024 ]
  , Tuple "ufrgsarquivista" [ 2025 ]
  , Tuple "ufrgsassistente" [ 2025 ]
  , Tuple "ufrgscontador" [ 2025 ]
  , Tuple "ufrgsestatistico" [ 2025 ]
  , Tuple "ufrgstecnicocontabil" [ 2025 ]
  , Tuple "vacariarsadvogado" [ 2020 ]
  , Tuple "vacariarsagenteadm" [ 2020 ]
  , Tuple "vacariarsauxiliar" [ 2020 ]
  , Tuple "vacariarsauxiliaradm" [ 2020 ]
  , Tuple "vacariarscarpinteiro" [ 2020 ]
  , Tuple "vacariarscontador" [ 2020 ]
  , Tuple "vacariarscontrolador" [ 2020 ]
  , Tuple "vacariarslicitacoes" [ 2020 ]
  , Tuple "vacariarsmerendeira" [ 2020 ]
  , Tuple "vacariarsmotorista" [ 2020 ]
  , Tuple "vacariarsoperador" [ 2020 ]
  , Tuple "vacariarsprocurador" [ 2020 ]
  , Tuple "vacariarstecnicocontabil" [ 2020 ]
  , Tuple "venancioairesrsjuridico" [ 2025 ]
  , Tuple "venancioairesrsproc" [ 2025 ]
  , Tuple "venancioairesrsrh" [ 2025 ]
  , Tuple "venancioairesrstecnico" [ 2025 ]
  , Tuple "viamaorsadvogado" [ 2022 ]
  , Tuple "viamaorsatuario" [ 2022 ]
  , Tuple "viamaorsauxiliar" [ 2022 ]
  , Tuple "viamaorscontador" [ 2022 ]
  , Tuple "viamaorseptvadvogado" [ 2022 ]
  , Tuple "viamaorseptvcontador" [ 2022 ]
  , Tuple "viamaorsfiscalsaude" [ 2022 ]
  , Tuple "viamaorsfiscaltributario" [ 2022 ]
  , Tuple "viamaorsguarda" [ 2022 ]
  , Tuple "viamaorsinfraestrutura" [ 2022 ]
  , Tuple "viamaorslicitacoes" [ 2022 ]
  , Tuple "vistagaucharsagente" [ 2023 ]
  , Tuple "vistagaucharscontador" [ 2023 ]
  , Tuple "vistagaucharsoficial" [ 2023 ]
  , Tuple "vistagaucharsservente" [ 2023 ]
  , Tuple "xangrilarsassistente" [ 2025 ]
  , Tuple "xangrilarscadastro" [ 2025 ]
  , Tuple "xangrilarscontabil" [ 2025 ]
  , Tuple "xangrilarscontador" [ 2025 ]
  , Tuple "xangrilarsprofessor" [ 2025 ]
  , Tuple "xangrilarstributario" [ 2025 ]
  ]

ibadeYears :: Map String (Array Int)
ibadeYears = Map.fromFoldable
  [ Tuple "acrelandiaacagenteendemias" [ 2022 ]
  , Tuple "acrelandiaaceducadorfisico" [ 2022 ]
  , Tuple "acrelandiaacprocurador" [ 2022 ]
  , Tuple "agerromagenteadministrativo" [ 2025 ]
  , Tuple "agerromfiscalregulacao" [ 2025 ]
  , Tuple "altoalegreparecisagentetrib" [ 2025 ]
  , Tuple "altoalegreparecisauditorfiscal" [ 2025 ]
  , Tuple "altoalegreroagente" [ 2026 ]
  , Tuple "altoalegreroauditor" [ 2026 ]
  , Tuple "altoalegrerocontrolador" [ 2026 ]
  , Tuple "altoalegrerocoveiro" [ 2026 ]
  , Tuple "andreazzaroagenteadm" [ 2020 ]
  , Tuple "andreazzaroauditor" [ 2020 ]
  , Tuple "andreazzaroportaria" [ 2020 ]
  , Tuple "aracruzesacupunturista" [ 2019 ]
  , Tuple "aracruzesagentesaude" [ 2019 ]
  , Tuple "aracruzesauditoradministrativo" [ 2019 ]
  , Tuple "aracruzesauditorcontabil" [ 2019 ]
  , Tuple "aracruzesauxiliarsaudebucal" [ 2019 ]
  , Tuple "aracruzescontroleanimal" [ 2019 ]
  , Tuple "aracruzesinstrutorlibras" [ 2019 ]
  , Tuple "aracruzesinterpretelibras" [ 2019 ]
  , Tuple "aracruzesmedicocardiologista" [ 2019 ]
  , Tuple "aracruzesprofessorciencias" [ 2019 ]
  , Tuple "barrafranciscoesfiscalposturas" [ 2026 ]
  , Tuple "barrafranciscoesmotorista" [ 2026 ]
  , Tuple "barrasaofranciscoesguarda" [ 2022 ]
  , Tuple "barrasfranciscoesagenteprocon" [ 2022 ]
  , Tuple "barrasfranciscoesanalistati" [ 2022 ]
  , Tuple "barrasfranciscoesauditorfiscal" [ 2022 ]
  , Tuple "barrasfranciscoesauditorinterno" [ 2022 ]
  , Tuple "barrasfranciscoescontador" [ 2022 ]
  , Tuple "barrasfranciscoesfiscalposturas" [ 2022 ]
  , Tuple "barrasfranciscoesprocurador" [ 2022 ]
  , Tuple "barrasfranciscoesprotecaosocial" [ 2022 ]
  , Tuple "barrasfranciscoessupervisor" [ 2022 ]
  , Tuple "cariacicaesguarda" [ 2020 ]
  , Tuple "casteloesapoioescolar" [ 2025 ]
  , Tuple "casteloesauditor" [ 2025 ]
  , Tuple "casteloescontador" [ 2025 ]
  , Tuple "casteloesfiscalobras" [ 2025 ]
  , Tuple "casteloesfiscaltributos" [ 2025 ]
  , Tuple "casteloesoperadoradm" [ 2025 ]
  , Tuple "casteloesprocurador" [ 2025 ]
  , Tuple "casteloesprofessor" [ 2025 ]
  , Tuple "casteloessecretarioescolar" [ 2025 ]
  , Tuple "cauroarquiteto" [ 2026 ]
  , Tuple "cauroauxiliar" [ 2026 ]
  , Tuple "cbmcetenente" [ 2018, 2020 ]
  , Tuple "cisdesteanalista" [ 2024 ]
  , Tuple "cisdesteassistente" [ 2024 ]
  , Tuple "cisdesteauxiliar" [ 2024 ]
  , Tuple "cisdesteauxiliarfarmacia" [ 2024 ]
  , Tuple "cisdestecontador" [ 2024 ]
  , Tuple "cisdesteenfermeiro" [ 2024 ]
  , Tuple "cisdesteenfermeirotrabalho" [ 2024 ]
  , Tuple "cisdesteoperadorfrota" [ 2024 ]
  , Tuple "cisdestetecnicoenfermagem" [ 2024 ]
  , Tuple "cisdestetecnicoseguranca" [ 2024 ]
  , Tuple "cmacrelandiaacanalista" [ 2022 ]
  , Tuple "cmacrelandiaacauxiliar" [ 2022 ]
  , Tuple "cmacrelandiaaccontador" [ 2022 ]
  , Tuple "cmacrelandiaacpregoeiro" [ 2022 ]
  , Tuple "cmacrelandiaacprocurador" [ 2022 ]
  , Tuple "cmacrelandiaacservicosgerais" [ 2022 ]
  , Tuple "cmcacoalrobracal" [ 2018 ]
  , Tuple "cmcacoalrointerpretelibras" [ 2018 ]
  , Tuple "cmcacoalromanutencao" [ 2018 ]
  , Tuple "cmcacoalrotecnicoinformatica" [ 2018 ]
  , Tuple "cmjaruroagente" [ 2024 ]
  , Tuple "cmjarurotelefonista" [ 2024 ]
  , Tuple "cmjiparanaromotorista" [ 2020 ]
  , Tuple "cmjiparanaroprocurador" [ 2020 ]
  , Tuple "cmjiparanarotecnicoti" [ 2020 ]
  , Tuple "cmouropretoroagenteadm" [ 2024 ]
  , Tuple "cmouropretoroassistente" [ 2024 ]
  , Tuple "cmouropretorocontador" [ 2024 ]
  , Tuple "cmouropretoromotorista" [ 2024 ]
  , Tuple "cmportovelhoroanalista" [ 2018 ]
  , Tuple "cmportovelhoroanalistati" [ 2018 ]
  , Tuple "cmportovelhorotaquigrafo" [ 2018 ]
  , Tuple "cmrolimdemouraagente" [ 2025 ]
  , Tuple "cmrolimdemouraartificecopa" [ 2025 ]
  , Tuple "cmrolimdemouraassessorproc" [ 2025 ]
  , Tuple "cmrolimdemouradiretormaterial" [ 2025 ]
  , Tuple "cmrolimdemouratecnico" [ 2025 ]
  , Tuple "cmsaofeliperoadvogado" [ 2020, 2024 ]
  , Tuple "cmvilavelhaesassessor" [ 2021 ]
  , Tuple "cmvilavelhaesassistente" [ 2021 ]
  , Tuple "cmvilavelhaesauditor" [ 2021 ]
  , Tuple "cmvilavelhaesauxiliar" [ 2021 ]
  , Tuple "cmvilavelhaescontador" [ 2021 ]
  , Tuple "cmvilavelhaesprocurador" [ 2021 ]
  , Tuple "cmvilavelhaesredator" [ 2021 ]
  , Tuple "cmvilavelhaestecnicoinformatica" [ 2021 ]
  , Tuple "cmvilhenaroadministrador" [ 2018 ]
  , Tuple "cmvilhenaroanalistati" [ 2018 ]
  , Tuple "cmvilhenaroauditor" [ 2018 ]
  , Tuple "cmvilhenarocontabilidade" [ 2018 ]
  , Tuple "cmvilhenarocontador" [ 2018 ]
  , Tuple "cmvilhenarodireito" [ 2018 ]
  , Tuple "cmvilhenarofinanceiro" [ 2018 ]
  , Tuple "cmvilhenaroletras" [ 2018 ]
  , Tuple "cmvilhenarolicitacao" [ 2018 ]
  , Tuple "cmvilhenaroouvidoria" [ 2018 ]
  , Tuple "colidermtadvogado" [ 2022 ]
  , Tuple "colidermtagente" [ 2022 ]
  , Tuple "colidermtanalista" [ 2022 ]
  , Tuple "colidermtanalistatributario" [ 2022 ]
  , Tuple "colidermtcontador" [ 2022 ]
  , Tuple "colidermtcontrolador" [ 2022 ]
  , Tuple "colidermtcontroleinterno" [ 2022 ]
  , Tuple "colidermtfiscaltributos" [ 2022 ]
  , Tuple "colidermttecnicoeducacional" [ 2022 ]
  , Tuple "corenamadministrador" [ 2026 ]
  , Tuple "corenamcontador" [ 2026 ]
  , Tuple "costamarquesroagenteadm" [ 2022 ]
  , Tuple "costamarquesroagenteeducacao" [ 2022 ]
  , Tuple "costamarquesroagenteendemias" [ 2022 ]
  , Tuple "costamarquesroagentesaude" [ 2022 ]
  , Tuple "costamarquesrocontador" [ 2022 ]
  , Tuple "costamarquesrodentista" [ 2022 ]
  , Tuple "costamarquesrofiscaltributario" [ 2022 ]
  , Tuple "costamarquesrofonoaudiologo" [ 2022 ]
  , Tuple "costamarquesromerendeira" [ 2022 ]
  , Tuple "crcmsauxadministrativo" [ 2024 ]
  , Tuple "crcmscontador" [ 2024 ]
  , Tuple "crcroassistente" [ 2022 ]
  , Tuple "crcrocontador" [ 2022 ]
  , Tuple "cref19advogado" [ 2026 ]
  , Tuple "cref19contador" [ 2026 ]
  , Tuple "crefitoauxiliar" [ 2025 ]
  , Tuple "crefitofiscal" [ 2025 ]
  , Tuple "crmaccontador" [ 2022 ]
  , Tuple "crmvpbassistente" [ 2024 ]
  , Tuple "crmvpbfiscal" [ 2024 ]
  , Tuple "cromaadvogado" [ 2026 ]
  , Tuple "cromaagente" [ 2026 ]
  , Tuple "cujubimrocontroladorinterno" [ 2018 ]
  , Tuple "cujubimrotecnicosuporte" [ 2018 ]
  , Tuple "dptbaperitocriminal" [ 2025 ]
  , Tuple "dptbaperitomedicolegista" [ 2025 ]
  , Tuple "dptbaperitoodontolegal" [ 2025 ]
  , Tuple "dptbaperitotecnico" [ 2025 ]
  , Tuple "dptbaperitotecnico2" [ 2025 ]
  , Tuple "dptbaperitotecnico3" [ 2025 ]
  , Tuple "faceliagente" [ 2023 ]
  , Tuple "faceliauxiliarsecretaria" [ 2024 ]
  , Tuple "faceliauxsecretaria" [ 2023 ]
  , Tuple "facelicontador" [ 2023 ]
  , Tuple "facelipedagogico" [ 2023 ]
  , Tuple "facelisecretarioacademico" [ 2024 ]
  , Tuple "facelitecnico" [ 2023 ]
  , Tuple "facelitecnicoti" [ 2023 ]
  , Tuple "fcjrmcontador" [ 2025 ]
  , Tuple "fcjrmcontroladorinterno" [ 2025 ]
  , Tuple "fundacpbagente" [ 2019 ]
  , Tuple "funddrthomasanalistati" [ 2024 ]
  , Tuple "funddrthomastecnico" [ 2024 ]
  , Tuple "gcmspguarda" [ 2022 ]
  , Tuple "idafacagronomo" [ 2020 ]
  , Tuple "idafactecnico" [ 2020 ]
  , Tuple "ifroprofessor" [ 2019 ]
  , Tuple "ifrotecnicocontabil" [ 2019 ]
  , Tuple "ifrotecnologogestao" [ 2019 ]
  , Tuple "inovacapixabaadministracao" [ 2022 ]
  , Tuple "inovacapixabaalmoxarifado" [ 2022 ]
  , Tuple "inovacapixabaassistente" [ 2022 ]
  , Tuple "inovacapixabaassistentesocial" [ 2022 ]
  , Tuple "inovacapixabacentrocirurgico" [ 2022 ]
  , Tuple "inovacapixabacontabil" [ 2022 ]
  , Tuple "inovacapixabafolhapagamento" [ 2022 ]
  , Tuple "inovacapixabainternacao" [ 2022 ]
  , Tuple "inovacapixabanutricionista" [ 2022 ]
  , Tuple "inovacapixabapessoal" [ 2022 ]
  , Tuple "inovacapixabaqualidade" [ 2022 ]
  , Tuple "inovacapixabasegurancatrabalho" [ 2022 ]
  , Tuple "inovacapixabasuprimentos" [ 2022 ]
  , Tuple "iperonatuario" [ 2017 ]
  , Tuple "iperonestatistico" [ 2017 ]
  , Tuple "iperonmatematico" [ 2017 ]
  , Tuple "iperonpsicologo" [ 2017 ]
  , Tuple "ipmjpassistenteti" [ 2018 ]
  , Tuple "ipmjpatuario" [ 2018 ]
  , Tuple "ipmjpcontador" [ 2018 ]
  , Tuple "ipmjpeconomista" [ 2018 ]
  , Tuple "ipmjpredes" [ 2018 ]
  , Tuple "ipmjpsistemas" [ 2018 ]
  , Tuple "ipmjptecnicoinformatica" [ 2018 ]
  , Tuple "iprevscadministrador" [ 2022 ]
  , Tuple "iprevscanalista" [ 2022 ]
  , Tuple "iprevscassistentesocial" [ 2022 ]
  , Tuple "ipsmouropretoagenteadm" [ 2024 ]
  , Tuple "ipsmouropretoassistente" [ 2024 ]
  , Tuple "ipsmouropretolimpeza" [ 2024 ]
  , Tuple "ipvvanalistagestao" [ 2020 ]
  , Tuple "ipvvassistente" [ 2020 ]
  , Tuple "ipvvatuarial" [ 2020 ]
  , Tuple "ipvvcontador" [ 2020 ]
  , Tuple "ipvvprocurador" [ 2020 ]
  , Tuple "iseacagente" [ 2021 ]
  , Tuple "iseacassistentesocial" [ 2021 ]
  , Tuple "iseacauxiliar" [ 2021 ]
  , Tuple "itapemirimesanalistati" [ 2019 ]
  , Tuple "itapemirimesauditoradm" [ 2019 ]
  , Tuple "itapemirimesauditorjur" [ 2019 ]
  , Tuple "itapemirimescontador" [ 2019 ]
  , Tuple "itapemirimesteccontab" [ 2019 ]
  , Tuple "itaranaesadministrador" [ 2026 ]
  , Tuple "itaranaesauditor" [ 2026 ]
  , Tuple "itaranaescontador" [ 2026 ]
  , Tuple "itaranaesfiscaltributos" [ 2026 ]
  , Tuple "itaranaesprofessorinfantil" [ 2026 ]
  , Tuple "jarupreviadvogado" [ 2024 ]
  , Tuple "jarupreviassistente" [ 2019, 2024 ]
  , Tuple "jaruprevicontador" [ 2019, 2024 ]
  , Tuple "jaruroadvogado" [ 2024 ]
  , Tuple "jaruroadvogado2" [ 2019 ]
  , Tuple "jaruroanalistaadm" [ 2024 ]
  , Tuple "jaruroanalistaadm2" [ 2019 ]
  , Tuple "jaruroassistente" [ 2024 ]
  , Tuple "jaruroassistenteadm" [ 2019 ]
  , Tuple "jaruroauditorfiscal" [ 2024 ]
  , Tuple "jaruroauditorfiscal2" [ 2019 ]
  , Tuple "jaruroauditorinterno" [ 2019 ]
  , Tuple "jaruroborracheiro" [ 2024 ]
  , Tuple "jaruroborracheiro2" [ 2019 ]
  , Tuple "jarurocontador" [ 2024 ]
  , Tuple "jarurocontador2" [ 2019 ]
  , Tuple "jarurocontroleinterno" [ 2024 ]
  , Tuple "jaruroeletricista" [ 2019 ]
  , Tuple "jaruroeletricistaveiculo" [ 2024 ]
  , Tuple "jarurofiscaltributario" [ 2024 ]
  , Tuple "jarurofiscaltributario2" [ 2019 ]
  , Tuple "jarurotecinformatica" [ 2019 ]
  , Tuple "jiparanaroauxpessoal" [ 2018 ]
  , Tuple "jiparanarocontador" [ 2018 ]
  , Tuple "joinvillescagenteadm" [ 2024 ]
  , Tuple "joinvillescagenteendemias" [ 2024 ]
  , Tuple "joinvillescauditorfiscal" [ 2024 ]
  , Tuple "joinvillesccontador" [ 2024 ]
  , Tuple "joinvillescmedicoplantonista" [ 2024 ]
  , Tuple "linharesesagenteadm" [ 2020 ]
  , Tuple "linharesescondutor" [ 2020 ]
  , Tuple "linharesescontador" [ 2020 ]
  , Tuple "linharesescontroledireito" [ 2020 ]
  , Tuple "linharesescontroleeconomia" [ 2020 ]
  , Tuple "linharesesgestaoadm" [ 2020 ]
  , Tuple "linharesesgestaodireito" [ 2020 ]
  , Tuple "linharesesprofartes" [ 2020 ]
  , Tuple "linharesessecescolar" [ 2020 ]
  , Tuple "linharesestecagricola" [ 2020 ]
  , Tuple "ouropretoroadvogado" [ 2024 ]
  , Tuple "ouropretoroagenteadm" [ 2024 ]
  , Tuple "ouropretoroagentelimpeza" [ 2024 ]
  , Tuple "ouropretoroartesao" [ 2024 ]
  , Tuple "ouropretorocontrolador" [ 2024 ]
  , Tuple "ouropretoroprocurador" [ 2024 ]
  , Tuple "pcesinvestigador" [ 2026 ]
  , Tuple "pmacsoldado" [ 2017 ]
  , Tuple "pmcesoldadocfpquarta" [ 2018 ]
  , Tuple "pmcesoldadocfpterceira" [ 2018 ]
  , Tuple "pmcetenente" [ 2019, 2021 ]
  , Tuple "pmcetenentemaio" [ 2021 ]
  , Tuple "portovelhoroagentelimpeza" [ 2019 ]
  , Tuple "portovelhorobibliotecario" [ 2019 ]
  , Tuple "portovelhoromerendeira" [ 2019 ]
  , Tuple "portovelhoroprofessorseries" [ 2019 ]
  , Tuple "portovelhorosecretariaescolar" [ 2019 ]
  , Tuple "portovelhorosupervisor" [ 2019 ]
  , Tuple "prodestesanalistati" [ 2024 ]
  , Tuple "rbprevanalista" [ 2023 ]
  , Tuple "rbprevanalistati" [ 2023 ]
  , Tuple "rbprevcontador" [ 2023 ]
  , Tuple "rbprevprocurador" [ 2023 ]
  , Tuple "rbprevtecnico" [ 2023 ]
  , Tuple "recifepeagentesaude" [ 2024 ]
  , Tuple "recifepeassistentesocial" [ 2024 ]
  , Tuple "recifeperedutordanos" [ 2024 ]
  , Tuple "riobrancoacauditor" [ 2023 ]
  , Tuple "riobrancoaccontador" [ 2023 ]
  , Tuple "riobrancoacprocurador" [ 2023 ]
  , Tuple "riobrancoactecnicoti" [ 2023 ]
  , Tuple "rolimdemouraauditorinterno" [ 2025 ]
  , Tuple "rolimdemouraauxiliarsecretaria" [ 2025 ]
  , Tuple "rolimdemouracontratacao" [ 2025 ]
  , Tuple "rolimdemourafiscalobras" [ 2025 ]
  , Tuple "rolimdemourafiscaltributario" [ 2025 ]
  , Tuple "rolimdemouramerendeira" [ 2025 ]
  , Tuple "rolimdemouratecnicoinformatica" [ 2025 ]
  , Tuple "saaelinharescontabilidade" [ 2021 ]
  , Tuple "saaelinharesleiturista" [ 2021 ]
  , Tuple "saaelinharesoficial" [ 2021 ]
  , Tuple "saaelinharesservicosgerais" [ 2021 ]
  , Tuple "saaelinharestecnicoti" [ 2021 ]
  , Tuple "saaevilhenaagente" [ 2019 ]
  , Tuple "saaevilhenacontador" [ 2019 ]
  , Tuple "saaevilhenamotorista" [ 2019 ]
  , Tuple "santaluziaroadvogado" [ 2020 ]
  , Tuple "santaluziaroagenteadm" [ 2020 ]
  , Tuple "santaluziaroanalistasistemas" [ 2020 ]
  , Tuple "santaluziaroartificecopa" [ 2020 ]
  , Tuple "santaluziaroasscontrole" [ 2020 ]
  , Tuple "santaluziaroauditor" [ 2020 ]
  , Tuple "santaluziarocontador" [ 2020 ]
  , Tuple "santaluziarofiscalobras" [ 2020 ]
  , Tuple "santaluziarofiscaltrib" [ 2020 ]
  , Tuple "saofeliperoagente" [ 2020 ]
  , Tuple "saofeliperocontador" [ 2024 ]
  , Tuple "saofeliperocontador2" [ 2020 ]
  , Tuple "saofeliperocontrolador" [ 2020 ]
  , Tuple "saofeliperofiscalpatrimonio" [ 2020 ]
  , Tuple "saofeliperopregoeiro" [ 2024 ]
  , Tuple "saofeliperoprocurador" [ 2024 ]
  , Tuple "saofeliperoservicosdiversos" [ 2020 ]
  , Tuple "seascadministrador" [ 2022 ]
  , Tuple "seascanalista" [ 2022 ]
  , Tuple "seasceconomista" [ 2022 ]
  , Tuple "seasctecnicoagrimensura" [ 2022 ]
  , Tuple "seducrobibliotecario" [ 2016 ]
  , Tuple "seducrointerpretelibras" [ 2016 ]
  , Tuple "seducroprofessor" [ 2026 ]
  , Tuple "seducrotecnicoalimentacao" [ 2026 ]
  , Tuple "seducrotecnicolimpeza" [ 2026 ]
  , Tuple "seducrotecnicosecretariado" [ 2026 ]
  , Tuple "sedurbpbagente" [ 2018 ]
  , Tuple "seeacprofessor" [ 2019 ]
  , Tuple "sejusesinspetor" [ 2023 ]
  , Tuple "seringueirasroagenteadm" [ 2019 ]
  , Tuple "seringueirasroalmoxarife" [ 2019 ]
  , Tuple "seringueirasrofiscalobras" [ 2019 ]
  , Tuple "seringueirasrofiscalpostura" [ 2019 ]
  , Tuple "seringueirasrofiscaltrib" [ 2019 ]
  , Tuple "tjrsassistentesocial" [ 2022 ]
  , Tuple "tjrsoficial" [ 2022 ]
  , Tuple "univespadvogado" [ 2025 ]
  , Tuple "univespdesigner" [ 2025 ]
  , Tuple "univesptecnicoinformatica" [ 2025 ]
  , Tuple "vilavelhaesagentefarmacia" [ 2020 ]
  , Tuple "vilavelhaesassistenteadm" [ 2020 ]
  , Tuple "vilavelhaesdentista" [ 2020 ]
  , Tuple "vilavelhaesdesenvolvimento" [ 2020 ]
  , Tuple "vilavelhaesgestaoadm" [ 2020 ]
  , Tuple "vilavelhaesgestaodireito" [ 2020 ]
  , Tuple "vilavelhaesgestaoeconomia" [ 2020 ]
  , Tuple "vilavelhaesgestaoestat" [ 2020 ]
  , Tuple "vilavelhaesprofessorartes" [ 2020 ]
  , Tuple "vilavelhaesprofessorseries" [ 2020 ]
  , Tuple "vilavelhaessuporte" [ 2020 ]
  , Tuple "vilavelhaestecinformatica" [ 2020 ]
  , Tuple "vilhenaroadministrador" [ 2019 ]
  , Tuple "vilhenaroadvogado" [ 2019 ]
  , Tuple "vilhenaroagenteadm" [ 2019 ]
  , Tuple "vilhenaroanalistasistemas" [ 2019 ]
  , Tuple "vilhenaroauxiliaradm" [ 2019 ]
  , Tuple "vilhenaroauxmecanico" [ 2019 ]
  , Tuple "vilhenarocontador" [ 2019 ]
  , Tuple "vilhenarofiscalitbi" [ 2019 ]
  , Tuple "vilhenarofiscaltributario" [ 2019 ]
  , Tuple "vilhenaroprofhistoria" [ 2019 ]
  , Tuple "vilhenarotecinformatica" [ 2019 ]
  , Tuple "vitoriaescoordenador" [ 2019 ]
  , Tuple "vitoriaespedagogico" [ 2019 ]
  , Tuple "vitoriaesprofessor1" [ 2019 ]
  , Tuple "vitoriaesprofessor2" [ 2019 ]
  , Tuple "vitoriaesprofessorportugues" [ 2019 ]
  ]

igeducYears :: Map String (Array Int)
igeducYears = Map.fromFoldable
  [ Tuple "aebbelojardimpeauxadm" [ 2024 ]
  , Tuple "aebbelojardimpeprofadm" [ 2024 ]
  , Tuple "aebbelojardimpepsicologia" [ 2024 ]
  , Tuple "arcoverdepeguarda" [ 2024 ]
  , Tuple "belojardimpeguardamunicipal" [ 2024 ]
  , Tuple "calcadopeassistentesocial" [ 2026 ]
  , Tuple "calcadopecontroleinterno" [ 2026 ]
  , Tuple "calcadopemotorista" [ 2026 ]
  , Tuple "calcadopeprofessorinfantil" [ 2026 ]
  , Tuple "cmmirandibapeagenteadm" [ 2026 ]
  , Tuple "cmmirandibapeauxservgerais" [ 2026 ]
  , Tuple "cmmirandibapeouvidor" [ 2026 ]
  , Tuple "cmolindapecontroladoria" [ 2024 ]
  , Tuple "cmolindapejuridica" [ 2024 ]
  , Tuple "cmolindapeteclegadm" [ 2024 ]
  , Tuple "cmpalmeiraalanalistarh" [ 2026 ]
  , Tuple "cmpalmeiraalassistadm" [ 2026 ]
  , Tuple "cmpalmeiraalauxservgerais" [ 2026 ]
  , Tuple "cmpalmeiraalvigia" [ 2026 ]
  , Tuple "cmverdejantepeauxservgerais" [ 2024 ]
  , Tuple "cmverdejantepecomissao" [ 2024 ]
  , Tuple "cmverdejantepecontabil" [ 2024 ]
  , Tuple "cmverdejantepecontroleinterno" [ 2024 ]
  , Tuple "cmverdejantepeouvidoria" [ 2024 ]
  , Tuple "cmverdejantepeporteiro" [ 2024 ]
  , Tuple "cmvitoriapeanalistalegislativo" [ 2024 ]
  , Tuple "cmvitoriaperecepcionista" [ 2024 ]
  , Tuple "cmvitoriapevigia" [ 2024 ]
  , Tuple "garanhunspeguardamunicipal" [ 2024 ]
  , Tuple "ibirajubapeguarda" [ 2024 ]
  , Tuple "ingapbagenteadministrativo" [ 2023 ]
  , Tuple "ingapbfiscalarrecadacao" [ 2023 ]
  , Tuple "ingapbfiscalobras" [ 2023 ]
  , Tuple "ingapbguardamunicipal" [ 2023 ]
  , Tuple "ingapbprocurador" [ 2023 ]
  , Tuple "ingapbrecepcionista" [ 2023 ]
  , Tuple "ingapbvigilante" [ 2023 ]
  , Tuple "morenopeguarda" [ 2024 ]
  , Tuple "paraisonortepragenteeducacional" [ 2024 ]
  , Tuple "paraisonorteprfonoaudiologo" [ 2024 ]
  , Tuple "paraisonorteprtecnicoseguranca" [ 2024 ]
  , Tuple "paulistapeagentetransito" [ 2026 ]
  , Tuple "paulistapeguardacivilmunicipal" [ 2026 ]
  , Tuple "pauloafonsobaassessortecnico" [ 2026 ]
  , Tuple "pauloafonsobaassistadm" [ 2026 ]
  , Tuple "pauloafonsobatecnicoenfermagem" [ 2026 ]
  , Tuple "pauloafonsobaurologista" [ 2026 ]
  , Tuple "pombospeadvogado" [ 2023 ]
  , Tuple "pombospeanalistacontroleinterno" [ 2023 ]
  , Tuple "pombospeanalistajuridico" [ 2023 ]
  , Tuple "pombospeanalistarecursoshumanos" [ 2023 ]
  , Tuple "pombospeassistentesocial" [ 2023 ]
  , Tuple "pombospeauditorfiscalreceita" [ 2023 ]
  , Tuple "pombospeauxiliaradministrativo" [ 2023 ]
  , Tuple "pombospeauxiliarcreche" [ 2023 ]
  , Tuple "pombospeauxiliarfarmacia" [ 2023 ]
  , Tuple "pombospeauxiliarservicosgerais" [ 2023 ]
  , Tuple "pombospefiscaltributos" [ 2023 ]
  , Tuple "pombospefisioterapeuta" [ 2023 ]
  , Tuple "pombospeguardacivilmunicipal" [ 2023 ]
  , Tuple "pombospeprocuradorjur" [ 2023 ]
  , Tuple "pombospeprofessorbraillista" [ 2023 ]
  , Tuple "pombospeprofessorpa" [ 2023 ]
  , Tuple "pombosperecepcionista" [ 2023 ]
  , Tuple "pombospetecnicocontabilidade" [ 2023 ]
  , Tuple "remansobaagentetributos" [ 2023 ]
  , Tuple "remansobaauditorfiscal" [ 2023 ]
  , Tuple "sbentounapeprofessor" [ 2026 ]
  , Tuple "sbentounapeprofessorarte" [ 2026 ]
  , Tuple "surubimpeadministrador" [ 2023 ]
  , Tuple "surubimpeadvogado" [ 2023 ]
  , Tuple "surubimpeagenteouvidoria" [ 2023 ]
  , Tuple "surubimpeagentetransito" [ 2023 ]
  , Tuple "surubimpeagentetributacao" [ 2023 ]
  , Tuple "surubimpeauditortributos" [ 2023 ]
  , Tuple "surubimpeauxadm" [ 2023 ]
  , Tuple "surubimpecontador" [ 2023 ]
  , Tuple "surubimpeguardamunicipal" [ 2023 ]
  , Tuple "surubimpeprofessoriimatematica" [ 2023 ]
  , Tuple "surubimpepsicologo" [ 2023 ]
  , Tuple "surubimpetecnicoadministrativo" [ 2023 ]
  , Tuple "surubimpetecnicoenfermagem" [ 2023 ]
  , Tuple "svferrerpeguardamunicipal" [ 2023 ]
  , Tuple "terezinhapeagenteendemias" [ 2026 ]
  , Tuple "terezinhapefisioterapeuta" [ 2026 ]
  , Tuple "terezinhapeprofessor" [ 2026 ]
  , Tuple "tuparetamapeauxiliaradm" [ 2024 ]
  , Tuple "tuparetamapeprofessor" [ 2024 ]
  , Tuple "tuparetamapepsicologo" [ 2024 ]
  ]

seleconYears :: Map String (Array Int)
seleconYears = Map.fromFoldable
  [ Tuple "aguaboamtadvogadoassistencia" [ 2024 ]
  , Tuple "aguaboamtagenteadministrativo" [ 2024 ]
  , Tuple "aguaboamtagentecontratacao" [ 2024 ]
  , Tuple "aguaboamtagentesaude" [ 2024 ]
  , Tuple "aguaboamtassistenteprocuradoria" [ 2024 ]
  , Tuple "aguaboamtatendente" [ 2024 ]
  , Tuple "aguaboamtcamaraadvogado" [ 2024 ]
  , Tuple "aguaboamtcamaraagente" [ 2024 ]
  , Tuple "aguaboamtencanador" [ 2024 ]
  , Tuple "aguaboamtprocurador" [ 2024 ]
  , Tuple "aguaboamttecnicoeducacional" [ 2024 ]
  , Tuple "altoaraguaiamtcontador" [ 2024 ]
  , Tuple "altoaraguaiamtcontadorprev" [ 2024 ]
  , Tuple "altoaraguaiamtcoveiro" [ 2024 ]
  , Tuple "altoaraguaiamtgestaoescolar" [ 2024 ]
  , Tuple "barragarcasmtauditor" [ 2025 ]
  , Tuple "barragarcasmtcontador" [ 2025 ]
  , Tuple "chapadaguimaraesmtprocurador" [ 2024 ]
  , Tuple "cmriobrilhantemsauxadm" [ 2024 ]
  , Tuple "cmriobrilhantemsauxservicos" [ 2024 ]
  , Tuple "cmriobrilhantemscerimonial" [ 2024 ]
  , Tuple "cmriobrilhantemscontador" [ 2024 ]
  , Tuple "cmriobrilhantemscontrolador" [ 2024 ]
  , Tuple "cmriobrilhantemstecleg" [ 2024 ]
  , Tuple "cmriobrilhantemstecrh" [ 2024 ]
  , Tuple "cmrondonopolismtagenteadm" [ 2024 ]
  , Tuple "cmrondonopolismtlegislativo" [ 2024 ]
  , Tuple "cmrondonopolismtprocurador" [ 2024 ]
  , Tuple "cmrondonopolismtredacao" [ 2024 ]
  , Tuple "cnparecismtagenteeducacional" [ 2024 ]
  , Tuple "cnparecismtprofessoringles" [ 2024 ]
  , Tuple "corenrradministrador" [ 2024 ]
  , Tuple "corenrradvogado" [ 2024 ]
  , Tuple "corenrrassistente" [ 2024 ]
  , Tuple "corenrrcontador" [ 2024 ]
  , Tuple "corenrrfinanceiro" [ 2024 ]
  , Tuple "cromtassistente" [ 2024 ]
  , Tuple "cromtassistentefiscal" [ 2024 ]
  , Tuple "cromtcopeira" [ 2024 ]
  , Tuple "cromtfinanceiro" [ 2024 ]
  , Tuple "cromtlicitacao" [ 2024 ]
  , Tuple "croroassistenteadministrativo" [ 2023 ]
  , Tuple "croroauxiliaradministrativo" [ 2023 ]
  , Tuple "crorocontador" [ 2023 ]
  , Tuple "funsaumsagentefarmacia" [ 2024 ]
  , Tuple "funsaumsassistentesocial" [ 2024 ]
  , Tuple "funsaumsauxiliarservicos" [ 2024 ]
  , Tuple "iagromsfiscal" [ 2024 ]
  , Tuple "lucasrvmtagentesaude" [ 2025 ]
  , Tuple "lucasrvmtauditorfiscal" [ 2025 ]
  , Tuple "lucasrvmtcontroladorinterno" [ 2025 ]
  , Tuple "lucasrvmtfisioterapeuta" [ 2024 ]
  , Tuple "lucasrvmtmedicofamilia" [ 2025 ]
  , Tuple "lucasrvmtpadeiro" [ 2024 ]
  , Tuple "lucasrvmttecadmeducacional" [ 2024 ]
  , Tuple "marcelandiamtagentefiscal" [ 2025 ]
  , Tuple "marcelandiamtassessorjuridico" [ 2025 ]
  , Tuple "marcelandiamtassistadm" [ 2025 ]
  , Tuple "marcelandiamtauxservgerais" [ 2025 ]
  , Tuple "marcelandiamtcontador" [ 2025 ]
  , Tuple "marcelandiamtcontrolador" [ 2025 ]
  , Tuple "marcelandiamttecadm" [ 2025 ]
  , Tuple "marcelandiamtvigia" [ 2025 ]
  , Tuple "previsinopmtadvogado" [ 2025 ]
  , Tuple "previsinopmtagenteadm" [ 2025 ]
  , Tuple "previsinopmtanalistalicitacoes" [ 2026 ]
  , Tuple "previsinopmtassistadm" [ 2026 ]
  , Tuple "previsinopmtcontador" [ 2025 ]
  , Tuple "sapezalmtassistente" [ 2024 ]
  , Tuple "sapezalmtcontador" [ 2024 ]
  , Tuple "sapezalmtfiscalobras" [ 2024 ]
  , Tuple "sapezalmtfiscaltributos" [ 2024 ]
  , Tuple "sapezalmtguarda" [ 2024 ]
  , Tuple "sapezalmtprocurador" [ 2024 ]
  , Tuple "sinopmtfiscaltributario" [ 2025 ]
  , Tuple "sinopmtmotoristaiv" [ 2025 ]
  , Tuple "sinopmtoperadormaquinas" [ 2025 ]
  , Tuple "sinopmtprocuradorjuridico" [ 2025 ]
  , Tuple "sinopmttecadmeducacional" [ 2025 ]
  , Tuple "tapurahmtanalistaadm" [ 2025 ]
  , Tuple "tapurahmtassistadmii" [ 2025 ]
  , Tuple "tapurahmtauditortributos" [ 2025 ]
  , Tuple "tapurahmtauxvigilancia" [ 2025 ]
  , Tuple "tapurahmtcontroladorinterno" [ 2025 ]
  , Tuple "tapurahmtfiscalobras" [ 2026 ]
  , Tuple "tapurahmtlavadorlubrificador" [ 2025 ]
  , Tuple "tapurahmtprocuradorjuridico" [ 2025 ]
  , Tuple "varzeagrandemtguarda" [ 2024 ]
  ]

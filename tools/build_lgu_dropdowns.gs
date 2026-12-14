/**
 * build_lgu_dropdowns.gs — turns the RAT form's free-text "LGU Name" into
 * province-by-province dropdowns, so every answer matches an LGU exactly.
 *
 * HOW TO RUN (about 10 minutes, once):
 *  1. ALWAYS try it on a COPY of the form first (in Google Forms: ⋮ → Make a copy).
 *  2. Go to script.google.com → New project. Delete what is there, paste this whole file.
 *  3. Put the form's ID in FORM_ID below (the long code in the form's edit link:
 *     docs.google.com/forms/d/<THIS PART>/edit).
 *  4. Choose the function buildLguDropdowns in the toolbar and click Run.
 *     Approve the permission request (it needs to edit your form).
 *  5. Read the log (View → Logs / Execution log). It lists any Province choices
 *     it could not match; those go to the "not listed" section.
 *  If it stops with "Exceeded maximum execution time", just click Run again —
 *  it continues where it left off.
 *
 * WHAT IT DOES:
 *  - After the section with the Province question, adds one section per province
 *    with a dropdown "LGU Name": the provincial government first, then its cities
 *    and municipalities. One extra section covers HUCs, NCR and other cities not
 *    under a province (for "Not applicable (e.g. HUC)").
 *  - Every list ends with "My LGU is not listed" → a short section to type the name.
 *  - The Province question then sends each respondent to their province's section.
 *  - Removes the old free-text "LGU Name" question (its past answers stay in the
 *    response sheet). Set DELETE_OLD_LGU_QUESTION = false to keep it.
 *
 * Lists generated from PSGC 1Q 2026 by tools/make_form_lgu_options.R.
 */

const FORM_ID = 'PASTE_THE_FORM_ID_HERE';
const DELETE_OLD_LGU_QUESTION = true;

const SECTION_PREFIX = 'Your LGU — ';
const FALLBACK_TITLE = 'Your LGU (not in the list)';
const FALLBACK_QUESTION = 'LGU Name (type the name of your LGU)';
const NOT_LISTED = 'My LGU is not listed';
const OTHER_SECTION = 'HUC, NCR and other cities not under a province';
const LIST_HELP = 'Choose your LGU. If you work for the provincial government (including the Provincial Health Office or a provincial hospital), choose "Provincial Government of …".';

const LGU_LISTS = {
  "Abra": ["Provincial Government of Abra", "Bangued", "Boliney", "Bucay", "Bucloc", "Daguioman", "Danglas", "Dolores", "La Paz", "Lacub", "Lagangilang", "Lagayan", "Langiden", "Licuan-Baay", "Luba", "Malibcong", "Manabo", "Peñarrubia", "Pidigan", "Pilar", "Sallapadan", "San Isidro", "San Juan", "San Quintin", "Tayum", "Tineg", "Tubo", "Villaviciosa"],
  "Agusan del Norte": ["Provincial Government of Agusan del Norte", "Buenavista", "Butuan City", "Cabadbaran City", "Carmen", "Jabonga", "Kitcharao", "Las Nieves", "Magallanes", "Nasipit", "Remedios T. Romualdez", "Santiago", "Tubay"],
  "Agusan del Sur": ["Provincial Government of Agusan del Sur", "Bayugan City", "Bunawan", "Esperanza", "La Paz", "Loreto", "Prosperidad", "Rosario", "San Francisco", "San Luis", "Santa Josefa", "Sibagat", "Talacogon", "Trento", "Veruela"],
  "Aklan": ["Provincial Government of Aklan", "Altavas", "Balete", "Banga", "Batan", "Buruanga", "Ibajay", "Kalibo", "Lezo", "Libacao", "Madalag", "Makato", "Malay", "Malinao", "Nabas", "New Washington", "Numancia", "Tangalan"],
  "Albay": ["Provincial Government of Albay", "Bacacay", "Camalig", "Daraga", "Guinobatan", "Jovellar", "Legazpi City", "Libon", "Ligao City", "Malilipot", "Malinao", "Manito", "Oas", "Pio Duran", "Polangui", "Rapu-Rapu", "Santo Domingo", "Tabaco City", "Tiwi"],
  "Antique": ["Provincial Government of Antique", "Anini-Y", "Barbaza", "Belison", "Bugasong", "Caluya", "Culasi", "Hamtic", "Laua-An", "Libertad", "Pandan", "Patnongon", "San Jose", "San Remigio", "Sebaste", "Sibalom", "Tibiao", "Tobias Fornier", "Valderrama"],
  "Apayao": ["Provincial Government of Apayao", "Calanasan", "Conner", "Flora", "Kabugao", "Luna", "Pudtol", "Santa Marcela"],
  "Aurora": ["Provincial Government of Aurora", "Baler", "Casiguran", "Dilasag", "Dinalungan", "Dingalan", "Dipaculao", "Maria Aurora", "San Luis"],
  "Basilan": ["Provincial Government of Basilan", "Akbar", "Al-Barka", "Hadji Mohammad Ajul", "Hadji Muhtamad", "Isabela City", "Lamitan City", "Lantawan", "Maluso", "Sumisip", "Tabuan-Lasa", "Tipo-Tipo", "Tuburan", "Ungkaya Pukan"],
  "Bataan": ["Provincial Government of Bataan", "Abucay", "Bagac", "Balanga City", "Dinalupihan", "Hermosa", "Limay", "Mariveles", "Morong", "Orani", "Orion", "Pilar", "Samal"],
  "Batanes": ["Provincial Government of Batanes", "Basco", "Itbayat", "Ivana", "Mahatao", "Sabtang", "Uyugan"],
  "Batangas": ["Provincial Government of Batangas", "Agoncillo", "Alitagtag", "Balayan", "Balete", "Batangas City", "Bauan", "Calaca City", "Calatagan", "Cuenca", "Ibaan", "Laurel", "Lemery", "Lian", "Lipa City", "Lobo", "Mabini", "Malvar", "Mataasnakahoy", "Nasugbu", "Padre Garcia", "Rosario", "San Jose", "San Juan", "San Luis", "San Nicolas", "San Pascual", "Santa Teresita", "Sto. Tomas City", "Taal", "Talisay", "Tanauan City", "Taysan", "Tingloy", "Tuy"],
  "Benguet": ["Provincial Government of Benguet", "Atok", "Baguio City", "Bakun", "Bokod", "Buguias", "Itogon", "Kabayan", "Kapangan", "Kibungan", "La Trinidad", "Mankayan", "Sablan", "Tuba", "Tublay"],
  "Biliran": ["Provincial Government of Biliran", "Almeria", "Biliran (municipality)", "Cabucgayan", "Caibiran", "Culaba", "Kawayan", "Maripipi", "Naval"],
  "Bohol": ["Provincial Government of Bohol", "Alburquerque", "Alicia", "Anda", "Antequera", "Baclayon", "Balilihan", "Batuan", "Bien Unido", "Bilar", "Buenavista", "Calape", "Candijay", "Carmen", "Catigbian", "Clarin", "Corella", "Cortes", "Dagohoy", "Danao", "Dauis", "Dimiao", "Duero", "Garcia Hernandez", "Getafe", "Guindulman", "Inabanga", "Jagna", "Lila", "Loay", "Loboc", "Loon", "Mabini", "Maribojoc", "Panglao", "Pilar", "President Carlos P. Garcia", "Sagbayan", "San Isidro", "San Miguel", "Sevilla", "Sierra Bullones", "Sikatuna", "Tagbilaran City", "Talibon", "Trinidad", "Tubigon", "Ubay", "Valencia"],
  "Bukidnon": ["Provincial Government of Bukidnon", "Baungon", "Cabanglasan", "Damulog", "Dangcagan", "Don Carlos", "Impasug-ong", "Kadingilan", "Kalilangan", "Kibawe", "Kitaotao", "Lantapan", "Libona", "Malaybalay City", "Malitbog", "Manolo Fortich", "Maramag", "Pangantucan", "Quezon", "San Fernando", "Sumilao", "Talakag", "Valencia City"],
  "Bulacan": ["Provincial Government of Bulacan", "Angat", "Balagtas", "Baliwag City", "Bocaue", "Bulacan (municipality)", "Bustos", "Calumpit", "Doña Remedios Trinidad", "Guiguinto", "Hagonoy", "Malolos City", "Marilao", "Meycauayan City", "Norzagaray", "Obando", "Pandi", "Paombong", "Plaridel", "Pulilan", "San Ildefonso", "San Jose Del Monte City", "San Miguel", "San Rafael", "Santa Maria"],
  "Cagayan": ["Provincial Government of Cagayan", "Abulug", "Alcala", "Allacapan", "Amulung", "Aparri", "Baggao", "Ballesteros", "Buguey", "Calayan", "Camalaniugan", "Claveria", "Enrile", "Gattaran", "Gonzaga", "Iguig", "Lal-Lo", "Lasam", "Pamplona", "Peñablanca", "Piat", "Rizal", "Sanchez Mira", "Santa Ana", "Santa Praxedes", "Santa Teresita", "Santo Niño", "Solana", "Tuao", "Tuguegarao City"],
  "Camarines Norte": ["Provincial Government of Camarines Norte", "Basud", "Capalonga", "Daet", "Jose Panganiban", "Labo", "Mercedes", "Paracale", "San Lorenzo Ruiz", "San Vicente", "Santa Elena", "Talisay", "Vinzons"],
  "Camarines Sur": ["Provincial Government of Camarines Sur", "Baao", "Balatan", "Bato", "Bombon", "Buhi", "Bula", "Cabusao", "Calabanga", "Camaligan", "Canaman", "Caramoan", "Del Gallego", "Gainza", "Garchitorena", "Goa", "Iriga City", "Lagonoy", "Libmanan", "Lupi", "Magarao", "Milaor", "Minalabac", "Nabua", "Naga City", "Ocampo", "Pamplona", "Pasacao", "Pili", "Presentacion", "Ragay", "Sagñay", "San Fernando", "San Jose", "Sipocot", "Siruma", "Tigaon", "Tinambac"],
  "Camiguin": ["Provincial Government of Camiguin", "Catarman", "Guinsiliban", "Mahinog", "Mambajao", "Sagay"],
  "Capiz": ["Provincial Government of Capiz", "Cuartero", "Dao", "Dumalag", "Dumarao", "Ivisan", "Jamindan", "Ma-Ayon", "Mambusao", "Panay", "Panitan", "Pilar", "Pontevedra", "President Roxas", "Roxas City", "Sapi-An", "Sigma", "Tapaz"],
  "Catanduanes": ["Provincial Government of Catanduanes", "Bagamanoc", "Baras", "Bato", "Caramoran", "Gigmoto", "Pandan", "Panganiban", "San Andres", "San Miguel", "Viga", "Virac"],
  "Cavite": ["Provincial Government of Cavite", "Alfonso", "Amadeo", "Bacoor City", "Carmona City", "Cavite City", "Dasmariñas City", "Gen. Mariano Alvarez", "General Emilio Aguinaldo", "General Trias City", "Imus City", "Indang", "Kawit", "Magallanes", "Maragondon", "Mendez", "Naic", "Noveleta", "Rosario", "Silang", "Tagaytay City", "Tanza", "Ternate", "Trece Martires City"],
  "Cebu": ["Provincial Government of Cebu", "Alcantara", "Alcoy", "Alegria", "Aloguinsan", "Argao", "Asturias", "Badian", "Balamban", "Bantayan", "Barili", "Bogo City", "Boljoon", "Borbon", "Carcar City", "Carmen", "Catmon", "Cebu City", "Compostela", "Consolacion", "Cordova", "Daanbantayan", "Dalaguete", "Danao City", "Dumanjug", "Ginatilan", "Lapu-Lapu City", "Liloan", "Madridejos", "Malabuyoc", "Mandaue City", "Medellin", "Minglanilla", "Moalboal", "Naga City", "Oslob", "Pilar", "Pinamungajan", "Poro", "Ronda", "Samboan", "San Fernando", "San Francisco", "San Remigio", "Santa Fe", "Santander", "Sibonga", "Sogod", "Tabogon", "Tabuelan", "Talisay City", "Toledo City", "Tuburan", "Tudela"],
  "Cotabato": ["Provincial Government of Cotabato", "Alamada", "Aleosan", "Antipas", "Arakan", "Banisilan", "Carmen", "Kabacan", "Kidapawan City", "Libungan", "M'Lang", "Magpet", "Makilala", "Matalam", "Midsayap", "Pigkawayan", "Pikit", "President Roxas", "Tulunan"],
  "Davao Occidental": ["Provincial Government of Davao Occidental", "Don Marcelino", "Jose Abad Santos", "Malita", "Santa Maria", "Sarangani"],
  "Davao Oriental": ["Provincial Government of Davao Oriental", "Baganga", "Banaybanay", "Boston", "Caraga", "Cateel", "Governor Generoso", "Lupon", "Manay", "Mati City", "San Isidro", "Tarragona"],
  "Davao de Oro": ["Provincial Government of Davao de Oro", "Compostela", "Laak", "Mabini", "Maco", "Maragusan", "Mawab", "Monkayo", "Montevista", "Nabunturan", "New Bataan", "Pantukan"],
  "Davao del Norte": ["Provincial Government of Davao del Norte", "Asuncion", "Braulio E. Dujali", "Carmen", "Island Garden City of Samal", "Kapalong", "New Corella", "Panabo City", "San Isidro", "Santo Tomas", "Tagum City", "Talaingod"],
  "Davao del Sur": ["Provincial Government of Davao del Sur", "Bansalan", "Davao City", "Digos City", "Hagonoy", "Kiblawan", "Magsaysay", "Malalag", "Matanao", "Padada", "Santa Cruz", "Sulop"],
  "Dinagat Islands": ["Provincial Government of Dinagat Islands", "Basilisa", "Cagdianao", "Dinagat", "Libjo", "Loreto", "San Jose", "Tubajon"],
  "Eastern Samar": ["Provincial Government of Eastern Samar", "Arteche", "Balangiga", "Balangkayan", "Borongan City", "Can-Avid", "Dolores", "General Macarthur", "Giporlos", "Guiuan", "Hernani", "Jipapad", "Lawaan", "Llorente", "Maslog", "Maydolong", "Mercedes", "Oras", "Quinapondan", "Salcedo", "San Julian", "San Policarpo", "Sulat", "Taft"],
  "Guimaras": ["Provincial Government of Guimaras", "Buenavista", "Jordan", "Nueva Valencia", "San Lorenzo", "Sibunag"],
  "Ifugao": ["Provincial Government of Ifugao", "Aguinaldo", "Alfonso Lista", "Asipulo", "Banaue", "Hingyon", "Hungduan", "Kiangan", "Lagawe", "Lamut", "Mayoyao", "Tinoc"],
  "Ilocos Norte": ["Provincial Government of Ilocos Norte", "Adams", "Bacarra", "Badoc", "Bangui", "Banna", "Batac City", "Burgos", "Carasi", "Currimao", "Dingras", "Dumalneg", "Laoag City", "Marcos", "Nueva Era", "Pagudpud", "Paoay", "Pasuquin", "Piddig", "Pinili", "San Nicolas", "Sarrat", "Solsona", "Vintar"],
  "Ilocos Sur": ["Provincial Government of Ilocos Sur", "Alilem", "Banayoyo", "Bantay", "Burgos", "Cabugao", "Candon City", "Caoayan", "Cervantes", "Galimuyod", "Gregorio del Pilar", "Lidlidda", "Magsingal", "Nagbukel", "Narvacan", "Quirino", "Salcedo", "San Emilio", "San Esteban", "San Ildefonso", "San Juan", "San Vicente", "Santa", "Santa Catalina", "Santa Cruz", "Santa Lucia", "Santa Maria", "Santiago", "Santo Domingo", "Sigay", "Sinait", "Sugpon", "Suyo", "Tagudin", "Vigan City"],
  "Iloilo": ["Provincial Government of Iloilo", "Ajuy", "Alimodian", "Anilao", "Badiangan", "Balasan", "Banate", "Barotac Nuevo", "Barotac Viejo", "Batad", "Bingawan", "Cabatuan", "Calinog", "Carles", "Concepcion", "Dingle", "Dueñas", "Dumangas", "Estancia", "Guimbal", "Igbaras", "Iloilo City", "Janiuay", "Lambunao", "Leganes", "Lemery", "Leon", "Maasin", "Miagao", "Mina", "New Lucena", "Oton", "Passi City", "Pavia", "Pototan", "San Dionisio", "San Enrique", "San Joaquin", "San Miguel", "San Rafael", "Santa Barbara", "Sara", "Tigbauan", "Tubungan", "Zarraga"],
  "Isabela": ["Provincial Government of Isabela", "Alicia", "Angadanan", "Aurora", "Benito Soliven", "Burgos", "Cabagan", "Cabatuan", "Cauayan City", "Cordon", "Delfin Albano", "Dinapigue", "Divilacan", "Echague", "Gamu", "Ilagan City", "Jones", "Luna", "Maconacon", "Mallig", "Naguilian", "Palanan", "Quezon", "Quirino", "Ramon", "Reina Mercedes", "Roxas", "San Agustin", "San Guillermo", "San Isidro", "San Manuel", "San Mariano", "San Mateo", "San Pablo", "Santa Maria", "Santiago City", "Santo Tomas", "Tumauini"],
  "Kalinga": ["Provincial Government of Kalinga", "Balbalan", "Lubuagan", "Pasil", "Pinukpuk", "Rizal", "Tabuk City", "Tanudan", "Tinglayan"],
  "La Union": ["Provincial Government of La Union", "Agoo", "Aringay", "Bacnotan", "Bagulin", "Balaoan", "Bangar", "Bauang", "Burgos", "Caba", "Luna", "Naguilian", "Pugo", "Rosario", "San Fernando City", "San Gabriel", "San Juan", "Santo Tomas", "Santol", "Sudipen", "Tubao"],
  "Laguna": ["Provincial Government of Laguna", "Alaminos", "Bay", "Biñan City", "Cabuyao City", "Calamba City", "Calauan", "Cavinti", "Famy", "Kalayaan", "Liliw", "Los Baños", "Luisiana", "Lumban", "Mabitac", "Magdalena", "Majayjay", "Nagcarlan", "Paete", "Pagsanjan", "Pakil", "Pangil", "Pila", "Rizal", "San Pablo City", "San Pedro City", "Santa Cruz", "Santa Maria", "Santa Rosa City", "Siniloan", "Victoria"],
  "Lanao del Norte": ["Provincial Government of Lanao del Norte", "Bacolod", "Baloi", "Baroy", "Iligan City", "Kapatagan", "Kauswagan", "Kolambugan", "Lala", "Linamon", "Magsaysay", "Maigo", "Matungao", "Munai", "Nunungan", "Pantao Ragat", "Pantar", "Poona Piagapo", "Salvador", "Sapad", "Sultan Naga Dimaporo", "Tagoloan", "Tangcal", "Tubod"],
  "Lanao del Sur": ["Provincial Government of Lanao del Sur", "Amai Manabilang", "Bacolod-Kalawi", "Balabagan", "Balindong", "Bayang", "Binidayan", "Buadiposo-Buntong", "Bubong", "Butig", "Calanogas", "Ditsaan-Ramain", "Ganassi", "Kapai", "Kapatagan", "Lumba-Bayabao", "Lumbaca-Unayan", "Lumbatan", "Lumbayanague", "Madalum", "Madamba", "Maguing", "Malabang", "Marantao", "Marawi City", "Marogong", "Masiu", "Mulondo", "Pagayawan", "Piagapo", "Picong", "Poona Bayabao", "Pualas", "Saguiaran", "Sultan Dumalondong", "Tagoloan II", "Tamparan", "Taraka", "Tubaran", "Tugaya", "Wao"],
  "Leyte": ["Provincial Government of Leyte", "Abuyog", "Alangalang", "Albuera", "Babatngon", "Barugo", "Bato", "Baybay City", "Burauen", "Calubian", "Capoocan", "Carigara", "Dagami", "Dulag", "Hilongos", "Hindang", "Inopacan", "Isabel", "Jaro", "Javier", "Julita", "Kananga", "La Paz", "Leyte (municipality)", "Macarthur", "Mahaplag", "Matag-Ob", "Matalom", "Mayorga", "Merida", "Ormoc City", "Palo", "Palompon", "Pastrana", "San Isidro", "San Miguel", "Santa Fe", "Tabango", "Tabontabon", "Tacloban City", "Tanauan", "Tolosa", "Tunga", "Villaba"],
  "Maguindanao del Norte": ["Provincial Government of Maguindanao del Norte", "Barira", "Buldon", "Cotabato City", "Datu Blah T. Sinsuat", "Datu Odin Sinsuat", "Kabuntalan", "Matanog", "Northern Kabuntalan", "Parang", "Sultan Kudarat", "Sultan Mastura", "Talitay", "Upi"],
  "Maguindanao del Sur": ["Provincial Government of Maguindanao del Sur", "Ampatuan", "Buluan", "Datu Abdullah Sangki", "Datu Anggal Midtimbang", "Datu Hoffer Ampatuan", "Datu Paglas", "Datu Piang", "Datu Salibo", "Datu Saudi Ampatuan", "Datu Unsay", "Gen. S.K. Pendatun", "Guindulungan", "Mamasapano", "Mangudadatu", "Pagagawan", "Pagalungan", "Paglat", "Pandag", "Rajah Buayan", "Shariff Aguak", "Shariff Saydona Mustapha", "South Upi", "Sultan Sa Barongis", "Talayan"],
  "Marinduque": ["Provincial Government of Marinduque", "Boac", "Buenavista", "Gasan", "Mogpog", "Santa Cruz", "Torrijos"],
  "Masbate": ["Provincial Government of Masbate", "Aroroy", "Baleno", "Balud", "Batuan", "Cataingan", "Cawayan", "Claveria", "Dimasalang", "Esperanza", "Mandaon", "Masbate City", "Milagros", "Mobo", "Monreal", "Palanas", "Pio V. Corpus", "Placer", "San Fernando", "San Jacinto", "San Pascual", "Uson"],
  "Misamis Occidental": ["Provincial Government of Misamis Occidental", "Aloran", "Baliangao", "Bonifacio", "Calamba", "Clarin", "Concepcion", "Don Victoriano Chiongbian", "Jimenez", "Lopez Jaena", "Oroquieta City", "Ozamiz City", "Panaon", "Plaridel", "Sapang Dalaga", "Sinacaban", "Tangub City", "Tudela"],
  "Misamis Oriental": ["Provincial Government of Misamis Oriental", "Alubijid", "Balingasag", "Balingoan", "Binuangan", "Cagayan De Oro City", "Claveria", "El Salvador City", "Gingoog City", "Gitagum", "Initao", "Jasaan", "Kinoguitan", "Lagonglong", "Laguindingan", "Libertad", "Lugait", "Magsaysay", "Manticao", "Medina", "Naawan", "Opol", "Salay", "Sugbongcogon", "Tagoloan", "Talisayan", "Villanueva"],
  "Mountain Province": ["Provincial Government of Mountain Province", "Barlig", "Bauko", "Besao", "Bontoc", "Natonin", "Paracelis", "Sabangan", "Sadanga", "Sagada", "Tadian"],
  "Negros Occidental": ["Provincial Government of Negros Occidental", "Bacolod City", "Bago City", "Binalbagan", "Cadiz City", "Calatrava", "Candoni", "Cauayan", "Enrique B. Magalona", "Escalante City", "Himamaylan City", "Hinigaran", "Hinoba-an", "Ilog", "Isabela", "Kabankalan City", "La Carlota City", "La Castellana", "Manapla", "Moises Padilla", "Murcia", "Pontevedra", "Pulupandan", "Sagay City", "Salvador Benedicto", "San Carlos City", "San Enrique", "Silay City", "Sipalay City", "Talisay City", "Toboso", "Valladolid", "Victorias City"],
  "Negros Oriental": ["Provincial Government of Negros Oriental", "Amlan", "Ayungon", "Bacong", "Bais City", "Basay", "Bayawan City", "Bindoy", "Canlaon City", "Dauin", "Dumaguete City", "Guihulngan City", "Jimalalud", "La Libertad", "Mabinay", "Manjuyod", "Pamplona", "San Jose", "Santa Catalina", "Siaton", "Sibulan", "Tanjay City", "Tayasan", "Valencia", "Vallehermoso", "Zamboanguita"],
  "Northern Samar": ["Provincial Government of Northern Samar", "Allen", "Biri", "Bobon", "Capul", "Catarman", "Catubig", "Gamay", "Laoang", "Lapinig", "Las Navas", "Lavezares", "Lope De Vega", "Mapanas", "Mondragon", "Palapag", "Pambujan", "Rosario", "San Antonio", "San Isidro", "San Jose", "San Roque", "San Vicente", "Silvino Lobos", "Victoria"],
  "Nueva Ecija": ["Provincial Government of Nueva Ecija", "Aliaga", "Bongabon", "Cabanatuan City", "Cabiao", "Carranglan", "Cuyapo", "Gabaldon", "Gapan City", "General Mamerto Natividad", "General Tinio", "Guimba", "Jaen", "Laur", "Licab", "Llanera", "Lupao", "Nampicuan", "Palayan City", "Pantabangan", "Peñaranda", "Quezon", "Rizal", "San Antonio", "San Isidro", "San Jose City", "San Leonardo", "Santa Rosa", "Santo Domingo", "Science City of Muñoz", "Talavera", "Talugtug", "Zaragoza"],
  "Nueva Vizcaya": ["Provincial Government of Nueva Vizcaya", "Alfonso Castaneda", "Ambaguio", "Aritao", "Bagabag", "Bambang", "Bayombong", "Diadi", "Dupax del Norte", "Dupax del Sur", "Kasibu", "Kayapa", "Quezon", "Santa Fe", "Solano", "Villaverde"],
  "Occidental Mindoro": ["Provincial Government of Occidental Mindoro", "Abra De Ilog", "Calintaan", "Looc", "Lubang", "Magsaysay", "Mamburao", "Paluan", "Rizal", "Sablayan", "San Jose", "Santa Cruz"],
  "Oriental Mindoro": ["Provincial Government of Oriental Mindoro", "Baco", "Bansud", "Bongabong", "Bulalacao", "Calapan City", "Gloria", "Mansalay", "Naujan", "Pinamalayan", "Pola", "Puerto Galera", "Roxas", "San Teodoro", "Socorro", "Victoria"],
  "Palawan": ["Provincial Government of Palawan", "Aborlan", "Agutaya", "Araceli", "Balabac", "Bataraza", "Brooke's Point", "Busuanga", "Cagayancillo", "Coron", "Culion", "Cuyo", "Dr. Jose P. Rizal", "Dumaran", "El Nido", "Kalayaan", "Linapacan", "Magsaysay", "Narra", "Puerto Princesa City", "Quezon", "Roxas", "San Vicente", "Sofronio Española", "Taytay"],
  "Pampanga": ["Provincial Government of Pampanga", "Angeles City", "Apalit", "Arayat", "Bacolor", "Candaba", "Floridablanca", "Guagua", "Lubao", "Mabalacat City", "Macabebe", "Magalang", "Masantol", "Mexico", "Minalin", "Porac", "San Fernando City", "San Luis", "San Simon", "Santa Ana", "Santa Rita", "Sasmuan", "Sto. Tomas"],
  "Pangasinan": ["Provincial Government of Pangasinan", "Agno", "Aguilar", "Alaminos City", "Alcala", "Anda", "Asingan", "Balungao", "Bani", "Basista", "Bautista", "Bayambang", "Binalonan", "Binmaley", "Bolinao", "Bugallon", "Burgos", "Calasiao", "Dagupan City", "Dasol", "Infanta", "Labrador", "Laoac", "Lingayen", "Mabini", "Malasiqui", "Manaoag", "Mangaldan", "Mangatarem", "Mapandan", "Natividad", "Pozorrubio", "Rosales", "San Carlos City", "San Fabian", "San Jacinto", "San Manuel", "San Nicolas", "San Quintin", "Santa Barbara", "Santa Maria", "Santo Tomas", "Sison", "Sual", "Tayug", "Umingan", "Urbiztondo", "Urdaneta City", "Villasis"],
  "Quezon": ["Provincial Government of Quezon", "Agdangan", "Alabat", "Atimonan", "Buenavista", "Burdeos", "Calauag", "Candelaria", "Catanauan", "Dolores", "General Luna", "General Nakar", "Guinayangan", "Gumaca", "Infanta", "Jomalig", "Lopez", "Lucban", "Lucena City", "Macalelon", "Mauban", "Mulanay", "Padre Burgos", "Pagbilao", "Panukulan", "Patnanungan", "Perez", "Pitogo", "Plaridel", "Polillo", "Quezon (municipality)", "Real", "Sampaloc", "San Andres", "San Antonio", "San Francisco", "San Narciso", "Sariaya", "Tagkawayan", "Tayabas City", "Tiaong", "Unisan"],
  "Quirino": ["Provincial Government of Quirino", "Aglipay", "Cabarroguis", "Diffun", "Maddela", "Nagtipunan", "Saguday"],
  "Rizal": ["Provincial Government of Rizal", "Angono", "Antipolo City", "Baras", "Binangonan", "Cainta", "Cardona", "Jala-Jala", "Morong", "Pililla", "Rodriguez", "San Mateo", "Tanay", "Taytay", "Teresa"],
  "Romblon": ["Provincial Government of Romblon", "Alcantara", "Banton", "Cajidiocan", "Calatrava", "Concepcion", "Corcuera", "Ferrol", "Looc", "Magdiwang", "Odiongan", "Romblon (municipality)", "San Agustin", "San Andres", "San Fernando", "San Jose", "Santa Fe", "Santa Maria"],
  "Samar": ["Provincial Government of Samar", "Almagro", "Basey", "Calbayog City", "Calbiga", "Catbalogan City", "Daram", "Gandara", "Hinabangan", "Jiabong", "Marabut", "Matuguinao", "Motiong", "Pagsanghan", "Paranas", "Pinabacdao", "San Jorge", "San Jose De Buan", "San Sebastian", "Santa Margarita", "Santa Rita", "Santo Niño", "Tagapul-An", "Talalora", "Tarangnan", "Villareal", "Zumarraga"],
  "Sarangani": ["Provincial Government of Sarangani", "Alabel", "Glan", "Kiamba", "Maasim", "Maitum", "Malapatan", "Malungon"],
  "Siquijor": ["Provincial Government of Siquijor", "Enrique Villanueva", "Larena", "Lazi", "Maria", "San Juan", "Siquijor (municipality)"],
  "Sorsogon": ["Provincial Government of Sorsogon", "Barcelona", "Bulan", "Bulusan", "Casiguran", "Castilla", "Donsol", "Gubat", "Irosin", "Juban", "Magallanes", "Matnog", "Pilar", "Prieto Diaz", "Santa Magdalena", "Sorsogon City"],
  "South Cotabato": ["Provincial Government of South Cotabato", "Banga", "General Santos City", "Koronadal City", "Lake Sebu", "Norala", "Polomolok", "Santo Niño", "Surallah", "T'Boli", "Tampakan", "Tantangan", "Tupi"],
  "Southern Leyte": ["Provincial Government of Southern Leyte", "Anahawan", "Bontoc", "Hinunangan", "Hinundayan", "Libagon", "Liloan", "Limasawa", "Maasin City", "Macrohon", "Malitbog", "Padre Burgos", "Pintuyan", "Saint Bernard", "San Francisco", "San Juan", "San Ricardo", "Silago", "Sogod", "Tomas Oppus"],
  "Sultan Kudarat": ["Provincial Government of Sultan Kudarat", "Bagumbayan", "Columbio", "Esperanza", "Isulan", "Kalamansig", "Lambayong", "Lebak", "Lutayan", "Palimbang", "President Quirino", "Sen. Ninoy Aquino", "Tacurong City"],
  "Sulu": ["Provincial Government of Sulu", "Hadji Panglima Tahil", "Indanan", "Jolo", "Kalingalan Caluang", "Lugus", "Luuk", "Maimbung", "Old Panamao", "Omar", "Pandami", "Panglima Estino", "Pangutaran", "Parang", "Pata", "Patikul", "Siasi", "Talipao", "Tapul", "Tongkil"],
  "Surigao del Norte": ["Provincial Government of Surigao del Norte", "Alegria", "Bacuag", "Burgos", "Claver", "Dapa", "Del Carmen", "General Luna", "Gigaquit", "Mainit", "Malimono", "Pilar", "Placer", "San Benito", "San Francisco", "San Isidro", "Santa Monica", "Sison", "Socorro", "Surigao City", "Tagana-An", "Tubod"],
  "Surigao del Sur": ["Provincial Government of Surigao del Sur", "Barobo", "Bayabas", "Bislig City", "Cagwait", "Cantilan", "Carmen", "Carrascal", "Cortes", "Hinatuan", "Lanuza", "Lianga", "Lingig", "Madrid", "Marihatag", "San Agustin", "San Miguel", "Tagbina", "Tago", "Tandag City"],
  "Tarlac": ["Provincial Government of Tarlac", "Anao", "Bamban", "Camiling", "Capas", "Concepcion", "Gerona", "La Paz", "Mayantoc", "Moncada", "Paniqui", "Pura", "Ramos", "San Clemente", "San Jose", "San Manuel", "Santa Ignacia", "Tarlac City", "Victoria"],
  "Tawi-Tawi": ["Provincial Government of Tawi-Tawi", "Bongao", "Languyan", "Mapun", "Panglima Sugala", "Sapa-Sapa", "Sibutu", "Simunul", "Sitangkai", "South Ubian", "Tandubas", "Turtle Islands"],
  "Zambales": ["Provincial Government of Zambales", "Botolan", "Cabangan", "Candelaria", "Castillejos", "Iba", "Masinloc", "Olongapo City", "Palauig", "San Antonio", "San Felipe", "San Marcelino", "San Narciso", "Santa Cruz", "Subic"],
  "Zamboanga Sibugay": ["Provincial Government of Zamboanga Sibugay", "Alicia", "Buug", "Diplahan", "Imelda", "Ipil", "Kabasalan", "Mabuhay", "Malangas", "Naga", "Olutanga", "Payao", "Roseller Lim", "Siay", "Talusan", "Titay", "Tungawan"],
  "Zamboanga del Norte": ["Provincial Government of Zamboanga del Norte", "Baliguian", "Dapitan City", "Dipolog City", "Godod", "Gutalac", "Jose Dalman", "Kalawit", "Katipunan", "La Libertad", "Labason", "Leon T. Postigo", "Liloy", "Manukan", "Mutia", "Piñan", "Polanco", "Pres. Manuel A. Roxas", "Rizal", "Salug", "Sergio Osmeña Sr.", "Siayan", "Sibuco", "Sibutad", "Sindangan", "Siocon", "Sirawai", "Tampilisan"],
  "Zamboanga del Sur": ["Provincial Government of Zamboanga del Sur", "Aurora", "Bayog", "Dimataling", "Dinas", "Dumalinao", "Dumingag", "Guipos", "Josefina", "Kumalarang", "Labangan", "Lakewood", "Lapuyan", "Mahayag", "Margosatubig", "Midsalip", "Molave", "Pagadian City", "Pitogo", "Ramon Magsaysay", "San Miguel", "San Pablo", "Sominot", "Tabina", "Tambulig", "Tigbao", "Tukuran", "Vincenzo A. Sagun", "Zamboanga City"],
  "HUC, NCR and other cities not under a province": ["Angeles City", "Bacolod City", "Baguio City", "Butuan City", "Cagayan De Oro City", "Caloocan City (NCR)", "Cebu City", "Davao City", "General Santos City", "Iligan City", "Iloilo City", "Isabela City", "Kadayangan (Special Geographic Area, BARMM)", "Kapalawan (Special Geographic Area, BARMM)", "Lapu-Lapu City", "Las Piñas City (NCR)", "Ligawasan (Special Geographic Area, BARMM)", "Lucena City", "Makati City (NCR)", "Malabon City (NCR)", "Malidegao (Special Geographic Area, BARMM)", "Mandaluyong City (NCR)", "Mandaue City", "Manila City (NCR)", "Marikina City (NCR)", "Muntinlupa City (NCR)", "Nabalawag (Special Geographic Area, BARMM)", "Navotas City (NCR)", "Old Kaabakan (Special Geographic Area, BARMM)", "Olongapo City", "Pahamuddin (Special Geographic Area, BARMM)", "Parañaque City (NCR)", "Pasay City (NCR)", "Pasig City (NCR)", "Pateros (NCR)", "Puerto Princesa City", "Quezon City (NCR)", "San Juan City (NCR)", "Tacloban City", "Taguig City (NCR)", "Tugunan (Special Geographic Area, BARMM)", "Valenzuela City (NCR)", "Zamboanga City"]
};

function buildLguDropdowns() {
  if (FORM_ID.indexOf('PASTE') === 0) throw new Error('Put the form ID in FORM_ID first.');
  const form = FormApp.openById(FORM_ID);
  const T = FormApp.ItemType;

  // 1. Find the Province question and the next existing section after it.
  let items = form.getItems();
  const prov = items.find(function (it) {
    return /^province\b/i.test(it.getTitle().trim()) &&
           (it.getType() === T.LIST || it.getType() === T.MULTIPLE_CHOICE);
  });
  if (!prov) throw new Error('Could not find a dropdown or multiple-choice question titled "Province".');
  const isOurs = function (it) {
    const t = it.getTitle();
    return it.getType() === T.PAGE_BREAK && (t.indexOf(SECTION_PREFIX) === 0 || t === FALLBACK_TITLE);
  };
  const nextBreak = items.find(function (it) {
    return it.getIndex() > prov.getIndex() && it.getType() === T.PAGE_BREAK && !isOurs(it);
  });
  if (!nextBreak) throw new Error('The Province question must be followed by another section (page break).');
  const nextPage = nextBreak.asPageBreakItem();

  // 2. Fallback section (typed answer), placed just before the next section.
  let fallback = items.find(function (it) { return it.getType() === T.PAGE_BREAK && it.getTitle() === FALLBACK_TITLE; });
  if (!fallback) {
    const pb = form.addPageBreakItem().setTitle(FALLBACK_TITLE)
      .setHelpText('Please type the name of your LGU and its province.');
    moveBefore_(form, pb, nextBreak);
    const q = form.addTextItem().setTitle(FALLBACK_QUESTION).setRequired(true);
    moveBefore_(form, q, nextBreak);
    fallback = form.getItemById(pb.getId());
  }
  const fallbackPage = fallback.asPageBreakItem();

  // 3. One section per province (+ the HUC/NCR section), before the fallback.
  const existing = {};
  form.getItems(T.PAGE_BREAK).forEach(function (it) {
    if (it.getTitle().indexOf(SECTION_PREFIX) === 0) existing[it.getTitle().slice(SECTION_PREFIX.length)] = it;
  });
  const pageFor = {};
  Object.keys(LGU_LISTS).forEach(function (name, k) {
    if (existing[name]) { pageFor[name] = existing[name].asPageBreakItem(); return; }
    const pb = form.addPageBreakItem().setTitle(SECTION_PREFIX + name);
    moveBefore_(form, pb, fallback);
    const list = form.addListItem().setTitle('LGU Name').setHelpText(LIST_HELP).setRequired(true);
    const choices = LGU_LISTS[name].map(function (lab) { return list.createChoice(lab, nextPage); });
    choices.push(list.createChoice(NOT_LISTED, fallbackPage));
    list.setChoices(choices);
    moveBefore_(form, list, fallback);
    pageFor[name] = pb;
    if (k % 10 === 0) Logger.log('Added section ' + (k + 1) + ' of ' + Object.keys(LGU_LISTS).length + ': ' + name);
  });

  // 4. Send each Province choice to its section.
  const norm = function (s) {
    return String(s).toLowerCase().normalize('NFD').replace(/[̀-ͯ]/g, '')
      .replace(/\(.*?\)/g, ' ').replace(/^\s*province of\s+/, '').replace(/[^a-z0-9]+/g, ' ').trim();
  };
  const byNorm = {};
  Object.keys(pageFor).forEach(function (name) { byNorm[norm(name)] = pageFor[name]; });
  const typed = prov.getType() === T.LIST ? prov.asListItem() : prov.asMultipleChoiceItem();
  const unmatched = [];
  const newChoices = typed.getChoices().map(function (c) {
    const v = c.getValue();
    let target = byNorm[norm(v)];
    if (!target && /huc|ncr|metro manila|not applicable|highly urbani[sz]ed/i.test(v)) target = pageFor[OTHER_SECTION];
    if (!target) { unmatched.push(v); target = fallbackPage; }
    return typed.createChoice(v, target);
  });
  typed.setChoices(newChoices);

  // 5. Remove the old free-text LGU Name question (past answers stay in the sheet).
  if (DELETE_OLD_LGU_QUESTION) {
    const firstOurs = pageFor[Object.keys(pageFor)[0]].getIndex();
    form.getItems(T.TEXT).forEach(function (it) {
      if (/^lgu name/i.test(it.getTitle().trim()) && it.getTitle() !== FALLBACK_QUESTION &&
          it.getIndex() < firstOurs) {
        Logger.log('Removed old question: ' + it.getTitle());
        form.deleteItem(it);
      }
    });
  }

  Logger.log('Done. ' + Object.keys(pageFor).length + ' LGU sections.');
  Logger.log(unmatched.length ? 'Province choices sent to "not listed" (check these): ' + unmatched.join(' | ')
                              : 'Every Province choice was matched to a section.');
}

function moveBefore_(form, typedItem, anchor) {
  form.moveItem(form.getItemById(typedItem.getId()), anchor.getIndex());
}

#!/usr/bin/env python3
"""
Generate synthetic datasets (Dataset 1 and Dataset 2) for fuzzy-matching testing.

Dataset 1 (higher quality):
  Columns: id, first_name, last_name, ssn, dob, dob_year, dob_month, dob_year_month

Dataset 2 (lower quality NGO administrative data):
  Columns: id, first_name, last_name, ssn, dob_year, dob_month, dob_year_month
  (At most one of the three DOB fields is populated per record.)

Also outputs ground_truth.csv in the same directory for later evaluation only
(the matching script must remain independent and never read ground_truth.csv).
"""

from __future__ import annotations

import argparse
import csv
import datetime as dt
import os
import random
import unicodedata
from pathlib import Path
from typing import Dict, List, Optional, Tuple


# ---------------------------------------------------------------------------
# Cultural Name Pools (Weighted toward realistic frequency distributions)
# ---------------------------------------------------------------------------

# Format: (canonical_first, [nicknames_or_variants])
ANGLICAN_FIRST_NAMES: List[Tuple[str, List[str]]] = [
    ("John", ["Jack", "Johnny", "Jay", "J", "J."]),
    ("William", ["Bill", "Billy", "Will", "Willy", "Liam", "W", "W."]),
    ("James", ["Jim", "Jimmy", "Jamie", "J", "J."]),
    ("Robert", ["Bob", "Bobby", "Rob", "Robbie", "R", "R."]),
    ("Michael", ["Mike", "Mikey", "Mick", "M", "M."]),
    ("David", ["Dave", "Davey", "D", "D."]),
    ("Richard", ["Rick", "Ricky", "Rich", "Dick", "R", "R."]),
    ("Joseph", ["Joe", "Joey", "J", "J."]),
    ("Thomas", ["Tom", "Tommy", "T", "T."]),
    ("Charles", ["Charlie", "Chuck", "Chas", "C", "C."]),
    ("Christopher", ["Chris", "Topher", "Kit", "C", "C."]),
    ("Daniel", ["Dan", "Danny", "D", "D."]),
    ("Matthew", ["Matt", "Matty", "M", "M."]),
    ("Anthony", ["Tony", "Ant", "A", "A."]),
    ("Donald", ["Don", "Donnie", "D", "D."]),
    ("Steven", ["Steve", "Stevie", "Stephen"]),
    ("Andrew", ["Andy", "Drew", "A", "A."]),
    ("Kenneth", ["Ken", "Kenny", "K", "K."]),
    ("Joshua", ["Josh", "J", "J."]),
    ("Edward", ["Ed", "Eddie", "Ted", "Teddy", "Ned"]),
    ("Ronald", ["Ron", "Ronnie", "R", "R."]),
    ("Timothy", ["Tim", "Timmy", "T", "T."]),
    ("Jonathan", ["Jon", "Johnny", "Nathan", "J"]),
    ("Benjamin", ["Ben", "Benny", "Benji"]),
    ("Nicholas", ["Nick", "Nicky"]),
    ("Samuel", ["Sam", "Sammy"]),
    ("Alexander", ["Alex", "Al", "Xander"]),
    ("Patrick", ["Pat", "Paddy"]),
    ("Gregory", ["Greg"]),
    ("Raymond", ["Ray"]),
    ("Lawrence", ["Larry", "Laurence"]),
    ("Henry", ["Hank", "Harry"]),
    ("Peter", ["Pete"]),
    ("Walter", ["Walt", "Wally"]),
    ("Arthur", ["Art", "Artie"]),
    ("Mary", ["Marie", "Mae", "M", "M."]),
    ("Patricia", ["Pat", "Patty", "Trish", "Tricia"]),
    ("Jennifer", ["Jen", "Jenny", "Jenn", "J", "J."]),
    ("Elizabeth", ["Liz", "Lizzie", "Beth", "Betty", "Betsy", "Eliza", "E", "E."]),
    ("Laura", ["Laurie", "Lori"]),
    ("Erin", ["E"]),
    ("Betsy", ["Bets", "Beth"]),
    ("Heather", ["Heath"]),
    ("Megan", ["Meg"]),
    ("Molly", ["Moll"]),
    ("Claire", ["Clare"]),
    ("Hannah", ["Han"]),
    ("Grace", ["Gracie"]),
    ("Olivia", ["Liv", "Livvy"]),
    ("Emma", ["Em"]),
    ("Liam", ["Lee"]),
    ("Ryan", ["Ry"]),
    ("Owen", ["O"]),
    ("Dylan", ["Dyl"]),
    ("Connor", ["Con"]),
    ("Ethan", ["E"]),
    ("Trevor", ["Trev"]),
    ("Keith", ["K"]),
    ("Bruce", ["B"]),
    ("Brian", ["Bri"]),
    ("Kevin", ["Kev"]),
    ("Jason", ["Jay", "J"]),
    ("Justin", ["J"]),
    ("Scott", ["Scotty"]),
    ("Linda", ["Lin", "Lindy"]),
    ("Barbara", ["Barb", "Barbie", "Babs"]),
    ("Susan", ["Sue", "Susie", "Suzy", "Suzanne"]),
    ("Jessica", ["Jess", "Jessie"]),
    ("Sarah", ["Sara", "Sally"]),
    ("Margaret", ["Maggie", "Meg", "Peg", "Peggy", "Marge"]),
    ("Karen", ["Kari", "K", "K."]),
    ("Nancy", ["Nan"]),
    ("Sandra", ["Sandy", "Sandi"]),
    ("Ashley", ["Ash"]),
    ("Kimberly", ["Kim", "Kimmy"]),
    ("Emily", ["Em", "Emmy"]),
    ("Amanda", ["Mandy", "Amy"]),
    ("Dorothy", ["Dot", "Dotty", "Dolly"]),
    ("Rebecca", ["Becky", "Becca"]),
    ("Katherine", ["Kate", "Katie", "Kathy", "Cathy", "Catherine"]),
    ("Christine", ["Chris", "Christy", "Christina", "Tina"]),
    ("Deborah", ["Deb", "Debbie", "Debra"]),
    ("Stephanie", ["Steph", "Stephie"]),
    ("Carolyn", ["Carol", "Carrie"]),
    ("Sharon", ["Shari"]),
    ("Cynthia", ["Cindy"]),
    ("Kathleen", ["Kathy", "Kate", "Katie"]),
    ("Victoria", ["Vicky", "Tori"]),
    ("Jacqueline", ["Jackie"]),
    ("Abigail", ["Abby"]),
    ("Madeline", ["Maddie", "Maddy"]),
]

ANGLICAN_COMPOUND_FIRST: List[str] = [
    "Mary-Ann", "Mary-Beth", "Betty-Sue", "Jo-Ann", "Billy-Bob",
    "Sarah-Jane", "Anna-Marie", "Lee-Ann", "John-Paul",
]

ANGLICAN_LAST_NAMES: List[str] = [
    "Smith", "Johnson", "Williams", "Brown", "Jones", "Miller", "Davis",
    "Wilson", "Moore", "Taylor", "Anderson", "Thomas", "Jackson", "White",
    "Harris", "Martin", "Thompson", "Robinson", "Clark", "Lewis", "Walker",
    "Hall", "Allen", "Young", "King", "Wright", "Scott", "Green", "Baker",
    "Adams", "Nelson", "Hill", "Campbell", "Mitchell", "Roberts", "Carter",
    "Phillips", "Evans", "Turner", "Parker", "Edwards", "Collins", "Stewart",
    "Morris", "Rogers", "Reed", "Cook", "Morgan", "Bell", "Murphy", "Bailey",
    "Cooper", "Richardson", "Cox", "Howard", "Ward", "Brooks", "Watson",
    "Sanders", "Price", "Bennett", "Wood", "Barnes", "Ross", "Henderson",
    "Coleman", "Jenkins", "Perry", "Powell", "Long", "Patterson", "Hughes",
    "Washington", "Butler", "Simmons", "Foster", "Bryant", "Alexander",
    "Russell", "Griffin", "Hayes", "Myers", "Ford", "Hamilton", "Graham",
    "Sullivan", "Wallace", "Woods", "Cole", "West", "Jordan", "Owens",
    "Reynolds", "Fisher", "Ellis", "Harrison", "Gibson", "McDonald", "O'Connor",
    "O'Brien", "MacLeod", "McCarthy", "Gallagher", "Simpson", "Ferguson",
]

SPANISH_FIRST_NAMES: List[Tuple[str, List[str]]] = [
    ("José", ["Pepe", "Joselito", "J", "J."]),
    ("Juan", ["Juanito", "J", "J."]),
    ("Carlos", ["Carlitos", "Charly", "C", "C."]),
    ("Luis", ["Luisito", "L", "L."]),
    ("Miguel", ["Migue", "Mike", "M", "M."]),
    ("Ángel", ["Angelito", "A", "A."]),
    ("Jesús", ["Chuy", "Chucho", "J"]),
    ("Alejandro", ["Alex", "Ale", "Jandro"]),
    ("Francisco", ["Paco", "Pancho", "Fran", "Cisco"]),
    ("Antonio", ["Toño", "Tony", "Tono"]),
    ("Manuel", ["Manny", "Manolo", "Manu"]),
    ("Alberto", ["Beto", "Berto", "Al"]),
    ("Eduardo", ["Lalo", "Edu", "Ed"]),
    ("Roberto", ["Beto", "Rob", "Tito"]),
    ("Fernando", ["Nando", "Fer", "Fernie"]),
    ("Enrique", ["Quique", "Kike", "Henry"]),
    ("Javier", ["Javi", "Xavi"]),
    ("Rafael", ["Rafa", "Felo"]),
    ("Raúl", ["Raulito"]),
    ("Andrés", ["Andy"]),
    ("Martín", ["Tincho"]),
    ("Diego", ["Dieguito"]),
    ("Gabriel", ["Gaby", "Gabo"]),
    ("Héctor", ["Tito"]),
    ("Óscar", ["Os"]),
    ("Pedro", ["Pedrito", "Pete"]),
    ("Sergio", ["Checo"]),
    ("Víctor", ["Vic"]),
    ("Guillermo", ["Memo", "Guille", "Will"]),
    ("Ignacio", ["Nacho"]),
    ("Ricardo", ["Ricky", "Rigo"]),
    ("Arturo", ["Art"]),
    ("Jorge", ["George", "Coque"]),
    ("Ernesto", ["Neto"]),
    ("Rodolfo", ["Fito", "Rudy"]),
    ("María", ["Mari", "Mary", "M", "M."]),
    ("Guadalupe", ["Lupe", "Lupita"]),
    ("Sofía", ["Sofi"]),
    ("Isabella", ["Isa", "Bella"]),
    ("Valentina", ["Vale", "Val"]),
    ("Camila", ["Cami"]),
    ("Valeria", ["Vale"]),
    ("Lucía", ["Lu", "Lucy"]),
    ("Mariana", ["Mari", "Nana"]),
    ("Gabriela", ["Gaby"]),
    ("Alejandra", ["Ale", "Alex"]),
    ("Carmen", ["Carmencita"]),
    ("Rosa", ["Rosita"]),
    ("Ana", ["Anita"]),
    ("Elena", ["Elenita"]),
    ("Patricia", ["Paty", "Pat"]),
    ("Verónica", ["Vero"]),
    ("Mónica", ["Moni"]),
    ("Beatriz", ["Bea", "Bety"]),
    ("Rocío", ["Chío"]),
    ("Teresa", ["Tere"]),
    ("Dolores", ["Lola", "Lolita"]),
    ("Concepción", ["Concha", "Connie"]),
    ("Josefina", ["Fina", "Chepa"]),
    ("Inés", ["Inesita"]),
    ("Ángeles", ["Angie"]),
    ("Ximena", ["Xime", "Jimena"]),
    ("Estefanía", ["Fanny", "Estefi"]),
]

SPANISH_COMPOUND_FIRST: List[str] = [
    "José-Luis", "Juan-Carlos", "María-José", "Ana-María",
    "María-Fernanda", "José-Antonio", "Luis-Ángel", "María-Elena",
    "Juan-Pablo", "Rosa-María", "José-Manuel", "Luz-María",
]

SPANISH_LAST_NAMES: List[str] = [
    "García", "Hernández", "Martínez", "López", "González", "Pérez",
    "Rodríguez", "Sánchez", "Ramírez", "Cruz", "Flores", "Gómez",
    "Morales", "Vázquez", "Reyes", "Jiménez", "Torres", "Díaz",
    "Gutiérrez", "Ruiz", "Mendoza", "Aguilar", "Ortiz", "Moreno",
    "Castillo", "Romero", "Álvarez", "Chávez", "Rivera", "Ramos",
    "Delgado", "Domínguez", "Vargas", "Castro", "Peña", "Núñez",
    "Muñoz", "León", "Ríos", "Mejía", "Guzmán", "Cortés", "Méndez",
    "Velázquez", "Calderón", "Ávila", "Ibáñez", "Suárez", "Báez",
    "Salazar", "Sandoval", "Medina", "Herrera", "Vega", "Campos",
    "Guerrero", "Estrada", "Contreras", "Fuentes", "Espinoza",
    "Carrillo", "Navarro", "Cabrera", "Soto", "Miranda", "Acosta",
    "Solís", "Cárdenas", "Valdez", "Montoya", "Pacheco", "Orozco",
    "Serrano", "Bautista", "Molina", "Silva", "Rosales", "Rojas",
    "Ibarra", "Cervantes", "Ayala", "Zavala", "Escobar", "Trujillo",
    "Zamora", "Padilla", "Figueroa", "Maldonado", "Benítez", "Pineda",
]

OTHER_FIRST_NAMES: List[Tuple[str, List[str]]] = [
    # Interleaved across Indian/South Asian, East/SE Asian, Middle Eastern, European (Latin script)
    # Indian / South Asian
    ("Priya", ["Pri"]),
    ("Rajesh", ["Raj"]),
    ("Aarav", ["Aar"]),
    ("Ananya", ["Ana"]),
    ("Vikram", ["Vik"]),
    ("Arjun", ["Arj"]),
    ("Neha", ["Ne"]),
    ("Rahul", ["Ra"]),
    ("Aditya", ["Adi"]),
    ("Pooja", ["Poo"]),
    ("Sanjay", ["Sanj"]),
    ("Siddharth", ["Sid"]),
    ("Divya", ["Div"]),
    ("Rohan", ["Ro"]),
    ("Meera", ["Me"]),
    ("Deepak", ["Deep"]),
    ("Kavita", ["Kavi"]),
    ("Nikhil", ["Nik"]),
    ("Shreya", ["Shrey"]),
    ("Amit", ["Ami"]),
    ("Sunita", ["Suni"]),
    ("Suresh", ["Sur"]),
    ("Anjali", ["Anj"]),
    ("Vivek", ["Viv"]),
    ("Kiran", ["Kir"]),
    ("Lakshmi", ["Laxmi"]),
    ("Manish", ["Mani"]),
    ("Nisha", ["Nish"]),
    ("Ramesh", ["Ram"]),
    ("Sneha", ["Sne"]),
    ("Varun", ["Var"]),
    ("Riya", ["Ri"]),
    ("Karan", ["Kar"]),
    ("Smita", ["Smi"]),
    # East & Southeast Asian (Chinese, Vietnamese, Korean, Japanese, Filipino)
    ("Wei", ["W"]),
    ("Minh", ["M"]),
    ("Kenji", ["Ken"]),
    ("Jing", ["J"]),
    ("Linh", ["Lin"]),
    ("Yuki", ["Yu"]),
    ("Ming", ["M"]),
    ("Hùng", ["Hung"]),
    ("Hui", ["H"]),
    ("Thảo", ["Thao"]),
    ("Mei", ["May"]),
    ("Tuấn", ["Tuan"]),
    ("Fang", ["F"]),
    ("Dũng", ["Dung"]),
    ("Lei", ["L"]),
    ("Hương", ["Huong"]),
    ("Xin", ["X"]),
    ("Trang", ["Tra"]),
    ("Yan", ["Y"]),
    ("Ngọc", ["Ngoc"]),
    ("Ying", ["Y"]),
    ("Phúc", ["Phuc"]),
    ("Jun", ["J"]),
    ("Quân", ["Quan"]),
    ("Yong", ["Y"]),
    ("Khánh", ["Khanh"]),
    ("Tao", ["T"]),
    ("Lan", ["L"]),
    ("Jie", ["J"]),
    ("Mai", ["M"]),
    ("Qiang", ["Q"]),
    ("Hải", ["Hai"]),
    ("Chao", ["C"]),
    ("Phương", ["Phuong"]),
    ("Hao", ["H"]),
    ("Bảo", ["Bao"]),
    ("Ling", ["L"]),
    ("Takashi", ["Tak"]),
    ("Yumi", ["Yu"]),
    ("Hiroshi", ["Hiro"]),
    ("Keiko", ["Kei"]),
    ("Daisuke", ["Dai"]),
    ("Naomi", ["Nao"]),
    ("Sakura", ["Saku"]),
    ("Min-Jun", ["Minjun", "Min"]),
    ("Seo-Yun", ["Seoyun"]),
    ("Ji-Hoon", ["Jihoon"]),
    ("Ji-Yeon", ["Jiyeon"]),
    ("Hyun-Woo", ["Hyunwoo"]),
    ("Soo-Jin", ["Soojin"]),
    ("Eun-Ji", ["Eunji"]),
    ("Tae-Hyun", ["Taehyun"]),
    ("Min-Ji", ["Minji"]),
    ("Jae-Won", ["Jaewon"]),
    # Middle Eastern / Arabic / Persian
    ("Mohammed", ["Mo", "Moh", "Muhammad", "Mohamed"]),
    ("Ahmed", ["Ahmet", "A", "A."]),
    ("Hassan", ["Has"]),
    ("Omar", ["O"]),
    ("Fatima", ["Fati", "Fatma"]),
    ("Aisha", ["Aish"]),
    ("Zainab", ["Zaynab", "Zai"]),
    ("Ali", ["Al"]),
    ("Tariq", ["Tar"]),
    ("Leila", ["Layla"]),
    ("Yusuf", ["Joseph"]),
    ("Nadia", ["Nad"]),
    # French / Francophone
    ("Jean", ["J", "J."]),
    ("Stéphane", ["Stephane", "Steph"]),
    ("Stephan", ["Stef", "Steve"]),
    ("Pierre", ["Pete", "P"]),
    ("François", ["Frank", "Franck"]),
    ("André", ["Andy", "Dred"]),
    ("René", ["Ren"]),
    ("Sébastien", ["Seb", "Bas"]),
    ("Christophe", ["Chris"]),
    ("Olivier", ["Oli"]),
    ("Julien", ["Jules"]),
    ("Élodie", ["Elo"]),
    ("Chloé", ["Chlo"]),
    ("Zoé", ["Zo"]),
    ("Céline", ["Cel"]),
    ("Amélie", ["Amy"]),
    ("Noël", ["Noel"]),
    ("Thérèse", ["Tess", "Teri"]),
    ("Nathalie", ["Nat", "Natalie"]),
    ("Valérie", ["Val"]),
    # German / Polish / Central European
    ("Jürgen", ["Jurgen", "J"]),
    ("Günther", ["Gunter"]),
    ("Stefan", ["Stef", "Steve"]),
    ("Lukas", ["Luke"]),
    ("Łukasz", ["Luke", "Lukas"]),
    ("Tomasz", ["Tom", "Tomek"]),
    ("Piotr", ["Peter", "Piotrek"]),
    ("Michał", ["Mike", "Michal"]),
    ("Krzysztof", ["Chris", "Krzys"]),
    ("Paweł", ["Paul", "Pawel"]),
    ("Katarzyna", ["Kasia", "Kate"]),
    ("Małgorzata", ["Gosia", "Margaret"]),
    ("Agnieszka", ["Agnes", "Aga"]),
    ("Zofia", ["Zosia", "Sophie"]),
    # Italian
    ("Giuseppe", ["Peppe", "Joe", "Beppe"]),
    ("Giovanni", ["Gio", "John"]),
    ("Matteo", ["Matt"]),
    ("Lorenzo", ["Enzo", "Loren"]),
    ("Alessandro", ["Alex", "Ale"]),
    ("Chiara", ["Kiara"]),
    ("Giulia", ["Julia"]),
    ("Francesca", ["Fran", "Cesca"]),
    # Irish / Portuguese
    ("Seán", ["Shawn"]),
    ("Siobhán", ["Shiv"]),
    ("João", ["John", "Joao"]),
    ("Tiago", ["Tigo"]),
]

OTHER_COMPOUND_FIRST: List[str] = [
    "Jean-Marie", "Jean-Luc", "Jean-Pierre", "Marie-Claire",
    "Anne-Sophie", "Pier-Luc", "Marc-Antoine", "Minh-Anh",
    "Quốc-Bảo", "Thanh-Hương", "Xiao-Ming", "Mei-Ling", "Wen-Hao",
    "Min-Jun", "Ji-Hoon", "Soo-Jin", "Hyun-Woo",
]

OTHER_LAST_NAMES: List[str] = [
    # Indian / South Asian
    "Patel", "Sharma", "Singh", "Kumar", "Gupta", "Desai", "Reddy", "Nair",
    "Iyer", "Chowdhury", "Shah", "Mehta", "Joshi", "Rao", "Verma", "Mishra",
    "Agarwal", "Kapoor", "Malhotra", "Kulkarni", "Jain", "Bose", "Sen",
    "Chatterjee", "Mukherjee", "Banerjee", "Das", "Dutta", "Ghosh", "Menon",
    "Pillai", "Naidu", "Bhatt", "Pandey", "Tiwari", "Yadav", "Kaur", "Sinha",
    # Chinese
    "Chen", "Wang", "Li", "Zhang", "Liu", "Yang", "Huang", "Wu", "Zhou",
    "Xu", "Sun", "Ma", "Zhu", "Hu", "Guo", "He", "Gao", "Lin", "Luo",
    "Zheng", "Liang", "Xie", "Tang", "Song", "Feng", "Yu", "Deng", "Cao",
    # Vietnamese
    "Nguyễn", "Trần", "Lê", "Phạm", "Hoàng", "Huỳnh", "Phan", "Vũ", "Võ",
    "Đặng", "Bùi", "Đỗ", "Hồ", "Ngô", "Dương", "Lý", "Trương", "Đinh",
    # Korean
    "Kim", "Park", "Lee", "Choi", "Jung", "Kang", "Cho", "Yoon", "Jang",
    "Lim", "Han", "Oh", "Seo", "Shin", "Kwon", "Hwang", "Ahn", "Ryu",
    # Japanese
    "Tanaka", "Sato", "Suzuki", "Takahashi", "Watanabe", "Ito", "Yamamoto",
    "Nakamura", "Kobayashi", "Kato", "Yoshida", "Yamada", "Sasaki", "Matsumoto",
    # Filipino
    "Santos", "Aquino", "Villanueva", "Bautista", "Rizal", "Del Rosario",
    # Middle Eastern
    "Khan", "Ali", "Hussain", "Mansour", "Haddad", "Nasser", "Farouk", "Saleh",
    # French
    "Dubois", "Lefèvre", "Moreau", "Laurent", "Beaulieu", "Deschamps",
    "Gagnon", "Bélanger", "Tremblay", "Saint-Pierre", "Toussaint", "Jean-Baptiste",
    # German / Polish / Czech
    "Müller", "Schäfer", "Schröder", "Weiß", "Weber", "Wagner", "Becker",
    "Hoffmann", "Kowalski", "Nowak", "Wiśniewski", "Wójcik", "Kamiński",
    "Zieliński", "Szymański", "Dąbrowski", "Novák", "Dvořák", "Krüger",
    # Italian
    "Rossi", "Russo", "Ferrari", "Esposito", "Bianchi", "Romano", "Colombo",
    "Ricci", "Conti", "De Luca", "Di Matteo", "Giordano", "Lombardi",
    # Portuguese
    "Gonçalves", "Ferreira", "Pereira", "Oliveira", "Sousa", "Silva", "Almeida",
]

SUFFIX_GROUPS: List[List[str]] = [
    ["Jr.", "Jr", "Junior"],
    ["Sr.", "Sr", "Senior"],
    ["II", "2nd"],
    ["III", "3rd"],
    ["IV", "4th"],
]


# ---------------------------------------------------------------------------
# Helpers
# ---------------------------------------------------------------------------

def strip_accents(text: str) -> str:
    """Convert accented Latin characters to ASCII equivalents (including ł/đ/ß)."""
    special_map = str.maketrans({
        "ł": "l", "Ł": "L",
        "đ": "d", "Đ": "D",
        "ø": "o", "Ø": "O",
        "æ": "ae", "Æ": "AE",
        "œ": "oe", "Œ": "OE",
        "ß": "ss",
    })
    text = text.translate(special_map)
    normalized = unicodedata.normalize("NFKD", text)
    return "".join(ch for ch in normalized if not unicodedata.combining(ch))


def zipf_weights(n: int, s: float = 0.75) -> List[float]:
    """Generate Zipf-like frequency weights so common names appear much more often."""
    return [1.0 / ((i + 1.5) ** s) for i in range(n)]


def weighted_choice(rng: random.Random, items: list, weights: list):
    return rng.choices(items, weights=weights, k=1)[0]


def introduce_string_typo(rng: random.Random, text: str) -> str:
    """Introduce realistic typing/data-entry error in a name string."""
    if len(text) < 3:
        return text
    op = rng.choices(
        ["transpose", "drop", "double", "substitute", "truncate"],
        weights=[0.30, 0.25, 0.15, 0.20, 0.10],
        k=1,
    )[0]

    # Pick an alphabetic index if possible
    alpha_indices = [i for i, ch in enumerate(text) if ch.isalpha()]
    if len(alpha_indices) < 2:
        return text

    if op == "transpose":
        candidates = [i for i in range(len(text) - 1) if text[i].isalpha() and text[i + 1].isalpha() and text[i] != text[i + 1]]
        if not candidates:
            return text
        i = rng.choice(candidates)
        return text[:i] + text[i + 1] + text[i] + text[i + 2:]

    if op == "drop":
        # Prefer dropping an interior letter rather than first letter
        candidates = [i for i in alpha_indices if i > 0]
        i = rng.choice(candidates)
        return text[:i] + text[i + 1:]

    if op == "double":
        candidates = [i for i in alpha_indices if i > 0]
        i = rng.choice(candidates)
        return text[:i] + text[i] + text[i:]

    if op == "substitute":
        qwerty_neighbors = {
            "a": "sqwz", "b": "vghn", "c": "xdfv", "d": "serfcx", "e": "wrsdf",
            "f": "drtgvc", "g": "ftyhbv", "h": "gyujnb", "i": "ujko", "j": "huikmn",
            "k": "jiolm", "l": "kop", "m": "njk", "n": "bhjm", "o": "iklp",
            "p": "ol", "q": "wa", "r": "edft", "s": "awedxz", "t": "rfgy",
            "u": "yhji", "v": "cfgb", "w": "qase", "x": "zsdc", "y": "tghu",
            "z": "asx",
        }
        candidates = [i for i in alpha_indices if i > 0 and text[i].lower() in qwerty_neighbors]
        if not candidates:
            return text
        i = rng.choice(candidates)
        repl = rng.choice(qwerty_neighbors[text[i].lower()])
        if text[i].isupper():
            repl = repl.upper()
        return text[:i] + repl + text[i + 1:]

    if op == "truncate":
        if len(text) >= 9:
            cut = rng.randint(6, len(text) - 2)
            return text[:cut]
    return text


def introduce_ssn_typo(rng: random.Random, ssn: str) -> str:
    """Introduce a single-digit typo or adjacent digit transposition in a 9-digit SSN."""
    if not ssn or len(ssn) != 9:
        return ssn
    if rng.random() < 0.5:
        # Adjacent transposition
        candidates = [i for i in range(8) if ssn[i] != ssn[i + 1]]
        if candidates:
            i = rng.choice(candidates)
            return ssn[:i] + ssn[i + 1] + ssn[i] + ssn[i + 2:]
    # Single digit substitution
    i = rng.randrange(9)
    digits = [d for d in "0123456789" if d != ssn[i]]
    return ssn[:i] + rng.choice(digits) + ssn[i + 1:]


def random_ssn(rng: random.Random, used_ssns: set[str]) -> str:
    """Generate a unique 9-digit SSN string (including ~12% with leading zero)."""
    while True:
        if rng.random() < 0.12:
            area = f"0{rng.randint(1, 99):02d}"
        else:
            area = f"{rng.randint(100, 899):03d}"
            if area == "666":
                area = "667"
        group = f"{rng.randint(1, 99):02d}"
        serial = f"{rng.randint(1, 9999):04d}"
        ssn = f"{area}{group}{serial}"
        if ssn not in used_ssns:
            used_ssns.add(ssn)
            return ssn


def random_dob(rng: random.Random) -> dt.date:
    """Generate a realistic DOB between 1935-01-01 and 2010-12-31."""
    start = dt.date(1935, 1, 1)
    end = dt.date(2010, 12, 31)
    days = (end - start).days
    return start + dt.timedelta(days=rng.randint(0, days))


# ---------------------------------------------------------------------------
# Canonical Person Representation & Rendering
# ---------------------------------------------------------------------------

class Person:
    __slots__ = (
        "culture",
        "first_name",
        "first_nicknames",
        "is_compound_first",
        "middle_name",
        "goes_by_middle",
        "last_name1",
        "last_name2",
        "hyphenated_last",
        "suffix_group",
        "ssn",
        "dob",
    )

    def __init__(
        self,
        culture: str,
        first_name: str,
        first_nicknames: List[str],
        is_compound_first: bool,
        middle_name: Optional[str],
        goes_by_middle: bool,
        last_name1: str,
        last_name2: Optional[str],
        hyphenated_last: bool,
        suffix_group: Optional[List[str]],
        ssn: str,
        dob: dt.date,
    ):
        self.culture = culture
        self.first_name = first_name
        self.first_nicknames = first_nicknames
        self.is_compound_first = is_compound_first
        self.middle_name = middle_name
        self.goes_by_middle = goes_by_middle
        self.last_name1 = last_name1
        self.last_name2 = last_name2
        self.hyphenated_last = hyphenated_last
        self.suffix_group = suffix_group
        self.ssn = ssn
        self.dob = dob


class NameSampler:
    def __init__(self, rng: random.Random):
        self.rng = rng
        self.ang_first_w = zipf_weights(len(ANGLICAN_FIRST_NAMES))
        self.ang_last_w = zipf_weights(len(ANGLICAN_LAST_NAMES))
        self.spa_first_w = zipf_weights(len(SPANISH_FIRST_NAMES))
        self.spa_last_w = zipf_weights(len(SPANISH_LAST_NAMES))
        self.oth_first_w = zipf_weights(len(OTHER_FIRST_NAMES), s=0.35)
        self.oth_last_w = zipf_weights(len(OTHER_LAST_NAMES), s=0.35)

    def sample_person(self, used_ssns: set[str]) -> Person:
        culture = self.rng.choices(
            ["anglican", "spanish", "other"], weights=[0.34, 0.33, 0.33], k=1
        )[0]

        if culture == "anglican":
            first_pool, first_w = ANGLICAN_FIRST_NAMES, self.ang_first_w
            compound_pool = ANGLICAN_COMPOUND_FIRST
            last_pool, last_w = ANGLICAN_LAST_NAMES, self.ang_last_w
            compound_prob = 0.04
            two_last_prob = 0.08
            hyphen_prob = 0.85
            middle_prob = 0.65
        elif culture == "spanish":
            first_pool, first_w = SPANISH_FIRST_NAMES, self.spa_first_w
            compound_pool = SPANISH_COMPOUND_FIRST
            last_pool, last_w = SPANISH_LAST_NAMES, self.spa_last_w
            compound_prob = 0.14
            two_last_prob = 0.45
            hyphen_prob = 0.20
            middle_prob = 0.35
        else:
            first_pool, first_w = OTHER_FIRST_NAMES, self.oth_first_w
            compound_pool = OTHER_COMPOUND_FIRST
            last_pool, last_w = OTHER_LAST_NAMES, self.oth_last_w
            compound_prob = 0.08
            two_last_prob = 0.12
            hyphen_prob = 0.55
            middle_prob = 0.35

        if self.rng.random() < compound_prob:
            first_name = self.rng.choice(compound_pool)
            first_nicknames: List[str] = []
            is_compound_first = True
        else:
            first_name, first_nicknames = weighted_choice(self.rng, first_pool, first_w)
            is_compound_first = False

        middle_name: Optional[str] = None
        goes_by_middle = False
        if not is_compound_first and self.rng.random() < middle_prob:
            m_name, _ = weighted_choice(self.rng, first_pool, first_w)
            if m_name != first_name:
                middle_name = m_name
                if self.rng.random() < 0.07:
                    goes_by_middle = True

        last_name1 = weighted_choice(self.rng, last_pool, last_w)
        last_name2: Optional[str] = None
        hyphenated_last = False
        if self.rng.random() < two_last_prob:
            ln2 = weighted_choice(self.rng, last_pool, last_w)
            if ln2 != last_name1:
                last_name2 = ln2
                hyphenated_last = self.rng.random() < hyphen_prob

        suffix_group = None
        if self.rng.random() < 0.06:
            suffix_group = self.rng.choice(SUFFIX_GROUPS)

        ssn = random_ssn(self.rng, used_ssns)
        dob = random_dob(self.rng)

        return Person(
            culture=culture,
            first_name=first_name,
            first_nicknames=first_nicknames,
            is_compound_first=is_compound_first,
            middle_name=middle_name,
            goes_by_middle=goes_by_middle,
            last_name1=last_name1,
            last_name2=last_name2,
            hyphenated_last=hyphenated_last,
            suffix_group=suffix_group,
            ssn=ssn,
            dob=dob,
        )


def render_name_for_dataset(
    rng: random.Random, person: Person, dataset_num: int
) -> Tuple[str, str]:
    """
    Render (first_name, last_name) for a person in Dataset 1 (higher quality)
    or Dataset 2 (lower quality NGO administrative data).
    """
    is_d2 = dataset_num == 2

    # Error/noise probabilities
    p_nickname = 0.22 if is_d2 else 0.04
    p_strip_accents = 0.70 if is_d2 else 0.25
    p_drop_compound_second = 0.35 if is_d2 else 0.08
    p_split_compound_space = 0.45 if is_d2 else 0.15
    p_drop_second_last = 0.42 if is_d2 else 0.10
    p_move_ln1_to_first = 0.12 if is_d2 else 0.02
    p_move_mid_to_last = 0.10 if is_d2 else 0.02
    p_typo_first = 0.09 if is_d2 else 0.01
    p_typo_last = 0.09 if is_d2 else 0.01
    p_case_noise = 0.18 if is_d2 else 0.02
    p_extra_space = 0.06 if is_d2 else 0.005

    # 1. Build first name (+ optional middle name handling)
    moved_mid_to_last = False
    if person.is_compound_first:
        parts = person.first_name.split("-")
        if rng.random() < p_drop_compound_second:
            fn = parts[0]
        elif rng.random() < p_split_compound_space:
            fn = " ".join(parts)
        else:
            fn = person.first_name
    else:
        if person.goes_by_middle and person.middle_name:
            # One dataset uses middle name as first; the other uses first (possibly + middle initial)
            use_middle_only = (is_d2 and rng.random() < 0.75) or (not is_d2 and rng.random() < 0.25)
            if use_middle_only:
                fn = person.middle_name
            else:
                base_fn = (
                    rng.choice(person.first_nicknames)
                    if person.first_nicknames and rng.random() < (0.45 if is_d2 else 0.20)
                    else person.first_name
                )
                mid_mode = rng.choices(["initial", "full", "none"], weights=[0.45, 0.20, 0.35], k=1)[0]
                if mid_mode == "initial":
                    fn = f"{base_fn} {person.middle_name[0]}"
                elif mid_mode == "full":
                    fn = f"{base_fn} {person.middle_name}"
                else:
                    fn = base_fn
        else:
            if person.first_nicknames and rng.random() < p_nickname:
                fn = rng.choice(person.first_nicknames)
            else:
                fn = person.first_name

            # Optionally include middle name/initial in first_name (or rarely move to last_name)
            if person.middle_name:
                if is_d2 and rng.random() < 0.22:
                    mid_form = person.middle_name[0] if rng.random() < 0.65 else person.middle_name
                    fn = f"{fn} {mid_form}"
                elif not is_d2 and rng.random() < 0.15:
                    mid_form = person.middle_name[0] if rng.random() < 0.70 else person.middle_name
                    fn = f"{fn} {mid_form}"
                elif rng.random() < p_move_mid_to_last:
                    moved_mid_to_last = True

    # 2. Build last name
    if person.last_name2:
        if rng.random() < p_drop_second_last:
            # Usually keeps first surname, occasionally keeps second
            ln = person.last_name1 if rng.random() < 0.80 else person.last_name2
        elif rng.random() < p_move_ln1_to_first:
            # Ambiguous multi-part name: first surname appended to first_name
            fn = f"{fn} {person.last_name1}"
            ln = person.last_name2
        else:
            if person.hyphenated_last:
                joiner = "-" if rng.random() < (0.55 if is_d2 else 0.85) else " "
            else:
                joiner = " " if rng.random() < (0.80 if is_d2 else 0.85) else "-"
            ln = f"{person.last_name1}{joiner}{person.last_name2}"
    else:
        ln = person.last_name1

    if moved_mid_to_last and person.middle_name:
        ln = f"{person.middle_name} {ln}"

    # 3. Suffix handling
    if person.suffix_group:
        include_suffix = rng.random() < (0.45 if is_d2 else 0.75)
        if include_suffix:
            suf = rng.choice(person.suffix_group)
            if rng.random() < (0.15 if is_d2 else 0.03):
                fn = f"{fn} {suf}"
            else:
                ln = f"{ln} {suf}"

    # 4. Accent stripping
    if rng.random() < p_strip_accents:
        fn = strip_accents(fn)
    if rng.random() < p_strip_accents:
        ln = strip_accents(ln)

    # 5. Typos
    if rng.random() < p_typo_first:
        fn = introduce_string_typo(rng, fn)
    if rng.random() < p_typo_last:
        ln = introduce_string_typo(rng, ln)

    # 6. Casing & whitespace noise
    if rng.random() < p_case_noise:
        fn = fn.upper() if rng.random() < 0.7 else fn.lower()
    if rng.random() < p_case_noise:
        ln = ln.upper() if rng.random() < 0.7 else ln.lower()

    if rng.random() < p_extra_space:
        fn = f" {fn} "
    if rng.random() < p_extra_space:
        ln = f" {ln} "

    return fn, ln


def render_ssn_for_dataset(rng: random.Random, person: Person, dataset_num: int) -> str:
    if dataset_num == 1:
        if rng.random() > 0.96:  # 96% populated (spec: 95%+)
            return ""
        ssn = person.ssn
        if rng.random() < 0.005:
            ssn = introduce_ssn_typo(rng, ssn)
        return ssn
    else:
        if rng.random() > 0.68:  # ~68% populated in NGO dataset
            return ""
        ssn = person.ssn
        if rng.random() < 0.05:
            ssn = introduce_ssn_typo(rng, ssn)
        return ssn


def render_dob_for_dataset1(rng: random.Random, person: Person) -> Tuple[str, str, str, str]:
    if rng.random() > 0.97:  # 97% populated in Dataset 1
        return "", "", "", ""
    d = person.dob
    if rng.random() < 0.003:
        # Rare minor typo in Dataset 1 DOB (handle leap day safely)
        new_year = max(1930, min(2015, d.year + rng.choice([-1, 1])))
        try:
            d = d.replace(year=new_year)
        except ValueError:
            d = d.replace(year=new_year, day=28)
    return (
        d.strftime("%Y-%m-%d"),
        f"{d.year:04d}",
        f"{d.month:02d}",
        f"{d.year:04d}-{d.month:02d}",
    )


def render_dob_for_dataset2(rng: random.Random, person: Person) -> Tuple[str, str, str]:
    """Return (dob_year, dob_month, dob_year_month) with at most ONE populated."""
    if rng.random() > 0.88:  # ~12% missing DOB in Dataset 2
        return "", "", ""

    year = person.dob.year
    month = person.dob.month

    if rng.random() < 0.03:
        # Occasional DOB entry error in Dataset 2
        if rng.random() < 0.6:
            year = max(1930, min(2015, year + rng.choice([-2, -1, 1, 2])))
        else:
            month = ((month - 1 + rng.choice([-1, 1])) % 12) + 1

    kind = rng.choices(["year_month", "year", "month"], weights=[0.42, 0.43, 0.15], k=1)[0]
    if kind == "year_month":
        return "", "", f"{year:04d}-{month:02d}"
    elif kind == "year":
        return f"{year:04d}", "", ""
    else:
        return "", f"{month:02d}", ""


# ---------------------------------------------------------------------------
# Main Dataset Generation
# ---------------------------------------------------------------------------

def generate_datasets(
    n1: int,
    n2: int,
    overlap_rate: float,
    seed: int,
    out_dir: Path,
) -> None:
    rng = random.Random(seed)
    sampler = NameSampler(rng)
    used_ssns: set[str] = set()

    n_overlap = int(round(n2 * overlap_rate))
    n_d2_only = n2 - n_overlap

    print(f"Generating {n1:,} people for Dataset 1 and {n2:,} people for Dataset 2...")
    print(f"Overlap: {n_overlap:,} people ({overlap_rate:.1%} of Dataset 2) appear in both datasets.")

    # Generate Dataset 1 population
    d1_people: List[Person] = [sampler.sample_person(used_ssns) for _ in range(n1)]

    # Sample overlapping people from Dataset 1 (without replacement)
    overlap_indices = rng.sample(range(n1), n_overlap)
    overlap_people = [(idx, d1_people[idx]) for idx in overlap_indices]

    # Generate non-overlapping people for Dataset 2
    d2_only_people = [sampler.sample_person(used_ssns) for _ in range(n_d2_only)]

    # Build raw records tagged with true person index (for independent shuffling + ground truth)
    d1_records = []
    for p_idx, p in enumerate(d1_people):
        fn, ln = render_name_for_dataset(rng, p, dataset_num=1)
        ssn = render_ssn_for_dataset(rng, p, dataset_num=1)
        dob, dob_y, dob_m, dob_ym = render_dob_for_dataset1(rng, p)
        d1_records.append((p_idx, fn, ln, ssn, dob, dob_y, dob_m, dob_ym))

    d2_records = []
    for d1_idx, p in overlap_people:
        fn, ln = render_name_for_dataset(rng, p, dataset_num=2)
        ssn = render_ssn_for_dataset(rng, p, dataset_num=2)
        dob_y, dob_m, dob_ym = render_dob_for_dataset2(rng, p)
        d2_records.append((d1_idx, fn, ln, ssn, dob_y, dob_m, dob_ym))

    for p in d2_only_people:
        fn, ln = render_name_for_dataset(rng, p, dataset_num=2)
        ssn = render_ssn_for_dataset(rng, p, dataset_num=2)
        dob_y, dob_m, dob_ym = render_dob_for_dataset2(rng, p)
        d2_records.append((None, fn, ln, ssn, dob_y, dob_m, dob_ym))

    # Independently shuffle both datasets so IDs are uncorrelated row numbers
    rng.shuffle(d1_records)
    rng.shuffle(d2_records)

    out_dir.mkdir(parents=True, exist_ok=True)
    d1_path = out_dir / "dataset1.csv"
    d2_path = out_dir / "dataset2.csv"
    gt_path = out_dir / "ground_truth.csv"

    # Map original Dataset 1 person index -> assigned Dataset 1 id
    p_idx_to_d1_id: Dict[int, int] = {}

    with open(d1_path, "w", newline="", encoding="utf-8") as f1:
        writer = csv.writer(f1)
        writer.writerow([
            "id", "first_name", "last_name", "ssn",
            "dob", "dob_year", "dob_month", "dob_year_month",
        ])
        for row_id, rec in enumerate(d1_records, start=1):
            p_idx, fn, ln, ssn, dob, dob_y, dob_m, dob_ym = rec
            p_idx_to_d1_id[p_idx] = row_id
            writer.writerow([row_id, fn, ln, ssn, dob, dob_y, dob_m, dob_ym])

    gt_rows = []
    with open(d2_path, "w", newline="", encoding="utf-8") as f2:
        writer = csv.writer(f2)
        writer.writerow([
            "id", "first_name", "last_name", "ssn",
            "dob_year", "dob_month", "dob_year_month",
        ])
        for row_id, rec in enumerate(d2_records, start=1):
            d1_idx, fn, ln, ssn, dob_y, dob_m, dob_ym = rec
            writer.writerow([row_id, fn, ln, ssn, dob_y, dob_m, dob_ym])
            if d1_idx is not None:
                gt_rows.append((row_id, p_idx_to_d1_id[d1_idx]))

    with open(gt_path, "w", newline="", encoding="utf-8") as fg:
        writer = csv.writer(fg)
        writer.writerow(["dataset2_id", "dataset1_id"])
        writer.writerows(gt_rows)

    # Print summary statistics
    d1_ssn_pop = sum(1 for r in d1_records if r[3] != "")
    d1_dob_pop = sum(1 for r in d1_records if r[4] != "")
    d2_ssn_pop = sum(1 for r in d2_records if r[3] != "")
    d2_y_pop = sum(1 for r in d2_records if r[4] != "")
    d2_m_pop = sum(1 for r in d2_records if r[5] != "")
    d2_ym_pop = sum(1 for r in d2_records if r[6] != "")
    d2_dob_any = d2_y_pop + d2_m_pop + d2_ym_pop

    print(f"\nWrote files to {out_dir}/:")
    print(f"  - {d1_path.name}: {n1:,} rows | SSN populated: {d1_ssn_pop/n1:.1%} | DOB populated: {d1_dob_pop/n1:.1%}")
    print(f"  - {d2_path.name}: {n2:,} rows | SSN populated: {d2_ssn_pop/n2:.1%} | DOB populated: {d2_dob_any/n2:.1%} "
          f"(year={d2_y_pop:,}, month={d2_m_pop:,}, year_month={d2_ym_pop:,})")
    print(f"  - {gt_path.name}: {len(gt_rows):,} true matching pairs")


def main() -> None:
    parser = argparse.ArgumentParser(description="Generate synthetic datasets for fuzzy matching.")
    parser.add_argument("--n1", type=int, default=150_000, help="Number of records in Dataset 1 (default: 150000)")
    parser.add_argument("--n2", type=int, default=10_000, help="Number of records in Dataset 2 (default: 10000)")
    parser.add_argument("--overlap", type=float, default=0.60, help="Fraction of Dataset 2 records overlapping Dataset 1 (default: 0.60)")
    parser.add_argument("--seed", type=int, default=42, help="Random seed (default: 42)")
    parser.add_argument("--out-dir", type=Path, default=Path("data"), help="Output directory (default: ./data)")
    args = parser.parse_args()

    if not (0.0 <= args.overlap <= 1.0):
        raise ValueError("--overlap must be between 0.0 and 1.0")
    if int(round(args.n2 * args.overlap)) > args.n1:
        raise ValueError("Overlap count cannot exceed --n1")

    generate_datasets(
        n1=args.n1,
        n2=args.n2,
        overlap_rate=args.overlap,
        seed=args.seed,
        out_dir=args.out_dir,
    )


if __name__ == "__main__":
    main()

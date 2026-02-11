import os
import re

BASE_MD = "C:/Users/Usuario/Downloads/dataverse_files/replication/replication/markdown"
BASE_OUT = "C:/Users/Usuario/Downloads/dataverse_files/replication/replication/papers"

FILE_MAP = {
    f"{BASE_MD}/Bischof_Wagner_2019_AJPS/replication.Rmd": f"{BASE_OUT}/Bischof_Wagner_2019.R",
    f"{BASE_MD}/Clayton_Zetterberg_2018_JOP/replication.Rmd": f"{BASE_OUT}/Clayton_Zetterberg_2018.R",
    f"{BASE_MD}/Christensen_Garfias_2021_JOP/replication.Rmd": f"{BASE_OUT}/Christensen_Garfias_2021.R",
    f"{BASE_MD}/Hankinson_Magazinnik_2023_JOP/replication2.Rmd": f"{BASE_OUT}/Hankinson_Magazinnik_2023.R",
    f"{BASE_MD}/Eckhouse_2022_AJPS/replication.Rmd": f"{BASE_OUT}/Eckhouse_2022.R",
    f"{BASE_MD}/Paglayan_2022_APSR/replication.Rmd": f"{BASE_OUT}/Paglayan_2022.R",
    f"{BASE_MD}/Kuipers_Sahn_2023_APSR/replication2.Rmd": f"{BASE_OUT}/Kuipers_Sahn_2023.R",
    f"{BASE_MD}/Esberg_Siegel_2023_APSR/replication2.Rmd": f"{BASE_OUT}/Esberg_Siegel_2023.R",
    f"{BASE_MD}/Hirano_etal_2022_JOP/replication.Rmd": f"{BASE_OUT}/Hirano_etal_2022.R",
    f"{BASE_MD}/Trounstine_2020_APSR/replication.Rmd": f"{BASE_OUT}/Trounstine_2020.R",
    f"{BASE_MD}/Hainmueller_Hangartner_2019_AJPS/replication.Rmd": f"{BASE_OUT}/Hainmueller_Hangartner_2019.R",
}

BACKTICK3 = chr(96) * 3
STRIP_CHARS = chr(34) + chr(39) + chr(32)
NL_CHARS = chr(10) + chr(13)

def has_eval_false(options_str):
    pat = chr(92)+"b"+"eval"+chr(92)+"s*="+chr(92)+"s*(FALSE|F)"+chr(92)+"b"
    return bool(re.search(pat, options_str))


def parse_chunk_header(line):
    bt3e = re.escape(BACKTICK3)
    pat = "^" + bt3e + chr(92)+"{r" + chr(92)+"b" + chr(92)+"s*(.*?)" + chr(92)+"}" + chr(92)+"s*$"
    match = re.match(pat, line.strip())
    if not match:
        return None, None, False
    content = match.group(1).strip()
    content = content.lstrip(",").strip()
    if not content:
        return None, "", True
    parts = content.split(",", 1)
    first_part = parts[0].strip()
    if "=" in first_part:
        label = None
        options_str = content
    else:
        label = first_part.strip(STRIP_CHARS)
        options_str = parts[1].strip() if len(parts) > 1 else ""
    return label, options_str, True


def extract_r_chunks(rmd_path):
    with open(rmd_path, "r", encoding="utf-8", errors="replace") as f:
        file_lines = f.readlines()
    chunks = []
    in_chunk = False
    current_label = None
    current_lines = []
    skip_chunk = False
    in_non_r_block = False
    r_chunk_start = BACKTICK3 + "{r"
    just_backticks = BACKTICK3
    for line in file_lines:
        stripped = line.rstrip(NL_CHARS)
        s = stripped.strip()
        if not in_chunk and not in_non_r_block:
            if s.startswith(just_backticks + "{") and not s.startswith(r_chunk_start):
                in_non_r_block = True
                continue
        if in_non_r_block:
            if s == just_backticks:
                in_non_r_block = False
            continue
        if not in_chunk:
            if s.startswith(r_chunk_start):
                label, options_str, is_r = parse_chunk_header(stripped)
                if is_r:
                    in_chunk = True
                    skip_chunk = has_eval_false(options_str or "")
                    current_label = label
                    current_lines = []
        else:
            if s == just_backticks:
                if not skip_chunk:
                    chunks.append((current_label, current_lines))
                in_chunk = False
                skip_chunk = False
                current_label = None
                current_lines = []
            else:
                if not skip_chunk:
                    current_lines.append(stripped)
    return chunks


def write_r_script(chunks, output_path, paper_name):
    nl = chr(10)
    with open(output_path, "w", encoding="utf-8", newline=nl) as f:
        f.write("## =========================================================" + nl)
        f.write("## " + paper_name + nl)
        f.write("## R code extracted from Rmd replication file" + nl)
        f.write("## =========================================================" + nl)
        f.write(nl)
        for i, (label, code_lines) in enumerate(chunks):
            if label:
                f.write("## ---- " + label + " ----" + nl)
            else:
                f.write("## ---- chunk-" + str(i + 1) + " ----" + nl)
            for code_line in code_lines:
                f.write(code_line + nl)
            f.write(nl)


def main():
    os.makedirs(BASE_OUT, exist_ok=True)
    for rmd_path, r_path in FILE_MAP.items():
        if not os.path.isfile(rmd_path):
            print("WARNING: not found: " + rmd_path)
            continue
        paper_name = os.path.splitext(os.path.basename(r_path))[0]
        print("Processing: " + paper_name)
        print("  Input:  " + rmd_path)
        print("  Output: " + r_path)
        chunks = extract_r_chunks(rmd_path)
        print("  Extracted " + str(len(chunks)) + " R code chunks")
        write_r_script(chunks, r_path, paper_name)
        if os.path.isfile(r_path):
            size = os.path.getsize(r_path)
            print("  Output file created: " + str(size) + " bytes")
        else:
            print("  ERROR: Output file was not created!")
        print()
    print("Done! All files processed.")


if __name__ == "__main__":
    main()

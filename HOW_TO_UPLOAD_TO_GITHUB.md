# How to upload WeedR to GitHub — step by step

Your repository already exists at **https://github.com/Asad-DataPlantEcology/WeedR**.
This guide shows two ways to put these files into it. **Option A (web, drag-and-drop)** is the easiest and needs no software. **Option B (git command line)** is better if you'll update the repo often.

> **One important rule:** upload the **contents** of the `WeedR` folder (the `modules/`, `datasets/`, `README.md` … items), **not** the `WeedR` folder itself. Otherwise you end up with `WeedR/WeedR/...` nested twice.

---

## Option A — Upload through the website (easiest)

1. **Unzip** `WeedR_GitHub_Upload.zip` on your computer. You'll get a folder called `WeedR` with everything inside it.
2. In your browser, sign in to GitHub and go to **https://github.com/Asad-DataPlantEcology/WeedR**.
3. Click the **`Add file`** button (top right of the file list) → **`Upload files`**.
4. Open the `WeedR` folder on your computer. **Select all the items inside it** (Ctrl+A on Windows, Cmd+A on Mac), then **drag them onto the GitHub upload area**. Folders are kept — GitHub uploads the sub-folders too.
5. Wait for every file to finish uploading (you'll see them listed).
6. Scroll down to **Commit changes**. In the message box type something like `Add WeedR curriculum, datasets, guides and slides`.
7. Leave **"Commit directly to the main branch"** selected, and click **`Commit changes`**.
8. Done. Your files now appear on the repo home page, and the `README.md` shows automatically underneath.

> If a folder doesn't upload, do it in a couple of goes: drag `modules/`, `datasets/` and `guides/` first, commit, then `Add file → Upload files` again for the rest. The web uploader is happiest with a few hundred MB at a time — your files are well under that.

---

## Option B — Upload with Git (command line)

Use this if you have Git installed and want to update the repo regularly.

**1. Install Git** (once): https://git-scm.com/downloads

**2. Clone your repository** to your computer:
```bash
git clone https://github.com/Asad-DataPlantEcology/WeedR.git
cd WeedR
```

**3. Copy the files in.** Copy everything from *inside* the unzipped `WeedR` folder into this cloned `WeedR` folder (so `modules/`, `datasets/`, `README.md` … sit at the top level).

**4. Stage, commit and push:**
```bash
git add .
git commit -m "Add WeedR curriculum, datasets, guides and slides"
git push origin main
```

**5. First time only — signing in.** When Git asks for a password, GitHub no longer accepts your account password. Create a **Personal Access Token**:
- GitHub → your avatar → **Settings** → **Developer settings** → **Personal access tokens** → **Tokens (classic)** → **Generate new token**.
- Tick the **`repo`** scope, generate it, and **copy the token**.
- Paste the token where Git asks for a **password** (username is your GitHub username).

*(Or install the [GitHub CLI](https://cli.github.com/) and run `gh auth login` once — it handles sign-in for you.)*

---

## Option C — GitHub Desktop (no command line)

1. Install **GitHub Desktop**: https://desktop.github.com
2. **File → Clone repository →** choose `Asad-DataPlantEcology/WeedR`.
3. Copy the unzipped files into the cloned folder.
4. In GitHub Desktop, type a summary (e.g. `Add WeedR materials`) and click **Commit to main**, then **Push origin**.

---

## After uploading — a quick tidy-up

- **Check the licences show:** GitHub reads `LICENSE` (MIT) automatically; you'll see "MIT" near the top of the repo page.
- **Add a description and topics:** on the repo home page, click the gear next to **About** and add a one-line description and topics like `weed-science`, `r`, `herbicide-resistance`, `reproducible-research`.
- **Pin the README:** it already displays; no action needed.
- **Big files:** everything here is well under GitHub's 100 MB per-file limit, so no Git LFS needed.

That's it — your WeedR repository is live and ready to share.

"""Build the release site with DocSprout 1.22.0 from a full tagged checkout."""

from pathlib import Path
import subprocess
import tarfile
import tempfile

from docsprout.build import build_site
from docsprout.safety import prepare_output, staged_output
from docsprout.versions import check_release


def resolve_archived_links(source: Path, tag: str) -> None:
    # These guides link to repository-only files. Later releases already
    # use GitHub URLs. Only change the extracted copy for the affected tags.
    if tag not in {"v1.5.4", "v1.6.0", "v1.6.1"}:
        return
    links = {"completion.md": "archive/completion-testing/README.md"}
    if tag in {"v1.6.0", "v1.6.1"}:
        links["technical-docs.md"] = "decisions/ADR-001-application-facade-and-completion-scripts.md"
    for guide, target in links.items():
        path = source / "docs" / guide
        text = path.read_text(encoding="utf-8")
        if not (source / "docs" / target).is_file() or f"]({target})" not in text:
            raise ValueError(f"Unexpected archive link in {tag}/{guide}")
        url = f"https://github.com/ikelaiah/cli-fp/blob/{tag}/docs/{target}"
        path.write_text(text.replace(f"]({target})", f"]({url})"), encoding="utf-8")


def main() -> None:
    root = Path(__file__).resolve().parents[1]
    manifest = check_release(root)
    versions = tuple((v.release, f"{v.release}/index.html") for v in manifest.versions)
    site = root / "build" / "docs-site"
    with staged_output(site) as output:
        prepare_output(output)
        for version in manifest.versions:
            with tempfile.TemporaryDirectory() as work:
                source = Path(work)
                archive = source / "source.tar"
                subprocess.run(["git", "archive", "--output", str(archive), version.source_ref], cwd=root, check=True)
                with tarfile.open(archive) as files:
                    files.extractall(source, filter="data")
                resolve_archived_links(source, version.source_ref)
                result = build_site(
                    root=source, output=output / version.release, release=version.release,
                    versions=versions, require_listed_documents=version.release == manifest.current,
                )
                print(f"{version.release} — {result.page_count} pages")
        (output / "versions.json").write_bytes((root / "docs/versions.json").read_bytes())
        # DocSprout checks current against HEAD, even on prerelease tags.
        stable = next(v.release for v in manifest.versions if "-" not in v.release)
        target = f"{stable}/index.html"
        (output / "index.html").write_text(
            f'<!doctype html><meta charset="utf-8"><meta http-equiv="refresh" content="0; url={target}">'
            f'<a href="{target}">Open {stable} documentation</a>\n', encoding="utf-8",
        )


if __name__ == "__main__":
    main()

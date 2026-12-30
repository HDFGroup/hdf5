#!/usr/bin/env python3
"""Offline tests for update_progress.py and release_milestones.py. Run: python3 -m unittest test_update_progress"""

import contextlib
import io
import json
import os
import unittest
from unittest import mock

import release_milestones as rm
import update_progress as up


def ms(title, due=None):
    return {"title": title, "due_on": f"{due}T00:00:00Z" if due else None}


def rel(tag, date="2026-11-25", draft=False, prerelease=False):
    return {"tag_name": tag, "published_at": f"{date}T05:00:00Z", "draft": draft, "prerelease": prerelease}


class LatestRelease(unittest.TestCase):
    def test_highest_version_not_newest_date(self):
        releases = [rel("1.14.7", "2026-12-01"), rel("2.3.0", "2026-11-25"), rel("2.2.0", "2026-07-29")]
        self.assertEqual(up.latest_release(releases), ((2, 3, 0), "2026-11-25"))

    def test_skips_drafts_prereleases_and_odd_tags(self):
        releases = [rel("2.4.0", draft=True), rel("2.4.0-rc1", prerelease=True), rel("snapshot"), rel("2.3.0")]
        self.assertEqual(up.latest_release(releases)[0], (2, 3, 0))

    def test_none(self):
        self.assertIsNone(up.latest_release([]))


class SelectTargets(unittest.TestCase):
    LATEST = ((2, 3, 0), "2026-11-25")

    def test_one_milestone_per_slot(self):
        milestones = [ms("HDF5 Backlog"), ms("HDF5 3.0.0"), ms("HDF5 2.4.0", "2027-05-01"),
                      ms("HDF5 2.3.1", "2027-01-08")]
        t = up.select_targets(milestones, self.LATEST)
        self.assertEqual(t["major"]["version"], "3.0.0")
        self.assertEqual(t["major"]["due"], "")
        self.assertEqual(t["minor"]["milestone"], "HDF5 2.4.0")
        self.assertEqual(t["patch"], {"version": "2.3.1", "milestone": "HDF5 2.3.1", "due": "2027-01-08"})

    def test_unscheduled_slot_is_none(self):
        t = up.select_targets([ms("HDF5 2.3.1")], self.LATEST)
        self.assertIsNone(t["major"])
        self.assertIsNone(t["minor"])
        self.assertEqual(t["patch"]["version"], "2.3.1")

    def test_lowest_open_milestone_wins(self):
        t = up.select_targets([ms("HDF5 2.3.2"), ms("HDF5 2.3.1")], self.LATEST)
        self.assertEqual(t["patch"]["version"], "2.3.1")

    def test_stale_milestone_left_open_is_ignored(self):
        t = up.select_targets([ms("HDF5 2.3.0"), ms("HDF5 2.2.1")], self.LATEST)
        self.assertIsNone(t["minor"])
        self.assertIsNone(t["patch"])

    def test_no_substring_matches(self):
        t = up.select_targets([ms("HDF5 2.3.1 follow-up"), ms("HDF5 Future Major")], self.LATEST)
        self.assertEqual(t, {"major": None, "minor": None, "patch": None})

    def test_override_by_exact_title(self):
        t = up.select_targets([ms("HDF5 Future Major"), ms("HDF5 3.0.0")], self.LATEST,
                              {"major": "HDF5 Future Major"})
        self.assertEqual(t["major"]["milestone"], "HDF5 Future Major")

    def test_override_for_missing_milestone_is_ignored(self):
        t = up.select_targets([ms("HDF5 3.0.0")], self.LATEST, {"major": "HDF5 9.0.0"})
        self.assertEqual(t["major"]["milestone"], "HDF5 3.0.0")

    def test_no_releases_yet(self):
        t = up.select_targets([ms("HDF5 1.0.0")], None)
        self.assertEqual(t["major"]["version"], "1.0.0")


class Tally(unittest.TestCase):
    def test_counts_only_matching_milestone(self):
        items = [
            {"milestone": "HDF5 2.3.1", "priority": "P0 - Critical", "status": "Done"},
            {"milestone": "HDF5 2.3.1", "priority": "P0 - Critical", "status": "In progress"},
            {"milestone": "HDF5 2.3.1", "priority": "P2 - Medium", "status": "Done"},
            {"milestone": "HDF5 2.3.1", "priority": None, "status": "Done"},
            {"milestone": "HDF5 2.3.10", "priority": "P1 - High", "status": "Done"},
            {"milestone": None, "priority": "P1 - High", "status": "Done"},
        ]
        c = up.tally(items, "HDF5 2.3.1")
        self.assertEqual(c["critical"], {"done": 1, "total": 2})
        self.assertEqual(c["high"], {"done": 0, "total": 0})
        self.assertEqual(c["medium"], {"done": 1, "total": 1})


class ProjectPage(unittest.TestCase):
    def test_reads_native_and_project_fields(self):
        page = {
            "fields": {"nodes": [{"name": "Status"}, {"name": "Priority"}, {}]},
            "items": {"nodes": [
                {"fieldValues": {"nodes": [
                    {"__typename": "ProjectV2ItemFieldSingleSelectValue", "name": "Done",
                     "field": {"name": "Status"}},
                    {"__typename": "ProjectV2ItemIssueFieldValue", "field": {"name": "Priority"},
                     "issueFieldValue": {"value": "P1 - High"}},
                ]}, "content": {"milestone": {"title": "HDF5 2.3.1"}}},
                {"fieldValues": {"nodes": []}, "content": None},
            ]},
        }
        names, items = up.parse_project_page(page)
        self.assertEqual(names, {"Status", "Priority"})
        self.assertEqual(items, [{"milestone": "HDF5 2.3.1", "priority": "P1 - High", "status": "Done"}])


class Badges(unittest.TestCase):
    TARGETS = {"major": None, "minor": None,
               "patch": {"version": "2.3.1", "milestone": "HDF5 2.3.1", "due": "2027-01-08"}}
    COUNTS = {"patch": {"critical": {"done": 0, "total": 1}, "high": {"done": 9, "total": 10},
                        "medium": {"done": 1, "total": 2}, "low": {"done": 0, "total": 0}}}

    def build(self, targets=TARGETS, counts=COUNTS, latest=((2, 3, 0), "2026-11-25")):
        return up.build_badges("hdf5", latest, targets, counts)

    def test_file_set_is_fixed(self):
        files = self.build()
        self.assertEqual(len(files), 1 + 3 * 5)
        self.assertIn("release-latest-hdf5.json", files)
        self.assertIn("release-patch-critical-hdf5.json", files)

    def test_scheduled_slot(self):
        files = self.build()
        self.assertEqual(files["release-patch-version-hdf5.json"]["label"], "2.3.1")
        self.assertEqual(files["release-patch-version-hdf5.json"]["message"], "due 2027-01-08")
        self.assertEqual(files["release-patch-critical-hdf5.json"]["message"], "0/1 (0%)")
        self.assertEqual(files["release-patch-high-hdf5.json"]["color"], "brightgreen")
        self.assertEqual(files["release-patch-medium-hdf5.json"]["color"], "orange")
        self.assertEqual(files["release-patch-low-hdf5.json"]["message"], "none")

    def test_unscheduled_slot(self):
        files = self.build()
        self.assertEqual(files["release-minor-version-hdf5.json"]["label"], "Minor")
        self.assertEqual(files["release-minor-version-hdf5.json"]["message"], "not scheduled")
        self.assertEqual(files["release-minor-high-hdf5.json"]["message"], "n/a")

    def test_project_failure_keeps_release_badges(self):
        files = self.build(counts={})
        self.assertEqual(files["release-patch-version-hdf5.json"]["message"], "due 2027-01-08")
        self.assertEqual(files["release-patch-high-hdf5.json"]["message"], "error")
        self.assertEqual(files["release-minor-high-hdf5.json"]["message"], "n/a")
        self.assertEqual(files["release-latest-hdf5.json"]["message"], "2.3.0 (2026-11-25)")

    def test_milestone_failure(self):
        files = self.build(targets=None, counts={}, latest=None)
        self.assertEqual(files["release-major-version-hdf5.json"]["message"], "error")
        self.assertEqual(files["release-major-high-hdf5.json"]["message"], "error")
        self.assertEqual(files["release-latest-hdf5.json"]["message"], "N/A")


class EmptyProject(unittest.TestCase):
    """A project query that succeeds but returns no prioritized items."""

    def run_main(self, nodes):
        patched = {}

        def fake_request(token, method, url, body=None):
            if "/releases" in url:
                return [rel("2.3.0")]
            if "/milestones" in url:
                return [ms("HDF5 2.3.1", "2027-01-08")]
            if url.endswith("/graphql"):
                return {"data": {"organization": {"projectV2": {
                    "fields": {"nodes": [{"name": "Status"}, {"name": "Priority"}]},
                    "items": {"pageInfo": {"hasNextPage": False, "endCursor": None}, "nodes": nodes},
                }}}}
            self.assertEqual(method, "PATCH")
            patched.update({k: json.loads(v["content"]) for k, v in body["files"].items()})
            return {}

        env = {"GIST_ID": "x", "GITHUB_REPOSITORY": "HDFGroup/hdf5"}
        with mock.patch.dict(os.environ, env, clear=True), mock.patch.object(up, "request", fake_request), \
                contextlib.redirect_stdout(io.StringIO()), contextlib.redirect_stderr(io.StringIO()):
            return up.main([]), patched

    def test_keeps_published_priority_badges_and_fails(self):
        item = {"fieldValues": {"nodes": []}, "content": {"milestone": {"title": "HDF5 2.3.1"}}}
        for nodes in ([], [{"fieldValues": {"nodes": []}, "content": None}], [item]):
            with self.subTest(nodes=nodes):
                status, files = self.run_main(nodes)
                self.assertEqual(status, 1)
                self.assertNotIn("release-patch-high-hdf5.json", files)
                self.assertEqual(files["release-patch-version-hdf5.json"]["message"], "due 2027-01-08")
                self.assertEqual(files["release-minor-high-hdf5.json"]["message"], "n/a")

    def test_prioritized_item_elsewhere_still_publishes_none(self):
        item = {"fieldValues": {"nodes": [
            {"__typename": "ProjectV2ItemIssueFieldValue", "field": {"name": "Priority"},
             "issueFieldValue": {"value": "P1 - High"}}]}, "content": {"milestone": None}}
        status, files = self.run_main([item])
        self.assertEqual(status, 0)
        self.assertEqual(files["release-patch-high-hdf5.json"]["message"], "none")


class MissingMilestones(unittest.TestCase):
    LATEST = ((2, 3, 0), "2026-11-25")
    REFS = ["refs/heads/hdf5_2_2_0", "refs/heads/hdf5_2_3_0", "refs/heads/hdf5_2_3_0_pre1",
            "refs/heads/hdf5_2_3_1", "refs/heads/hdf5_2_4_0", "refs/heads/hdf5_tools_fix"]

    def test_creates_only_unreleased_and_missing(self):
        todo = rm.missing_milestones(self.REFS, ["HDF5 2.3.0", "HDF5 2.3.1"], self.LATEST)
        self.assertEqual(todo, ["HDF5 2.4.0"])

    def test_closed_milestone_counts_as_existing(self):
        self.assertEqual(rm.missing_milestones(["refs/heads/hdf5_2_3_1"], ["HDF5 2.3.1"], self.LATEST), [])

    def test_version_order(self):
        refs = ["refs/heads/hdf5_2_10_0", "refs/heads/hdf5_2_3_2", "refs/heads/hdf5_2_4_0"]
        self.assertEqual(rm.missing_milestones(refs, [], self.LATEST),
                         ["HDF5 2.3.2", "HDF5 2.4.0", "HDF5 2.10.0"])

    def test_no_releases_yet(self):
        self.assertEqual(rm.missing_milestones(["refs/heads/hdf5_1_0_0"], [], None), ["HDF5 1.0.0"])

    def test_develop_version(self):
        self.assertEqual(rm.missing_milestones([], ["HDF5 2.3.1"], self.LATEST, (2, 4, 0)), ["HDF5 2.4.0"])
        self.assertEqual(rm.missing_milestones(["refs/heads/hdf5_2_4_0"], [], self.LATEST, (2, 4, 0)),
                         ["HDF5 2.4.0"])
        self.assertEqual(rm.missing_milestones([], ["HDF5 2.4.0"], self.LATEST, (2, 4, 0)), [])
        self.assertEqual(rm.missing_milestones([], [], self.LATEST, (2, 3, 0)), [])

    def test_header_version(self):
        text = "#define H5_VERS_MAJOR 2 /**< major */\n#define H5_VERS_MINOR   4\n#define H5_VERS_RELEASE 0\n"
        self.assertEqual(rm.header_version(text), (2, 4, 0))
        self.assertIsNone(rm.header_version("#define H5_VERS_MAJOR 2\n"))


if __name__ == "__main__":
    unittest.main()

import argparse
import sys
import json
import re
from atlassian import Jira
from datetime import datetime, timedelta

# --- Configuration ---
JIRA_URL = "https://tradingtech.atlassian.net"
USERNAME = "tom.weiss@tradingtechnologies.com"
with open("/home/tweiss/jira_token") as tfile:
    API_TOKEN = tfile.readline().strip()

# Initialize Jira connection
jira = Jira(
    url=JIRA_URL,
    username=USERNAME,
    password=API_TOKEN,
    cloud=True
)


def get_current_sprints(board_id, sprint_prefix=None, verbose=False):
    """
    board_id: The Jira board id (use the Jira website to find the id).
    sprint_prefix: If not None, ignore sprint names that don't start with this prefix.

    Returns a dictionary whose keys are sprint names (prefixes) and value is a list of sprints.
    """
    date_pattern = r"^\d{4}/\d{2}/\d{2}$"
    result = dict()
    sprints = jira.get_all_sprint(board_id, state='active,future')
    if verbose:
        print("\n\n==== Verbose Sprints (board {}) ==== ".format(board_id))
    for sprint in sprints.get('values', []):
        if verbose:
            print("name='{}' state='{}' id='{}' originBoardId='{}'".format(
                sprint.get('name'), sprint.get('state'), sprint.get('id'), sprint.get('originBoardId')))

        # This code is built to support names like 'Platform Engineering YYYY/MM/DD', if others are found,
        # we'll skip them.
        sprint_name = sprint.get('name')
        if len(sprint_name.rsplit(' ', 1)) != 2:
            # print("skipping {}".format(sprint_name))
            continue

        # Once the old sprint names are done (Platform Engineering 24Jun2026), we can remove the length
        # check.
        final_token = sprint_name.rsplit(' ')[-1]
        if len(final_token) != 9 and not re.match(date_pattern, final_token):
            # print("skipping {}".format(sprint_name))
            continue

        if sprint_prefix is not None and not sprint_name.startswith(sprint_prefix):
            # print("skipping {}".format(sprint_name))
            continue

        title, enddate = sprint_name.rsplit(' ', 1)
        if title not in result:
            result[title] = list()
        result[title].append(sprint.get('name'))
    return result


def create_next_sprint_name(name):
    """
    Create a sprint name based on the current name.  Given a date like 'Platform Engineering 2026/08/19' create
    a python function that will create a similar date two weeks in the future (i.e., 'Platform Engineering
    2026/09/02').
    """
    title, enddate = name.rsplit(' ', 1)
    current_date = datetime.strptime(enddate, "%Y/%m/%d")
    next_name = current_date + timedelta(weeks=2)
    return "{} {}".format(title, next_name.strftime("%Y/%m/%d"))


def create_new_sprint(board_id, sprint_name, days_duration=14, verbose=False):
    title, enddate = sprint_name.rsplit(' ', 1)
    end_date = datetime.strptime(enddate, "%Y/%m/%d")
    end_date = end_date + timedelta(hours=13)
    start_date = end_date - timedelta(weeks=2)

    # Format dates for Jira API (ISO 8601)
    start_str = start_date.strftime('%Y-%m-%dT%H:%M:%S.%f')[:-3] + 'Z'
    end_str = end_date.strftime('%Y-%m-%dT%H:%M:%S.%f')[:-3] + 'Z'

    if verbose:
        print("create_new_sprint | board_id='{}' | name='{}' | start_date='{}' | end_date='{}'".format(
            board_id, sprint_name, start_str, end_str))

    try:
        response = jira.create_sprint(
            board_id=board_id,
            name=sprint_name,
            start_date=start_str,
            end_date=end_str
        )
        print(f"Successfully created sprint: {sprint_name} (ID: {response['id']})")
        return response
    except Exception as e:
        print(f"Failed to create sprint: {e}")


def delete_sprint(sprint_identifier):
    sprint_info = None
    try:
        sprint_info = jira.get_sprint(sprint_identifier)
    except Exception as e:
        print(f"Unable to find sprint {sprint_identifier}.")
        return

    print("\nSprint '{}' Information:".format(sprint_identifier))
    print(json.dumps(sprint_info, indent=4))
    answer = input("\nAre you sure you want to delete this sprint (y/n)? ")
    if answer in ['y', 'yes']:
        try:
            jira.delete_sprint(sprint_identifier)
            print(f"Successfully delete sprint {sprint_identifier}.")
        except Exception as e:
            print(f"Failed to delete sprint {sprint_identifier}: {e}")


if __name__ == "__main__":
    descr = ("Tool for managing Jira sprints.")
    parser = argparse.ArgumentParser(description=descr)
    parser.add_argument('-b', '--boards', action='store', nargs="+",
                        default=["7576", "238"],
                        help=("A space separated list of board ids, if not provided the default is"
                              "'7576', '238'."))
    parser.add_argument('-a', '--action', action='store', choices=['list', 'create', 'delete-sprint', 'create-sprint-by-name'],
                        help=("The action to take."))
    parser.add_argument('--sprint-prefix', action='store', default=None,
                        help=("A sprint name prefix, when used with -a/--action list or create, only sprints"
                              " that start with the prefix will be considered."))
    parser.add_argument('--sprint-to-delete', action='store', default=None,
                        help=("Sprint identifier; required if -a/--action is delete-sprint."))
    parser.add_argument('--sprint-to-create', action='store', default=None,
                        help=("Sprint name to create; required if -a/--action is create-sprint-by-name."))
    parser.add_argument('-v', '--verbose', action='store_true', default=False,
                        help=("Prints extra information on various commands."))
    args = parser.parse_args()

    if args.action == 'list':
        for board in args.boards:
            sprints = get_current_sprints(board, sprint_prefix=args.sprint_prefix, verbose=args.verbose)
            print("\nBoard {}".format(board))
            for sprint,sprint_names in sprints.items():
                print("\n".join(sprint_names))

    elif args.action == 'create':
        for board in args.boards:
            sprints = get_current_sprints(board, sprint_prefix=args.sprint_prefix)
            for sprint,sprint_names in sprints.items():
                last_sprint_name = sprint_names[-1]
                next_sprint_name = create_next_sprint_name(last_sprint_name)

                print("Board {}'s latest is '{}', next is '{}'.".format(
                    board, last_sprint_name, next_sprint_name))
                answer = input("Continue (y/n): ")
                if answer in ['y', 'yes']:
                    print("Creating sprint '{}'".format(next_sprint_name))
                    create_new_sprint(board, next_sprint_name, verbose=args.verbose)
                else:
                    print("(no action taken)\n")

    elif args.action == 'delete-sprint':
        if args.sprint_to_delete is None:
            print("Error! You must pass --sprint-to-delete (sprint identifier) when -a/--action is 'delete-sprint'.")
            sys.exit(1)
        delete_sprint(args.sprint_to_delete)

    elif args.action == 'create-sprint-by-name':
        if args.sprint_to_create is None:
            print("Error! You must pass --sprint-to-create (sprint identifier) when -a/--action is 'create-sprint-by-name'.")
            sys.exit(1)
        for board in args.boards:
            create_new_sprint(board, args.sprint_to_create, verbose=args.verbose)
